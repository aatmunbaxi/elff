;;; elff-render.el --- Turn a command into ffmpeg arguments  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file turns a command from `elff-model' into a list
;; of argument strings.  It also escapes filter values.  It also makes
;; one string to show the command to the user.  A shell can read that
;; string.
;;
;; ffmpeg reads a filter string in two levels.  Level 1 reads the value
;; of one filter option.  Level 2 reads the full filter description.
;; This file escapes each value for level 1 first.  Then it escapes the
;; result for level 2.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-streams)

;;;; Filters

(defun elff--escape (string chars)
  "Return STRING with a backslash before each character in CHARS."
  (let ((specials (string-to-list chars)))
    (mapconcat (lambda (c)
                 (if (memq c specials) (string ?\\ c) (string c)))
               string "")))

(defun elff-render-filter (filter)
  "Return the string form of FILTER.
FILTER is the list (NAME . ARGS).  ARGS is an alist of (KEY . VALUE).
A nil KEY gives a positional value."
  (let ((name (car filter))
        (args (cdr filter)))
    (if (null args)
        name
      (concat
       name "="
       (elff--escape
        (mapconcat
         (lambda (arg)
           (let ((value (elff--escape
                         (format "%s" (cdr arg)) "\\':")))
             (if (car arg) (concat (car arg) "=" value) value)))
         args ":")
        "\\'[],;")))))

(defun elff--render-filters (filters)
  "Return the string form of the filter list FILTERS."
  (mapconcat #'elff-render-filter filters ","))

(defun elff-render-graph (chains)
  "Return the filter graph string for the list CHAINS."
  (mapconcat
   (lambda (chain)
     (concat
      (mapconcat (lambda (pad) (concat "[" pad "]"))
                 (elff-chain-in chain) "")
      (elff--render-filters (elff-chain-filters chain))
      (mapconcat (lambda (pad) (concat "[" pad "]"))
                 (elff-chain-out chain) "")))
   chains ";"))

;;;; Commands

(defun elff--render-opts (opts)
  "Return the argument list for the option alist OPTS."
  (mapcan (lambda (o)
            (if (cdr o)
                (list (concat "-" (car o)) (format "%s" (cdr o)))
              (list (concat "-" (car o)))))
          (copy-sequence opts)))

(defun elff--safe-output-file (file)
  "Return FILE in a form that ffmpeg cannot read as an option.
A relative FILE that starts with a dash gets the prefix \"./\"."
  (if (and (string-prefix-p "-" file) (not (file-name-absolute-p file)))
      (concat "./" file)
    file))

(defun elff--render-numbered (entries)
  "Return the kept ENTRIES, each as (ENTRY . SPEC).
SPEC is the output stream specifier, for example \"a:1\".  SPEC is nil
for an entry with no type."
  (let ((counts nil))
    (mapcar (lambda (e)
              (let ((type (elff-entry-type e)))
                (cons e (when type
                          (let ((n (alist-get type counts 0)))
                            (setf (alist-get type counts) (1+ n))
                            (format "%s:%d" (car (rassq type elff--entry-types))
                                    n))))))
            (cl-remove-if (lambda (e) (plist-get e :drop)) entries))))

(defun elff--graph-entry-p (entry)
  "Return non-nil if ENTRY is a pad of the filter graph."
  (string-prefix-p "[" (plist-get entry :source)))

(defun elff--copy-entry-p (entry)
  "Return non-nil if ENTRY has its own encoder option with the value copy."
  (equal (cdr (assoc "c" (plist-get entry :opts))) "copy"))

(defun elff--render-type-filters (numbered type default flag)
  "Return the filter arguments for the streams of TYPE.
NUMBERED is the list from `elff--render-numbered'.  DEFAULT is the
default chain of TYPE.  FLAG is \"-vf\" or \"-af\".  An entry that
copies its stream with its own encoder option gets no default chain."
  (let ((of-type (cl-remove-if-not (lambda (n) (eq (elff-entry-type (car n)) type))
                                   numbered)))
    (if (not (cl-some (lambda (n) (or (elff--graph-entry-p (car n))
                                      (plist-get (car n) :filters)
                                      (and default (elff--copy-entry-p (car n)))))
                      of-type))
        (when default
          (list flag (elff--render-filters default)))
      (mapcan (lambda (n)
                (let ((chain (or (plist-get (car n) :filters)
                                 (and (not (elff--copy-entry-p (car n))) default))))
                  (when (and chain (not (elff--graph-entry-p (car n))))
                    (list (concat "-filter:" (cdr n))
                          (elff--render-filters chain)))))
              of-type))))

(defun elff--render-entry (entry spec)
  "Return the options, tags, and disposition arguments of ENTRY.
SPEC is the output stream specifier of ENTRY."
  (append
   (mapcan (lambda (o)
             (cons (concat "-" (car o) ":" spec)
                   (and (cdr o) (list (format "%s" (cdr o))))))
           (copy-sequence (plist-get entry :opts)))
   (mapcan (lambda (tag)
             (list (concat "-metadata:s:" spec)
                   (format "%s=%s" (car tag) (cdr tag))))
           (copy-sequence (plist-get entry :tags)))
   (when (plist-get entry :disposition)
     (list (concat "-disposition:" spec)
           (mapconcat #'symbol-name (plist-get entry :disposition) "+")))))

(defun elff--render-file-metadata (out inputs)
  "Return the file metadata arguments of the output OUT.
INPUTS are the inputs of the command.  An input of kind `metadata' gives
the metadata and the chapters.  Without it, a strip flag removes the
metadata of the source and a drop setting removes its chapters.  The
file tags come last."
  (let ((m (cl-position 'metadata inputs :key #'elff-input-kind)))
    (append
     (if m
         (list "-map_metadata" (number-to-string m)
               "-map_chapters" (number-to-string m))
       (append (and (elff-output-strip out) (list "-map_metadata" "-1"))
               (and (eq (elff-output-chapters out) 'drop)
                    (list "-map_chapters" "-1"))))
     (mapcan (lambda (tag)
               (list "-metadata" (format "%s=%s" (car tag) (cdr tag))))
             (copy-sequence (elff-output-tags out))))))

(defun elff--render-streams (out &optional inputs)
  "Return the stream arguments of the output OUT.
These are the maps, the output options, the filters, the options of
each stream, the dispositions, and the file metadata.  INPUTS are the
inputs of the command."
  (let* ((numbered (elff--render-numbered (elff-output-streams out)))
         (typed (cl-remove-if-not #'cdr numbered))
         (default-types
          (delete-dups (mapcar (lambda (n) (elff-entry-type (car n)))
                               (cl-remove-if-not
                                (lambda (n) (memq 'default (plist-get (car n) :disposition)))
                                typed)))))
    (append
     (mapcan (lambda (n) (list "-map" (plist-get (car n) :source))) numbered)
     (elff--render-opts (elff-output-opts out))
     (elff--render-type-filters numbered 'video (elff-output-vfilters out) "-vf")
     (elff--render-type-filters numbered 'audio (elff-output-afilters out) "-af")
     (mapcan (lambda (n) (elff--render-entry (car n) (cdr n))) typed)
     (mapcan (lambda (n)
               (when (and (memq (elff-entry-type (car n)) default-types)
                          (not (plist-get (car n) :disposition)))
                 (list (concat "-disposition:" (cdr n)) "0")))
             typed)
     (elff--render-file-metadata out inputs))))

(defun elff-render (cmd &optional program)
  "Return the argument list for the command CMD.
The first element is PROGRAM.  If PROGRAM is nil, the first element is
the value of `elff-ffmpeg-program'.

The output numbers of the streams come from the order of the kept
entries.  The output options are the defaults for a type.  They come
before the options of each stream, because ffmpeg uses the last option
that matches a stream."
  (append
   (list (or program elff-ffmpeg-program))
   (elff--render-opts (elff-cmd-global cmd))
   (mapcan (lambda (in)
             (append (elff--render-opts (elff-input-opts in))
                     (copy-sequence (elff-input-extra in))
                     (list "-i" (elff-input-file in))))
           (elff-cmd-inputs cmd))
   (when (elff-cmd-graph cmd)
     (list "-filter_complex"
           (elff-render-graph (elff-cmd-graph cmd))))
   (mapcan
    (lambda (out)
      (append
       (elff--render-streams out (elff-cmd-inputs cmd))
       (copy-sequence (elff-output-extra out))
       (list (elff--safe-output-file (elff-output-file out)))))
    (elff-cmd-outputs cmd))))

(defun elff--quote (arg)
  "Return ARG quoted for a POSIX shell.
An ARG with only safe characters stays the same.  Other values get
single quotes."
  (if (string-match-p "\\`[-A-Za-z0-9_./:=+,@%^]+\\'" arg)
      arg
    (concat "'" (string-replace "'" "'\\''" arg) "'")))

(defun elff-render-display (argv)
  "Return ARGV as one string that a POSIX shell splits back into ARGV."
  (mapconcat #'elff--quote argv " "))

(defconst elff--wrap-indent "    "
  "The text at the start of each continuation line of a wrapped command.")

(defun elff--option-p (arg)
  "Return non-nil if ARG looks like an ffmpeg option name.
A negative number such as \"-2\" is a value, not an option."
  (string-match-p "\\`-[A-Za-z]" arg))

(defun elff--wrap-units (argv)
  "Return the quoted ARGV grouped into units that stay on one line.
An option and the value after it make one unit.  Each other argument
is a unit alone."
  (let (units)
    (while argv
      (let ((arg (pop argv)))
        (push (if (and (elff--option-p arg) argv
                       (not (elff--option-p (car argv))))
                  (concat (elff--quote arg) " " (elff--quote (pop argv)))
                (elff--quote arg))
              units)))
    (nreverse units)))

(defconst elff--fold-indent "        "
  "The text at the start of each line that continues a folded argument.")

(defun elff--fold (line width)
  "Return LINE cut into a list of lines of at most WIDTH characters.
A cut goes after the last \"/\" or before the last space that fits.  If
no such place fits, the cut goes at WIDTH.  Each line after the first
starts with `elff--fold-indent'."
  (let ((lines nil)
        (min (1+ (length elff--fold-indent))))
    (while (> (length line) width)
      (let* ((head (substring line 0 width))
             (slash (string-match-p "/[^/]*\\'" head))
             (space (string-match-p " [^ ]*\\'" head))
             (cut (cond ((and slash (>= slash min)) (1+ slash))
                        ((and space (>= space min)) space)
                        (t width))))
        (push (substring line 0 cut) lines)
        (setq line (concat elff--fold-indent
                           (string-trim-left (substring line cut))))))
    (nreverse (cons line lines))))

(defun elff-render-wrap (argv width)
  "Return ARGV as text to show in lines of at most WIDTH characters.
Lines break between arguments, and never between an option and its
value.  Such a line ends with \" \\\", as in a shell.  An argument that
does not fit in one line is folded with `elff--fold'.  A folded line
has no \" \\\", so a shell cannot read the text again.  The argument
after a folded argument starts a new line.  The text is only for
display.  A WIDTH less than 20 counts as 20."
  (let* ((width (max width 20))
         ;; Leave room for the " \" at the end of each line.
         (room (- width 2))
         (lines nil)
         (line nil)
         (folded nil))
    (dolist (unit (elff--wrap-units argv))
      (cond ((null line) (setq line unit))
            ((and (not folded)
                  (<= (+ (length line) 1 (length unit)) room))
             (setq line (concat line " " unit)))
            (t (push (concat line " \\") lines)
               (setq line (concat elff--wrap-indent unit))))
      (setq folded (> (length line) room))
      (when folded
        (let ((parts (elff--fold line room)))
          (setq lines (append (reverse (butlast parts)) lines))
          (setq line (car (last parts))))))
    (when line (push line lines))
    (mapconcat #'identity (nreverse lines) "\n")))

(provide 'elff-render)
;;; elff-render.el ends here
