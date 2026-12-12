;;; ffmpeg-transient-render.el --- Turn a command into ffmpeg arguments  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file turns a command from `ffmpeg-transient-model' into a list
;; of argument strings.  It also escapes filter values.  It also makes
;; one string to show the command to the user.  A shell can read that
;; string.
;;
;; ffmpeg reads a filter string in two levels.  Level 1 reads the value
;; of one filter option.  Level 2 reads the full filter description.
;; This file escapes each value for level 1 first.  Then it escapes the
;; result for level 2.

;;; Code:

(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-model)

;;;; Filters

(defun ffmpeg-transient--escape (string chars)
  "Return STRING with a backslash before each character in CHARS."
  (let ((specials (string-to-list chars)))
    (mapconcat (lambda (c)
                 (if (memq c specials) (string ?\\ c) (string c)))
               string "")))

(defun ffmpeg-transient-render-filter (filter)
  "Return the string form of FILTER.
FILTER is the list (NAME . ARGS).  ARGS is an alist of (KEY . VALUE).
A nil KEY gives a positional value."
  (let ((name (car filter))
        (args (cdr filter)))
    (if (null args)
        name
      (concat
       name "="
       (ffmpeg-transient--escape
        (mapconcat
         (lambda (arg)
           (let ((value (ffmpeg-transient--escape
                         (format "%s" (cdr arg)) "\\':")))
             (if (car arg) (concat (car arg) "=" value) value)))
         args ":")
        "\\'[],;")))))

(defun ffmpeg-transient--render-filters (filters)
  "Return the string form of the filter list FILTERS."
  (mapconcat #'ffmpeg-transient-render-filter filters ","))

(defun ffmpeg-transient-render-graph (chains)
  "Return the filter graph string for the list CHAINS."
  (mapconcat
   (lambda (chain)
     (concat
      (mapconcat (lambda (pad) (concat "[" pad "]"))
                 (ffmpeg-transient-chain-in chain) "")
      (ffmpeg-transient--render-filters (ffmpeg-transient-chain-filters chain))
      (mapconcat (lambda (pad) (concat "[" pad "]"))
                 (ffmpeg-transient-chain-out chain) "")))
   chains ";"))

;;;; Commands

(defun ffmpeg-transient--render-opts (opts)
  "Return the argument list for the option alist OPTS."
  (mapcan (lambda (o)
            (if (cdr o)
                (list (concat "-" (car o)) (format "%s" (cdr o)))
              (list (concat "-" (car o)))))
          (copy-sequence opts)))

(defun ffmpeg-transient--safe-output-file (file)
  "Return FILE in a form that ffmpeg cannot read as an option.
A relative FILE that starts with a dash gets the prefix \"./\"."
  (if (and (string-prefix-p "-" file) (not (file-name-absolute-p file)))
      (concat "./" file)
    file))

(defun ffmpeg-transient-render (cmd &optional program)
  "Return the argument list for the command CMD.
The first element is PROGRAM.  If PROGRAM is nil, the first element is
the value of `ffmpeg-transient-ffmpeg-program'."
  (append
   (list (or program ffmpeg-transient-ffmpeg-program))
   (ffmpeg-transient--render-opts (ffmpeg-transient-cmd-global cmd))
   (mapcan (lambda (in)
             (append (ffmpeg-transient--render-opts (ffmpeg-transient-input-opts in))
                     (copy-sequence (ffmpeg-transient-input-extra in))
                     (list "-i" (ffmpeg-transient-input-file in))))
           (ffmpeg-transient-cmd-inputs cmd))
   (when (ffmpeg-transient-cmd-graph cmd)
     (list "-filter_complex"
           (ffmpeg-transient-render-graph (ffmpeg-transient-cmd-graph cmd))))
   (mapcan
    (lambda (out)
      (append
       (mapcan (lambda (m) (list "-map" m)) (copy-sequence (ffmpeg-transient-output-maps out)))
       (ffmpeg-transient--render-opts (ffmpeg-transient-output-opts out))
       (when (ffmpeg-transient-output-vfilters out)
         (list "-vf" (ffmpeg-transient--render-filters (ffmpeg-transient-output-vfilters out))))
       (when (ffmpeg-transient-output-afilters out)
         (list "-af" (ffmpeg-transient--render-filters (ffmpeg-transient-output-afilters out))))
       (copy-sequence (ffmpeg-transient-output-extra out))
       (list (ffmpeg-transient--safe-output-file (ffmpeg-transient-output-file out)))))
    (ffmpeg-transient-cmd-outputs cmd))))

(defun ffmpeg-transient--quote (arg)
  "Return ARG quoted for a POSIX shell.
An ARG with only safe characters stays the same.  Other values get
single quotes."
  (if (string-match-p "\\`[-A-Za-z0-9_./:=+,@%^]+\\'" arg)
      arg
    (concat "'" (string-replace "'" "'\\''" arg) "'")))

(defun ffmpeg-transient-render-display (argv)
  "Return ARGV as one string that a POSIX shell splits back into ARGV."
  (mapconcat #'ffmpeg-transient--quote argv " "))

(provide 'ffmpeg-transient-render)
;;; ffmpeg-transient-render.el ends here
