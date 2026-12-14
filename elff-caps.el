;;; elff-caps.el --- Find what the local ffmpeg supports  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file runs ffmpeg to get its lists of encoders, codecs, and
;; muxers.  It also reads the help text for one muxer or one encoder.
;;
;; The parsers are pure functions.  Each parser takes the text that one
;; ffmpeg command writes.  The accessors run ffmpeg one time and keep
;; the result in a cache.  The cache key is the path of the program and
;; the first line of its version text.  Thus a new ffmpeg gives new data.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'elff-custom)

;;;; Parsers

(defun elff-caps--after-separator (text)
  "Return the lines of TEXT that come after the first line of dashes."
  (let ((lines (split-string text "\n")))
    (while (and lines (not (string-match-p "\\`\\s-*---+\\s-*\\'" (car lines))))
      (setq lines (cdr lines)))
    (cdr lines)))

(defun elff-caps--type (letter)
  "Return the stream type symbol for the type LETTER."
  (pcase letter
    ("V" 'video) ("A" 'audio) ("S" 'subtitle) ("D" 'data) ("T" 'attachment)))

(defun elff-caps-parse-encoders (text)
  "Return the list of encoders in TEXT, the output of \"ffmpeg -encoders\".
Each element is a plist with the keys :name, :type, :codec,
:description, and :experimental."
  (let (result)
    (dolist (line (elff-caps--after-separator text))
      (when (string-match
             "\\` \\([VAS]\\)\\([A-Z.]\\{5\\}\\) \\(\\S-+\\) +\\(.*\\)\\'" line)
        (let* ((type (elff-caps--type (match-string 1 line)))
               (flags (match-string 2 line))
               (name (match-string 3 line))
               (desc (match-string 4 line))
               (codec name))
          (when (string-match " *(codec \\([^)]+\\))\\'" desc)
            (setq codec (match-string 1 desc)
                  desc (substring desc 0 (match-beginning 0))))
          (push (list :name name
                      :type type
                      :codec codec
                      :description desc
                      :experimental (eq (aref flags 2) ?X))
                result))))
    (nreverse result)))

(defun elff-caps-parse-codecs (text)
  "Return a hash table of the codecs in TEXT, the output of \"ffmpeg -codecs\".
The key is the codec name.  The value is a plist with the keys :type,
:lossy, :lossless, and :intra."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (elff-caps--after-separator text))
      (when (string-match
             "\\` [D.][E.]\\([VASDT]\\)\\([I.]\\)\\([L.]\\)\\([S.]\\) \\(\\S-+\\)"
             line)
        (puthash (match-string 5 line)
                 (list :type (elff-caps--type (match-string 1 line))
                       :intra (equal (match-string 2 line) "I")
                       :lossy (equal (match-string 3 line) "L")
                       :lossless (equal (match-string 4 line) "S"))
                 table)))
    table))

(defun elff-caps-parse-muxers (text)
  "Return the list of muxers in TEXT, the output of \"ffmpeg -muxers\".
Each element is a plist with the keys :name and :description.  The
list has only the formats that ffmpeg can write."
  (let (result)
    (dolist (line (elff-caps--after-separator text))
      (when (string-match "\\` .E. \\(\\S-+\\) +\\(.*\\)\\'" line)
        (push (list :name (match-string 1 line)
                    :description (match-string 2 line))
              result)))
    (nreverse result)))

(defun elff-caps--field (text label)
  "Return the value after LABEL in TEXT, without the final period."
  (when (string-match (concat "^ *" (regexp-quote label) ": *\\(.*?\\)\\.?$")
                      text)
    (match-string 1 text)))

(defun elff-caps-parse-muxer-help (text)
  "Return the data in TEXT, the output of \"ffmpeg -h muxer=NAME\".
The result is a plist with the keys :extensions, :video, :audio, and
:subtitle."
  (let ((exts (elff-caps--field text "Common extensions")))
    (list :extensions (and exts (split-string exts "," t " "))
          :video (elff-caps--field text "Default video codec")
          :audio (elff-caps--field text "Default audio codec")
          :subtitle (elff-caps--field text "Default subtitle codec"))))

(defun elff-caps--strip-paren (desc regexp)
  "Remove the first match of REGEXP from DESC.
Return a cons of the new DESC and the first group of the match."
  (if (string-match regexp desc)
      (cons (string-trim (replace-match "" t t desc))
            (match-string 1 desc))
    (cons desc nil)))

(defun elff-caps--parse-options (text option-regexp value-regexp)
  "Return the options in TEXT.
OPTION-REGEXP matches the line of an option.  Its groups are the name,
the type, and the rest of the line.  VALUE-REGEXP matches the line of a
named value.  Its groups are the value and the description.  Each
element of the result is a plist with the keys :name, :type,
:description, :default, :min, :max, and :values.  The value of :values
is an alist of (VALUE . DESCRIPTION)."
  (let (result current values)
    (cl-flet ((finish ()
                (when current
                  (push (plist-put current :values (nreverse values)) result)
                  (setq current nil values nil))))
      (dolist (line (split-string text "\n"))
        (cond
         ((string-match option-regexp line)
          (finish)
          (let* ((name (match-string 1 line))
                 (type (match-string 2 line))
                 (desc (match-string 3 line))
                 (d (elff-caps--strip-paren
                     desc " *(default \\([^)]*\\))"))
                 (r (elff-caps--strip-paren
                     (car d) " *(from \\([^)]*\\))"))
                 (default (cdr d))
                 (range (and (cdr r) (split-string (cdr r) " to "))))
            (when (and default (string-match "\\`\"\\(.*\\)\"\\'" default))
              (setq default (match-string 1 default)))
            (setq current (list :name name :type type :description (car r)
                                :default default
                                :min (car range) :max (cadr range)))))
         ((and current (string-match value-regexp line))
          (push (cons (match-string 1 line) (match-string 2 line)) values))
         (t (finish))))
      (finish))
    (nreverse result)))

(defun elff-caps-parse-encoder-help (text)
  "Return the options in TEXT, the output of \"ffmpeg -h encoder=NAME\".
Each element is a plist with the keys :name, :type, :description,
:default, :min, :max, and :values.  The value of :values is an alist
of (VALUE . DESCRIPTION) for the named values of the option."
  (elff-caps--parse-options
   text
   "\\`  -\\(\\S-+\\) +<\\([^>]+\\)> +[A-Z.]\\{11\\} ?\\(.*\\)\\'"
   "\\` \\{4,\\}\\(\\S-+\\)\\(?: +\\S-+\\)? +[A-Z.]\\{11\\} ?\\(.*\\)\\'"))

(defun elff-caps-parse-signature (side)
  "Return the pads for SIDE, one side of a filter signature.
SIDE is a string such as \"VV\", \"A\", \"|\", or \"N\".  The result is a
list of the symbols `video' and `audio'.  The result is nil for a
source or sink.  The result is the symbol `dynamic' if SIDE has the
letter N."
  (cond ((string-search "N" side) 'dynamic)
        ((string= side "|") nil)
        (t (mapcar #'elff-caps--type (split-string side "" t)))))

(defun elff-caps-parse-filters (text)
  "Return the list of filters in TEXT, the output of \"ffmpeg -filters\".
Each element is a plist with the keys :name, :in, :out, :sig,
:timeline, and :description.  The values of :in and :out come from
`elff-caps-parse-signature'.  The value of :sig is the
signature text.  The value of :description has no final period."
  (let (result)
    (dolist (line (elff-caps--after-separator text))
      (when (string-match
             (concat "\\` \\([T.]\\)\\([S.]\\)[C.]? +\\(\\S-+\\) +"
                     "\\([^ ]+\\)->\\([^ ]+\\) +\\(.*?\\)\\.?\\'")
             line)
        (let ((timeline (equal (match-string 1 line) "T"))
              (name (match-string 3 line))
              (in (match-string 4 line))
              (out (match-string 5 line))
              (desc (match-string 6 line)))
          (push (list :name name
                      :in (elff-caps-parse-signature in)
                      :out (elff-caps-parse-signature out)
                      :sig (concat in "->" out)
                      :timeline timeline
                      :description desc)
                result))))
    (nreverse result)))

(defun elff-caps--parse-pads (text label)
  "Return the pads that TEXT lists under LABEL.
The result is the symbol `dynamic' or a list of (NAME . TYPE)."
  (when (string-match (concat "^ *" label ":\n\\(\\(?: \\{5,\\}.*\n?\\)+\\)") text)
    (let ((block (match-string 1 text)) pads)
      (if (string-match-p "dynamic" block)
          'dynamic
        (dolist (line (split-string block "\n" t))
          (when (string-match "#[0-9]+: \\(\\S-+\\) (\\([^)]+\\))" line)
            (push (cons (match-string 1 line)
                        (intern (match-string 2 line)))
                  pads)))
        (nreverse pads)))))

(defun elff-caps-parse-filter-help (text)
  "Return the data in TEXT, the output of \"ffmpeg -h filter=NAME\".
The result is a plist with the keys :inputs, :outputs, and :options.
The value of :inputs and of :outputs is the symbol `dynamic' or a list
of (NAME . TYPE).  The value of :options has the same form as the
result of `elff-caps-parse-encoder-help'."
  (list :inputs (elff-caps--parse-pads text "Inputs")
        :outputs (elff-caps--parse-pads text "Outputs")
        :options (elff-caps--parse-options
                  text
                  "\\`   \\(\\S-+\\) +<\\([^>]+\\)> +[A-Z.]\\{11\\} ?\\(.*\\)\\'"
                  "\\` \\{4,\\}\\(\\S-+\\)\\(?: +\\S-+\\)? +[A-Z.]\\{11\\} ?\\(.*\\)\\'")))

;;;; Running ffmpeg

(defun elff-caps--run (&rest args)
  "Run ffmpeg with \"-hide_banner\" and ARGS.
Return the text that ffmpeg writes to standard output and standard error."
  (let ((program (elff--program 'elff-ffmpeg-program)))
    (with-temp-buffer
      (apply #'call-process program nil t nil "-hide_banner" args)
      (buffer-string))))

;;;; Cache

(defvar elff-caps--key nil
  "A cons of the program value and the cache key for that program.")

(defvar elff-caps--cache (make-hash-table :test #'equal)
  "The cache of parsed ffmpeg data.")

(defun elff-caps--cache-key ()
  "Return the cache key for the current ffmpeg program.
The key is a cons of the program path and the first line of its
version text.  This function computes the key one time for each value
of `elff-ffmpeg-program'."
  (if (equal (car elff-caps--key) elff-ffmpeg-program)
      (cdr elff-caps--key)
    (let* ((path (elff--program 'elff-ffmpeg-program))
           (version (car (split-string (elff-caps--run "-version")
                                       "\n")))
           (key (cons path version)))
      (setq elff-caps--key (cons elff-ffmpeg-program key))
      key)))

(defun elff-caps--cached (what thunk)
  "Return the cached value for WHAT.
If the cache has no value, call THUNK and keep its value."
  (let* ((key (cons (elff-caps--cache-key) what))
         (value (gethash key elff-caps--cache 'none)))
    (if (eq value 'none)
        (puthash key (funcall thunk) elff-caps--cache)
      value)))

(defun elff-caps-refresh ()
  "Clear the cache of ffmpeg data.
The next request runs ffmpeg again."
  (interactive)
  (setq elff-caps--key nil)
  (clrhash elff-caps--cache))

;;;; Accessors

(defun elff-caps-encoders ()
  "Return the list of encoders of the current ffmpeg."
  (elff-caps--cached
   'encoders
   (lambda ()
     (elff-caps-parse-encoders
      (elff-caps--run "-encoders")))))

(defun elff-caps-codecs ()
  "Return the hash table of codecs of the current ffmpeg."
  (elff-caps--cached
   'codecs
   (lambda ()
     (elff-caps-parse-codecs (elff-caps--run "-codecs")))))

(defun elff-caps-muxers ()
  "Return the list of muxers of the current ffmpeg."
  (elff-caps--cached
   'muxers
   (lambda ()
     (elff-caps-parse-muxers (elff-caps--run "-muxers")))))

(defun elff-caps-muxer (name)
  "Return the help data for the muxer NAME."
  (elff-caps--cached
   (cons 'muxer name)
   (lambda ()
     (elff-caps-parse-muxer-help
      (elff-caps--run "-h" (concat "muxer=" name))))))

(defun elff-caps-encoder-options (name)
  "Return the list of options of the encoder NAME."
  (elff-caps--cached
   (cons 'encoder name)
   (lambda ()
     (elff-caps-parse-encoder-help
      (elff-caps--run "-h" (concat "encoder=" name))))))

(defun elff-caps-encoder-codec (name)
  "Return the codec of the encoder NAME, or nil if ffmpeg has no such encoder."
  (plist-get (cl-find name (elff-caps-encoders)
                      :key (lambda (e) (plist-get e :name)) :test #'equal)
             :codec))


(defun elff-caps-filters ()
  "Return the list of filters of the current ffmpeg."
  (elff-caps--cached
   'filters
   (lambda ()
     (elff-caps-parse-filters (elff-caps--run "-filters")))))

(defun elff-caps-filter-help (name)
  "Return the help data for the filter NAME."
  (elff-caps--cached
   (cons 'filter name)
   (lambda ()
     (elff-caps-parse-filter-help
      (elff-caps--run "-h" (concat "filter=" name))))))

(defun elff-caps-filter (name)
  "Return the plist of the filter NAME, or nil if ffmpeg has no such filter."
  (cl-find name (elff-caps-filters)
           :key (lambda (f) (plist-get f :name)) :test #'equal))

(provide 'elff-caps)
;;; elff-caps.el ends here
