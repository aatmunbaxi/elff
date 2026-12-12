;;; ffmpeg-transient-caps.el --- Find what the local ffmpeg supports  -*- lexical-binding: t; -*-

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
(require 'ffmpeg-transient-custom)

;;;; Parsers

(defun ffmpeg-transient-caps--after-separator (text)
  "Return the lines of TEXT that come after the first line of dashes."
  (let ((lines (split-string text "\n")))
    (while (and lines (not (string-match-p "\\`\\s-*---+\\s-*\\'" (car lines))))
      (setq lines (cdr lines)))
    (cdr lines)))

(defun ffmpeg-transient-caps--type (letter)
  "Return the stream type symbol for the type LETTER."
  (pcase letter
    ("V" 'video) ("A" 'audio) ("S" 'subtitle) ("D" 'data) ("T" 'attachment)))

(defun ffmpeg-transient-caps-parse-encoders (text)
  "Return the list of encoders in TEXT, the output of \"ffmpeg -encoders\".
Each element is a plist with the keys :name, :type, :codec,
:description, and :experimental."
  (let (result)
    (dolist (line (ffmpeg-transient-caps--after-separator text))
      (when (string-match
             "\\` \\([VAS]\\)\\([A-Z.]\\{5\\}\\) \\(\\S-+\\) +\\(.*\\)\\'" line)
        (let* ((type (ffmpeg-transient-caps--type (match-string 1 line)))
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

(defun ffmpeg-transient-caps-parse-codecs (text)
  "Return a hash table of the codecs in TEXT, the output of \"ffmpeg -codecs\".
The key is the codec name.  The value is a plist with the keys :type,
:lossy, :lossless, and :intra."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (ffmpeg-transient-caps--after-separator text))
      (when (string-match
             "\\` [D.][E.]\\([VASDT]\\)\\([I.]\\)\\([L.]\\)\\([S.]\\) \\(\\S-+\\)"
             line)
        (puthash (match-string 5 line)
                 (list :type (ffmpeg-transient-caps--type (match-string 1 line))
                       :intra (equal (match-string 2 line) "I")
                       :lossy (equal (match-string 3 line) "L")
                       :lossless (equal (match-string 4 line) "S"))
                 table)))
    table))

(defun ffmpeg-transient-caps-parse-muxers (text)
  "Return the list of muxers in TEXT, the output of \"ffmpeg -muxers\".
Each element is a plist with the keys :name and :description.  The
list has only the formats that ffmpeg can write."
  (let (result)
    (dolist (line (ffmpeg-transient-caps--after-separator text))
      (when (string-match "\\` .E. \\(\\S-+\\) +\\(.*\\)\\'" line)
        (push (list :name (match-string 1 line)
                    :description (match-string 2 line))
              result)))
    (nreverse result)))

(defun ffmpeg-transient-caps--field (text label)
  "Return the value after LABEL in TEXT, without the final period."
  (when (string-match (concat "^ *" (regexp-quote label) ": *\\(.*?\\)\\.?$")
                      text)
    (match-string 1 text)))

(defun ffmpeg-transient-caps-parse-muxer-help (text)
  "Return the data in TEXT, the output of \"ffmpeg -h muxer=NAME\".
The result is a plist with the keys :extensions, :video, :audio, and
:subtitle."
  (let ((exts (ffmpeg-transient-caps--field text "Common extensions")))
    (list :extensions (and exts (split-string exts "," t " "))
          :video (ffmpeg-transient-caps--field text "Default video codec")
          :audio (ffmpeg-transient-caps--field text "Default audio codec")
          :subtitle (ffmpeg-transient-caps--field text "Default subtitle codec"))))

(defun ffmpeg-transient-caps--strip-paren (desc regexp)
  "Remove the first match of REGEXP from DESC.
Return a cons of the new DESC and the first group of the match."
  (if (string-match regexp desc)
      (cons (string-trim (replace-match "" t t desc))
            (match-string 1 desc))
    (cons desc nil)))

(defun ffmpeg-transient-caps-parse-encoder-help (text)
  "Return the options in TEXT, the output of \"ffmpeg -h encoder=NAME\".
Each element is a plist with the keys :name, :type, :description,
:default, :min, :max, and :values.  The value of :values is an alist
of (VALUE . DESCRIPTION) for the named values of the option."
  (let (result current values)
    (cl-flet ((finish ()
                (when current
                  (push (plist-put current :values (nreverse values)) result)
                  (setq current nil values nil))))
      (dolist (line (split-string text "\n"))
        (cond
         ((string-match
           "\\`  -\\(\\S-+\\) +<\\([^>]+\\)> +[A-Z.]\\{11\\} ?\\(.*\\)\\'" line)
          (finish)
          (let* ((name (match-string 1 line))
                 (type (match-string 2 line))
                 (desc (match-string 3 line))
                 (d (ffmpeg-transient-caps--strip-paren
                     desc " *(default \\([^)]*\\))"))
                 (r (ffmpeg-transient-caps--strip-paren
                     (car d) " *(from \\([^)]*\\))"))
                 (default (cdr d))
                 (range (and (cdr r) (split-string (cdr r) " to "))))
            (when (and default (string-match "\\`\"\\(.*\\)\"\\'" default))
              (setq default (match-string 1 default)))
            (setq current (list :name name :type type :description (car r)
                                :default default
                                :min (car range) :max (cadr range)))))
         ((and current
               (string-match
                "\\` \\{4,\\}\\(\\S-+\\)\\(?: +\\S-+\\)? +[A-Z.]\\{11\\} ?\\(.*\\)\\'"
                line))
          (push (cons (match-string 1 line) (match-string 2 line)) values))
         (t (finish))))
      (finish))
    (nreverse result)))

;;;; Running ffmpeg

(defun ffmpeg-transient-caps--run (&rest args)
  "Run ffmpeg with \"-hide_banner\" and ARGS.
Return the text that ffmpeg writes to standard output and standard error."
  (let ((program (ffmpeg-transient--program 'ffmpeg-transient-ffmpeg-program)))
    (with-temp-buffer
      (apply #'call-process program nil t nil "-hide_banner" args)
      (buffer-string))))

;;;; Cache

(defvar ffmpeg-transient-caps--key nil
  "A cons of the program value and the cache key for that program.")

(defvar ffmpeg-transient-caps--cache (make-hash-table :test #'equal)
  "The cache of parsed ffmpeg data.")

(defun ffmpeg-transient-caps--cache-key ()
  "Return the cache key for the current ffmpeg program.
The key is a cons of the program path and the first line of its
version text.  This function computes the key one time for each value
of `ffmpeg-transient-ffmpeg-program'."
  (if (equal (car ffmpeg-transient-caps--key) ffmpeg-transient-ffmpeg-program)
      (cdr ffmpeg-transient-caps--key)
    (let* ((path (ffmpeg-transient--program 'ffmpeg-transient-ffmpeg-program))
           (version (car (split-string (ffmpeg-transient-caps--run "-version")
                                       "\n")))
           (key (cons path version)))
      (setq ffmpeg-transient-caps--key (cons ffmpeg-transient-ffmpeg-program key))
      key)))

(defun ffmpeg-transient-caps--cached (what thunk)
  "Return the cached value for WHAT.
If the cache has no value, call THUNK and keep its value."
  (let* ((key (cons (ffmpeg-transient-caps--cache-key) what))
         (value (gethash key ffmpeg-transient-caps--cache 'none)))
    (if (eq value 'none)
        (puthash key (funcall thunk) ffmpeg-transient-caps--cache)
      value)))

(defun ffmpeg-transient-caps-refresh ()
  "Clear the cache of ffmpeg data.
The next request runs ffmpeg again."
  (interactive)
  (setq ffmpeg-transient-caps--key nil)
  (clrhash ffmpeg-transient-caps--cache))

;;;; Accessors

(defun ffmpeg-transient-caps-encoders ()
  "Return the list of encoders of the current ffmpeg."
  (ffmpeg-transient-caps--cached
   'encoders
   (lambda ()
     (ffmpeg-transient-caps-parse-encoders
      (ffmpeg-transient-caps--run "-encoders")))))

(defun ffmpeg-transient-caps-codecs ()
  "Return the hash table of codecs of the current ffmpeg."
  (ffmpeg-transient-caps--cached
   'codecs
   (lambda ()
     (ffmpeg-transient-caps-parse-codecs (ffmpeg-transient-caps--run "-codecs")))))

(defun ffmpeg-transient-caps-muxers ()
  "Return the list of muxers of the current ffmpeg."
  (ffmpeg-transient-caps--cached
   'muxers
   (lambda ()
     (ffmpeg-transient-caps-parse-muxers (ffmpeg-transient-caps--run "-muxers")))))

(defun ffmpeg-transient-caps-muxer (name)
  "Return the help data for the muxer NAME."
  (ffmpeg-transient-caps--cached
   (cons 'muxer name)
   (lambda ()
     (ffmpeg-transient-caps-parse-muxer-help
      (ffmpeg-transient-caps--run "-h" (concat "muxer=" name))))))

(defun ffmpeg-transient-caps-encoder-options (name)
  "Return the list of options of the encoder NAME."
  (ffmpeg-transient-caps--cached
   (cons 'encoder name)
   (lambda ()
     (ffmpeg-transient-caps-parse-encoder-help
      (ffmpeg-transient-caps--run "-h" (concat "encoder=" name))))))

(defun ffmpeg-transient-caps-encoder-codec (name)
  "Return the codec of the encoder NAME, or nil if ffmpeg has no such encoder."
  (plist-get (cl-find name (ffmpeg-transient-caps-encoders)
                      :key (lambda (e) (plist-get e :name)) :test #'equal)
             :codec))

(provide 'ffmpeg-transient-caps)
;;; ffmpeg-transient-caps.el ends here
