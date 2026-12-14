;;; elff-complete.el --- Completion for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives completion tables for choices from a fixed set.  The
;; candidates are the real ffmpeg names, so the user learns the ffmpeg
;; terms.  Each table has a category, an annotation function, and a
;; group function.  Thus packages such as Marginalia and Embark can use
;; the tables.

;;; Code:

(require 'cl-lib)
(require 'elff-caps)
(require 'elff-data)
(require 'elff-probe)
(require 'elff-render)
(require 'elff-store)
(require 'elff-text)

(defun elff-complete-table (candidates category &optional annotate group)
  "Return a completion table for the list CANDIDATES.
CATEGORY is the completion category.  ANNOTATE is a function that takes
a candidate and returns its text or nil.  GROUP is a function that
takes a candidate and returns its group name.  The table keeps the
order of CANDIDATES."
  (let ((metadata
         `(metadata
           (category . ,category)
           (display-sort-function . identity)
           (cycle-sort-function . identity)
           ,@(when annotate
               `((annotation-function
                  . ,(lambda (cand)
                       (let ((text (funcall annotate cand)))
                         (when text
                           (concat "  " (propertize text 'face
                                                    'completions-annotations))))))))
           ,@(when group
               `((group-function
                  . ,(lambda (cand transform)
                       (if transform cand (funcall group cand)))))))))
    (lambda (string pred action)
      (if (eq action 'metadata)
          metadata
        (complete-with-action action candidates string pred)))))

;;;; Encoders

(defun elff-complete--encoder-candidates (type &optional muxer)
  "Return the names of the encoders for streams of TYPE.
The list starts with \"copy\".  If MUXER is non-nil, the list has only
the encoders whose codec the muxer can hold.  If the table
`elff-data-container-codecs' has no row for MUXER, the list
has all encoders of TYPE."
  (cons "copy"
        (delq nil
              (mapcar (lambda (enc)
                        (when (and (eq (plist-get enc :type) type)
                                   (or (null muxer)
                                       (elff-codec-fits-p
                                        muxer (plist-get enc :codec) type)))
                          (plist-get enc :name)))
                      (elff-caps-encoders)))))

(defun elff-complete--encoder-group (name transform)
  "Return the completion group of the encoder NAME.
If TRANSFORM is non-nil, return NAME."
  (cond (transform name)
        ((equal name "copy") "Copy")
        ((plist-get (elff-text--gpu name) :group))
        (t "Software")))

(defun elff-complete--encoder-table (type muxer)
  "Return the completion table for encoders of TYPE.
MUXER has the same meaning as in
`elff-complete--encoder-candidates'."
  (let ((codecs (elff-caps-codecs))
        (encoders (elff-caps-encoders)))
    (elff-complete-table
     (elff-complete--encoder-candidates type muxer)
     'ffmpeg-encoder
     (lambda (name)
       (elff-text-encoder
        (or (cl-find name encoders :key (lambda (e) (plist-get e :name))
                     :test #'equal)
            (list :name name))
        codecs))
     (lambda (name) (elff-complete--encoder-group name nil)))))

(defun elff-read-encoder (type &optional muxer)
  "Read the name of an encoder for streams of TYPE and return it.
MUXER has the same meaning as in
`elff-complete--encoder-candidates'."
  (completing-read (format "%s encoder: " (capitalize (symbol-name type)))
                   (elff-complete--encoder-table type muxer)
                   nil t))

;;;; Containers

(defun elff-read-container ()
  "Read the name of a muxer and return it.
The common muxers come first."
  (let* ((all (mapcar (lambda (m) (plist-get m :name))
                      (elff-caps-muxers)))
         (common (cl-remove-if-not (lambda (n) (member n all))
                                   (mapcar #'car elff-text-containers)))
         (other (cl-remove-if (lambda (n) (member n common)) all)))
    (completing-read
     "Container: "
     (elff-complete-table
      (append common other) 'ffmpeg-container
      #'elff-text-container
      (lambda (n) (if (member n common) "Common" "Other")))
     nil t)))

;;;; Option values

(defun elff-complete--option-values (encoder option)
  "Return the list of values of OPTION of ENCODER, or nil if it has none.
The values come from ffmpeg.  If ffmpeg gives no values, they come from
`elff-data-option-values'."
  (or (mapcar #'car
              (plist-get (cl-find option (elff-caps-encoder-options encoder)
                                  :key (lambda (o) (plist-get o :name))
                                  :test #'equal)
                         :values))
      (cdr (assoc (cons encoder option) elff-data-option-values))))

(defun elff-read-option-value (encoder option)
  "Read a value for OPTION of ENCODER and return it.
If OPTION has a list of values, the user selects one of them.  If not, the
user types a value."
  (let ((values (elff-complete--option-values encoder option))
        (prompt (format "Value of -%s: " option)))
    (if values
        (completing-read
         prompt
         (elff-complete-table
          values 'ffmpeg-option-value
          (lambda (v) (elff-text-option-value option v)))
         nil t)
      (read-string prompt))))

(defun elff-read-encoder-option (encoder)
  "Read the name of an option of ENCODER and return it.
Signal a `user-error' if ffmpeg gives no options for ENCODER."
  (let ((options (or (elff-caps-encoder-options encoder)
                     (user-error "The program ffmpeg gives no options for the encoder %s"
                                 encoder))))
    (completing-read
     (format "Option of %s: " encoder)
     (elff-complete-table
      (mapcar (lambda (o) (plist-get o :name)) options)
      'ffmpeg-option
      (lambda (name)
        (let ((o (cl-find name options :key (lambda (o) (plist-get o :name))
                          :test #'equal)))
          (concat (format "Type: %s." (plist-get o :type))
                  (when (plist-get o :default)
                    (format " Default: %s." (plist-get o :default)))))))
     nil t)))

;;;; Filters

(defun elff-read-filter (candidates)
  "Read the name of a filter from CANDIDATES and return it.
CANDIDATES is a list of filter plists from `elff-caps-filters'."
  (completing-read
   "Filter: "
   (elff-complete-table
    (mapcar (lambda (f) (plist-get f :name)) candidates)
    'ffmpeg-filter
    (lambda (name)
      (elff-text-filter
       (cl-find name candidates :key (lambda (f) (plist-get f :name))
                :test #'equal))))
   nil t))

(defun elff-filter-value-valid-p (option value)
  "Return nil if VALUE is valid for OPTION, or else a string with the reason.
OPTION is an option plist of a filter.  The function checks only
plain numbers of int and float options against the range, bare names
of such options, and boolean options.  It leaves all other values, for
example expressions, to the dry run of ffmpeg."
  (let* ((type (plist-get option :type))
         (min (plist-get option :min))
         (max (plist-get option :max))
         (number "\\`[-+]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\'")
         (n (and (string-match-p number value) (string-to-number value))))
    (cond
     ((assoc value (plist-get option :values)) nil)
     ((member type '("int" "int64" "uint64" "float" "double"))
      (cond
       ((string-match-p "\\`[A-Za-z_]+\\'" value)
        (unless (member value '("PI" "E" "PHI"))
          (format "%s is not a number or a name of a value" value)))
       ((null n) nil)
       ((and (member type '("int" "int64" "uint64"))
             (string-search "." value))
        (format "%s is not an integer" value))
       ((and min (string-match-p number min) (< n (string-to-number min)))
        (format "%s is less than the minimum %s" value min))
       ((and max (string-match-p number max) (> n (string-to-number max)))
        (format "%s is more than the maximum %s" value max))))
     ((equal type "boolean")
      (unless (member (downcase value)
                      '("true" "false" "1" "0" "yes" "no" "on" "off"
                        "y" "n" "enable" "disable" "auto"))
        (format "%s is not a boolean value" value))))))

(defconst elff-complete--enable-option
  '(:name "enable" :type "string"
    :hint "an expression such as between(t,10,20)"
    :note "Expression that enables the filter.")
  "The option plist for the enable option of a filter with timeline support.")

(defconst elff-complete--done "(done)"
  "The candidate that ends the reading of filter options.
It is the first candidate.  Some completion interfaces, for example
Vertico, select the first candidate when the user types RET on an
empty input.")

(defun elff-complete--value-prompt (option)
  "Return the prompt to read a value of OPTION."
  (let ((min (plist-get option :min))
        (max (plist-get option :max)))
    (format "Value of %s (%s): " (plist-get option :name)
            (or (plist-get option :hint)
                (concat (plist-get option :type)
                        (when (and min max) (format ", %s to %s" min max)))))))

(defun elff-complete--option-note (option)
  "Return the annotation text for the filter OPTION.
The text has the type, the range, and the default of OPTION."
  (let ((min (plist-get option :min))
        (max (plist-get option :max))
        (default (plist-get option :default)))
    (string-join
     (delq nil (list (format "Type: %s." (plist-get option :type))
                     (when (and min max) (format "Range: %s to %s." min max))
                     (when default (format "Default: %s." default))
                     (plist-get option :note)))
     " ")))

(defun elff-complete--read-filter-value (option current)
  "Read a value of OPTION and return it.
CURRENT is the current value or nil.  The function asks again if the
value is not valid.  An empty value is always valid."
  (let ((prompt (elff-complete--value-prompt option))
        (values (mapcar #'car (plist-get option :values)))
        value reason)
    (while (progn
             (setq value (if values
                             (completing-read
                              prompt
                              (elff-complete-table
                               values 'ffmpeg-option-value
                               nil)
                              nil nil current)
                           (read-string prompt current))
                   reason (and (not (string-empty-p value))
                               (elff-filter-value-valid-p option value)))
             reason)
      (message "%s" reason)
      (sit-for 1))
    value))

(defun elff-read-filter-args (name &optional args)
  "Read the arguments of the filter NAME and return them.
ARGS is the alist of the current arguments.  Each element is a cons
\(KEY . VALUE).  A positional argument has a nil KEY.  If the filter has
one option and no timeline support, the function reads only the value
of that option.  If not, the function reads option names until the
user selects the first candidate, \"(done)\", or gives an empty name.
An empty value removes the option."
  (let* ((options (plist-get (elff-caps-filter-help name) :options))
         (timeline (plist-get (elff-caps-filter name) :timeline))
         (all (append options
                      (when timeline
                        (list elff-complete--enable-option))))
         (args (mapcar (lambda (c) (cons (car c) (cdr c))) args)))
    (cl-flet ((edit (option)
                (let* ((key (plist-get option :name))
                       (cell (and key (assoc key args)))
                       (value (elff-complete--read-filter-value
                               option (cdr cell))))
                  (cond ((string-empty-p value)
                         (setq args (delq cell args)))
                        (cell (setcdr cell value))
                        (t (setq args (append args (list (cons key value)))))))))
      (if (and (= (length all) 1) (not timeline))
          (edit (car all))
        (let ((done elff-complete--done)
              key)
          (while (not (member
                       (setq key (completing-read
                                  (format "Option of %s: " name)
                                  (elff-complete-table
                                   (cons done
                                         (mapcar (lambda (o) (plist-get o :name)) all))
                                   'ffmpeg-option
                                   (lambda (n)
                                     (if (equal n done)
                                         "End.  Keep the options that are set now."
                                       (elff-complete--option-note
                                        (cl-find n all :test #'equal
                                                 :key (lambda (o) (plist-get o :name)))))))
                                  nil t))
                       (list "" done)))
            (edit (cl-find key all :test #'equal
                           :key (lambda (o) (plist-get o :name))))))))
    args))

(defun elff-read-pad (prompt pads)
  "Read a pad with PROMPT from PADS and return its label.
PADS is a list of plists with the keys :label, :type, :source, :text,
and :used."
  (completing-read
   prompt
   (elff-complete-table
    (mapcar (lambda (p) (plist-get p :label)) pads)
    'ffmpeg-pad
    (lambda (label)
      (elff-text-pad
       (cl-find label pads :key (lambda (p) (plist-get p :label))
                :test #'equal))))
   nil t))

;;;; Presets and history

(defun elff-read-preset ()
  "Read the name of a preset and return the preset.
Signal a `user-error' if no preset exists."
  (let ((all (or (elff-presets-all)
                 (user-error "No preset exists.  Save a preset from the menu first"))))
    (nth 1 (assoc
            (completing-read
             "Preset: "
             (elff-complete-table
              (mapcar #'car all) 'ffmpeg-preset
              (lambda (name)
                (let ((row (assoc name all)))
                  (string-join
                   (delq nil (list (elff-preset-description (nth 1 row))
                                   (if (eq (nth 2 row) 'config)
                                       "From your config."
                                     "From the presets file.")))
                   " "))))
             nil t)
            all))))

(defun elff--history-text (entry)
  "Return the command text of the history ENTRY on one line.
The text is only a label.  A wrapped :shell command shows with its line
continuations joined."
  (or (when-let* ((shell (plist-get entry :shell)))
        (replace-regexp-in-string "[ \t]*\\\\\n[ \t]*" " " shell))
      (elff-render-display
       (elff-render (elff-cmd-from-plist
                                 (plist-get entry :cmd))))))

(defun elff-read-history ()
  "Read a command from the history and return its history entry.
Signal a `user-error' if the history is empty."
  (unless elff-history
    (user-error "The history is empty"))
  (let (rows)
    (dolist (entry elff-history)
      (let ((text (elff--history-text entry)))
        (unless (assoc text rows)
          (push (cons text entry) rows))))
    (setq rows (nreverse rows))
    (cdr (assoc
          (completing-read
           "Command: "
           (elff-complete-table
            (mapcar #'car rows) 'ffmpeg-history
            (lambda (text)
              (format-time-string "%Y-%m-%d %H:%M"
                                  (plist-get (cdr (assoc text rows)) :time))))
           nil t)
          rows))))

(provide 'elff-complete)
;;; elff-complete.el ends here
