;;; ffmpeg-transient-complete.el --- Completion for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives completion tables for choices from a fixed set.  The
;; candidates are the real ffmpeg names, so the user learns the ffmpeg
;; terms.  Each table has a category, an annotation function, and a
;; group function.  Thus packages such as Marginalia and Embark can use
;; the tables.

;;; Code:

(require 'cl-lib)
(require 'ffmpeg-transient-caps)
(require 'ffmpeg-transient-data)
(require 'ffmpeg-transient-probe)
(require 'ffmpeg-transient-render)
(require 'ffmpeg-transient-store)
(require 'ffmpeg-transient-text)

(defun ffmpeg-transient-complete-table (candidates category &optional annotate group)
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

(defun ffmpeg-transient-complete--encoder-candidates (type &optional muxer)
  "Return the names of the encoders for streams of TYPE.
The list starts with \"copy\".  If MUXER is non-nil, the list has only
the encoders whose codec the muxer can hold.  If the table
`ffmpeg-transient-data-container-codecs' has no row for MUXER, the list
has all encoders of TYPE."
  (cons "copy"
        (delq nil
              (mapcar (lambda (enc)
                        (when (and (eq (plist-get enc :type) type)
                                   (or (null muxer)
                                       (ffmpeg-transient-codec-fits-p
                                        muxer (plist-get enc :codec) type)))
                          (plist-get enc :name)))
                      (ffmpeg-transient-caps-encoders)))))

(defun ffmpeg-transient-complete--encoder-group (name transform)
  "Return the completion group of the encoder NAME.
If TRANSFORM is non-nil, return NAME."
  (cond (transform name)
        ((equal name "copy") "Copy")
        ((plist-get (ffmpeg-transient-text--gpu name) :group))
        (t "Software")))

(defun ffmpeg-transient-complete--encoder-table (type muxer)
  "Return the completion table for encoders of TYPE.
MUXER has the same meaning as in
`ffmpeg-transient-complete--encoder-candidates'."
  (let ((codecs (ffmpeg-transient-caps-codecs))
        (encoders (ffmpeg-transient-caps-encoders)))
    (ffmpeg-transient-complete-table
     (ffmpeg-transient-complete--encoder-candidates type muxer)
     'ffmpeg-encoder
     (lambda (name)
       (ffmpeg-transient-text-encoder
        (or (cl-find name encoders :key (lambda (e) (plist-get e :name))
                     :test #'equal)
            (list :name name))
        codecs))
     (lambda (name) (ffmpeg-transient-complete--encoder-group name nil)))))

(defun ffmpeg-transient-read-encoder (type &optional muxer)
  "Read the name of an encoder for streams of TYPE and return it.
MUXER has the same meaning as in
`ffmpeg-transient-complete--encoder-candidates'."
  (completing-read (format "%s encoder: " (capitalize (symbol-name type)))
                   (ffmpeg-transient-complete--encoder-table type muxer)
                   nil t))

;;;; Containers

(defun ffmpeg-transient-read-container ()
  "Read the name of a muxer and return it.
The common muxers come first."
  (let* ((all (mapcar (lambda (m) (plist-get m :name))
                      (ffmpeg-transient-caps-muxers)))
         (common (cl-remove-if-not (lambda (n) (member n all))
                                   (mapcar #'car ffmpeg-transient-text-containers)))
         (other (cl-remove-if (lambda (n) (member n common)) all)))
    (completing-read
     "Container: "
     (ffmpeg-transient-complete-table
      (append common other) 'ffmpeg-container
      #'ffmpeg-transient-text-container
      (lambda (n) (if (member n common) "Common" "Other")))
     nil t)))

;;;; Streams

(defun ffmpeg-transient-read-streams (media types &optional multiple)
  "Read one or more streams of MEDIA and return their specifiers.
TYPES is a list of stream types to offer.  If MULTIPLE is non-nil, the
user can select more than one stream."
  (let* ((streams (cl-remove-if-not
                   (lambda (s) (memq (ffmpeg-transient-stream-type s) types))
                   (ffmpeg-transient-media-streams media)))
         (specs (mapcar #'ffmpeg-transient-stream-spec streams))
         (find (lambda (spec)
                 (cl-find spec streams :key #'ffmpeg-transient-stream-spec
                          :test #'equal)))
         (table (ffmpeg-transient-complete-table
                 specs 'ffmpeg-stream
                 (lambda (spec) (ffmpeg-transient-text-stream (funcall find spec)))
                 (lambda (spec)
                   (pcase (ffmpeg-transient-stream-type (funcall find spec))
                     ('video "Video") ('audio "Audio") ('subtitle "Subtitles")
                     (_ "Other"))))))
    (if multiple
        (completing-read-multiple "Streams: " table nil t)
      (list (completing-read "Stream: " table nil t)))))

;;;; Option values

(defun ffmpeg-transient-complete--option-values (encoder option)
  "Return the list of values of OPTION of ENCODER, or nil if it has none.
The values come from ffmpeg.  If ffmpeg gives no values, they come from
`ffmpeg-transient-data-option-values'."
  (or (mapcar #'car
              (plist-get (cl-find option (ffmpeg-transient-caps-encoder-options encoder)
                                  :key (lambda (o) (plist-get o :name))
                                  :test #'equal)
                         :values))
      (cdr (assoc (cons encoder option) ffmpeg-transient-data-option-values))))

(defun ffmpeg-transient-read-option-value (encoder option)
  "Read a value for OPTION of ENCODER and return it.
If OPTION has a list of values, the user selects one of them.  If not, the
user types a value."
  (let ((values (ffmpeg-transient-complete--option-values encoder option))
        (prompt (format "Value of -%s: " option)))
    (if values
        (completing-read
         prompt
         (ffmpeg-transient-complete-table
          values 'ffmpeg-option-value
          (lambda (v) (ffmpeg-transient-text-option-value option v)))
         nil t)
      (read-string prompt))))

(defun ffmpeg-transient-read-encoder-option (encoder)
  "Read the name of an option of ENCODER and return it.
Signal a `user-error' if ffmpeg gives no options for ENCODER."
  (let ((options (or (ffmpeg-transient-caps-encoder-options encoder)
                     (user-error "The program ffmpeg gives no options for the encoder %s"
                                 encoder))))
    (completing-read
     (format "Option of %s: " encoder)
     (ffmpeg-transient-complete-table
      (mapcar (lambda (o) (plist-get o :name)) options)
      'ffmpeg-option
      (lambda (name)
        (let ((o (cl-find name options :key (lambda (o) (plist-get o :name))
                          :test #'equal)))
          (concat (format "Type: %s." (plist-get o :type))
                  (when (plist-get o :default)
                    (format " Default: %s." (plist-get o :default)))))))
     nil t)))

;;;; Presets and history

(defun ffmpeg-transient-read-preset ()
  "Read the name of a preset and return the preset.
Signal a `user-error' if no preset exists."
  (let ((all (or (ffmpeg-transient-presets-all)
                 (user-error "No preset exists.  Save a preset from the menu first"))))
    (nth 1 (assoc
            (completing-read
             "Preset: "
             (ffmpeg-transient-complete-table
              (mapcar #'car all) 'ffmpeg-preset
              (lambda (name)
                (let ((row (assoc name all)))
                  (string-join
                   (delq nil (list (ffmpeg-transient-preset-description (nth 1 row))
                                   (if (eq (nth 2 row) 'config)
                                       "From your config."
                                     "From the presets file.")))
                   " "))))
             nil t)
            all))))

(defun ffmpeg-transient--history-text (entry)
  "Return the command text of the history ENTRY."
  (or (plist-get entry :shell)
      (ffmpeg-transient-render-display
       (ffmpeg-transient-render (ffmpeg-transient-cmd-from-plist
                                 (plist-get entry :cmd))))))

(defun ffmpeg-transient-read-history ()
  "Read a command from the history and return its history entry.
Signal a `user-error' if the history is empty."
  (unless ffmpeg-transient-history
    (user-error "The history is empty"))
  (let (rows)
    (dolist (entry ffmpeg-transient-history)
      (let ((text (ffmpeg-transient--history-text entry)))
        (unless (assoc text rows)
          (push (cons text entry) rows))))
    (setq rows (nreverse rows))
    (cdr (assoc
          (completing-read
           "Command: "
           (ffmpeg-transient-complete-table
            (mapcar #'car rows) 'ffmpeg-history
            (lambda (text)
              (format-time-string "%Y-%m-%d %H:%M"
                                  (plist-get (cdr (assoc text rows)) :time))))
           nil t)
          rows))))

(provide 'ffmpeg-transient-complete)
;;; ffmpeg-transient-complete.el ends here
