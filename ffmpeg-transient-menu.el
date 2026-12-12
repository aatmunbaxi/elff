;;; ffmpeg-transient-menu.el --- Transient menus for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives the transient menu.  The menu holds a session in
;; the scope of the prefix.  The session has the command template, the
;; input files, and the probe data of the first file.
;;
;; Each field of the menu is an infix of the class
;; `ffmpeg-transient-field'.  A field reads a value, gives the value to
;; a setter, and shows the current value from a getter.  The setters
;; change the command template in the session.
;;
;; The header of the menu shows the first input file, the warnings, and
;; the command for the first file.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'sh-script)
(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-model)
(require 'ffmpeg-transient-render)
(require 'ffmpeg-transient-caps)
(require 'ffmpeg-transient-probe)
(require 'ffmpeg-transient-data)
(require 'ffmpeg-transient-tasks)
(require 'ffmpeg-transient-apply)
(require 'ffmpeg-transient-run)
(require 'ffmpeg-transient-store)
(require 'ffmpeg-transient-complete)

(defface ffmpeg-transient-command
  '((t :inherit font-lock-string-face))
  "The face for the command in the menu header."
  :group 'ffmpeg-transient)

;;;; Session

(cl-defstruct (ffmpeg-transient-session (:copier nil))
  "The state of one menu.
CMD is the command template.  FILES is the list of absolute input
paths.  MEDIA is the probe data of the first file.  TASK is the task
of the menu.  If SHOW-ALL is non-nil, the menu shows all sections."
  cmd files media task show-all)

(defun ffmpeg-transient-session-new (task files &optional cmd)
  "Return a new session for TASK on the list FILES.
If CMD is non-nil, use it as the command template.  If not, make a new
command for TASK."
  (let* ((files (mapcar #'expand-file-name files))
         (media (ffmpeg-transient-probe (car files))))
    (make-ffmpeg-transient-session
     :cmd (or cmd (ffmpeg-transient-task-new task media))
     :files files
     :media media
     :task task)))

(defun ffmpeg-transient-session-preview (session)
  "Return the command of SESSION for its first file."
  (ffmpeg-transient-apply (ffmpeg-transient-session-cmd session)
                          (car (ffmpeg-transient-session-files session))))

(defun ffmpeg-transient--scope ()
  "Return the session of the active menu."
  (transient-scope 'ffmpeg-transient-menu))

(defun ffmpeg-transient--output (session)
  "Return the first output of the command template of SESSION."
  (car (ffmpeg-transient-cmd-outputs (ffmpeg-transient-session-cmd session))))

(defun ffmpeg-transient--input (session)
  "Return the first input of the command template of SESSION."
  (car (ffmpeg-transient-cmd-inputs (ffmpeg-transient-session-cmd session))))

(defun ffmpeg-transient--output-opt (session name)
  "Return the value of the output option NAME in SESSION."
  (ffmpeg-transient-opt-get
   (ffmpeg-transient-output-opts (ffmpeg-transient--output session)) name))

(defun ffmpeg-transient--encoder-muxer (session)
  "Return the muxer that limits the encoders to select for SESSION.
Return nil for the audio and subtitles tasks.  Those tasks write a
file with a name from the task, and the user can select any encoder.
The menu warns if the container cannot hold the encoder."
  (unless (memq (ffmpeg-transient-session-task session) '(audio subtitles))
    (ffmpeg-transient--session-muxer session)))

(defun ffmpeg-transient--session-muxer (session)
  "Return the muxer for the output extension of SESSION, or nil."
  (cdr (assoc (file-name-extension
               (ffmpeg-transient-expand-name
                (ffmpeg-transient-output-file (ffmpeg-transient--output session))
                (car (ffmpeg-transient-session-files session))))
              ffmpeg-transient-data-extension-muxers)))

;;;; Header

(defun ffmpeg-transient--header (session)
  "Return the header text of the menu for SESSION.
The first line names the input files.  Then come the warnings.  The
last line is the command for the first file."
  (let* ((files (ffmpeg-transient-session-files session))
         (summary (ffmpeg-transient-media-summary
                   (ffmpeg-transient-session-media session)))
         (name (file-name-nondirectory (car files)))
         (first-line (if (cdr files)
                         (format "%d files.  First file: %s: %s"
                                 (length files) name summary)
                       (format "%s: %s" name summary)))
         (warnings (mapcar (lambda (w) (concat "Warning: " w))
                           (ignore-errors
                             (ffmpeg-transient-cmd-warnings
                              (ffmpeg-transient-session-cmd session)))))
         (command (condition-case err
                      (ffmpeg-transient-render-display
                       (ffmpeg-transient-render
                        (ffmpeg-transient-session-preview session)))
                    (error (format "Error: %s" (error-message-string err))))))
    (string-join (append (list first-line)
                         warnings
                         (list (propertize command 'face 'ffmpeg-transient-command)))
                 "\n")))

(defun ffmpeg-transient--header-info ()
  "Return the header text for the active menu."
  (ffmpeg-transient--header (ffmpeg-transient--scope)))

;;;; Field class

(defclass ffmpeg-transient-field (transient-variable)
  ((getter :initarg :getter
           :documentation "A function that takes the session and returns the value text or nil.")
   (setter :initarg :setter
           :documentation "A function that takes the session and the new value.")
   (read-fn :initarg :read-fn
            :documentation "A function that takes the session and reads a new value.")
   (format :initform " %k %d %v"))
  "An infix that shows and changes one part of the session command.")

(cl-defmethod transient-init-value ((_obj ffmpeg-transient-field))
  "Do nothing.  The getter gives the value."
  nil)

;; A `user-error' in a field must not close the menu.  Thus the field
;; shows the error as a message and keeps the old value.

(defun ffmpeg-transient--field-read (obj)
  "Read a new value for OBJ.
If the reader signals a `user-error', show the error and return the
symbol `ffmpeg-transient--unchanged'."
  (condition-case err
      (funcall (oref obj read-fn) (ffmpeg-transient--scope))
    (user-error
     (message "%s" (error-message-string err))
     'ffmpeg-transient--unchanged)))

(cl-defmethod transient-infix-read ((obj ffmpeg-transient-field))
  "Read a new value for OBJ."
  (ffmpeg-transient--field-read obj))

(cl-defmethod transient-infix-set ((obj ffmpeg-transient-field) value)
  "Give VALUE to the setter of OBJ.
If VALUE is `ffmpeg-transient--unchanged', do nothing.  If the setter
signals a `user-error', show the error and keep the old value."
  (unless (eq value 'ffmpeg-transient--unchanged)
    (condition-case err
        (funcall (oref obj setter) (ffmpeg-transient--scope) value)
      (user-error (message "%s" (error-message-string err))))))

(cl-defmethod transient-infix-value ((_obj ffmpeg-transient-field))
  "Return nil.  The value of a field is not a command line argument."
  nil)

(cl-defmethod transient-format-value ((obj ffmpeg-transient-field))
  "Return the current value text of OBJ."
  (let ((value (funcall (oref obj getter) (ffmpeg-transient--scope))))
    (if (and value (not (string-empty-p value)))
        (propertize value 'face 'transient-value)
      "")))

;;;; Readers and helpers for fields

(defun ffmpeg-transient--blank-nil (string)
  "Return nil if STRING is empty or only spaces.  If not, return STRING."
  (and string (not (string-blank-p string)) (string-trim string)))

(defun ffmpeg-transient--video-encoder (session)
  "Return the video encoder of SESSION.
Signal a `user-error' if SESSION has no video encoder."
  (let ((enc (ffmpeg-transient--output-opt session "c:v")))
    (if (and enc (not (equal enc "copy")))
        enc
      (user-error "Select a video encoder first"))))

(defun ffmpeg-transient--read-number (prompt)
  "Read a number with PROMPT and return it as a string, or nil if empty."
  (let ((value (ffmpeg-transient--blank-nil (read-string prompt))))
    (when (and value (not (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" value)))
      (user-error "The value %s is not a number" value))
    value))

(defun ffmpeg-transient--set-container (session muxer)
  "Set the output container of SESSION to MUXER."
  (let* ((cmd (ffmpeg-transient-session-cmd session))
         (ext (car (plist-get (ffmpeg-transient-caps-muxer muxer) :extensions))))
    (ffmpeg-transient-set-container cmd (or ext muxer))
    ;; A muxer with no extension needs the -f option.
    (ffmpeg-transient-set-option cmd "f" (unless ext muxer))))

(defun ffmpeg-transient--codec-field (type)
  "Return the getter, setter, and reader for the encoder of TYPE."
  (let ((opt (pcase type ('video "c:v") ('audio "c:a") ('subtitle "c:s"))))
    (list :getter (lambda (s) (ffmpeg-transient--output-opt s opt))
          :setter (lambda (s v)
                    (ffmpeg-transient-set-codec (ffmpeg-transient-session-cmd s) type v))
          :read-fn (lambda (s)
                     (ffmpeg-transient-read-encoder
                      type (ffmpeg-transient--encoder-muxer s))))))

(defun ffmpeg-transient--extra-field (place)
  "Return the getter, setter, and reader for the extra arguments of PLACE.
PLACE is `input' or `output'."
  (let ((get (lambda (s)
               (if (eq place 'input)
                   (ffmpeg-transient-input-extra (ffmpeg-transient--input s))
                 (ffmpeg-transient-output-extra (ffmpeg-transient--output s))))))
    (list :getter (lambda (s) (combine-and-quote-strings (funcall get s)))
          :setter (lambda (s v)
                    (if (eq place 'input)
                        (setf (ffmpeg-transient-input-extra (ffmpeg-transient--input s)) v)
                      (setf (ffmpeg-transient-output-extra (ffmpeg-transient--output s)) v)))
          :read-fn (lambda (s)
                     (split-string-shell-command
                      (read-string (format "Extra %s arguments: " place)
                                   (combine-and-quote-strings (funcall get s))))))))

;;;; Fields

(defmacro ffmpeg-transient--define-field (name description &rest slots)
  "Define the field NAME with DESCRIPTION and the slot values SLOTS."
  (declare (indent 2))
  `(transient-define-infix ,name ()
     ,(format "Set the %s of the command." (downcase description))
     :class 'ffmpeg-transient-field
     :description ,description
     ,@slots))

(ffmpeg-transient--define-field ffmpeg-transient--f-container "Container"
  :getter (lambda (s) (file-name-extension
                       (ffmpeg-transient-output-file (ffmpeg-transient--output s))))
  :setter #'ffmpeg-transient--set-container
  :read-fn (lambda (_s) (ffmpeg-transient-read-container)))

(transient-define-infix ffmpeg-transient--f-video-codec ()
  "Set the video encoder of the command."
  :class 'ffmpeg-transient-field
  :description "Video codec"
  :getter (plist-get (ffmpeg-transient--codec-field 'video) :getter)
  :setter (plist-get (ffmpeg-transient--codec-field 'video) :setter)
  :read-fn (plist-get (ffmpeg-transient--codec-field 'video) :read-fn))

(transient-define-infix ffmpeg-transient--f-audio-codec ()
  "Set the audio encoder of the command."
  :class 'ffmpeg-transient-field
  :description "Audio codec"
  :getter (plist-get (ffmpeg-transient--codec-field 'audio) :getter)
  :setter (plist-get (ffmpeg-transient--codec-field 'audio) :setter)
  :read-fn (plist-get (ffmpeg-transient--codec-field 'audio) :read-fn))

(transient-define-infix ffmpeg-transient--f-subtitle-codec ()
  "Set the subtitle encoder of the command."
  :class 'ffmpeg-transient-field
  :description "Subtitle codec"
  :getter (plist-get (ffmpeg-transient--codec-field 'subtitle) :getter)
  :setter (plist-get (ffmpeg-transient--codec-field 'subtitle) :setter)
  :read-fn (plist-get (ffmpeg-transient--codec-field 'subtitle) :read-fn))

(ffmpeg-transient--define-field ffmpeg-transient--f-crf "CRF quality"
  :getter (lambda (s) (ffmpeg-transient--output-opt s "crf"))
  :setter (lambda (s v) (ffmpeg-transient-set-quality (ffmpeg-transient-session-cmd s) 'crf v))
  :read-fn (lambda (_s) (ffmpeg-transient--read-number
                         "CRF (a lower number gives a better quality, empty to remove): ")))

(ffmpeg-transient--define-field ffmpeg-transient--f-bitrate "Video bitrate"
  :getter (lambda (s) (ffmpeg-transient--output-opt s "b:v"))
  :setter (lambda (s v) (ffmpeg-transient-set-quality (ffmpeg-transient-session-cmd s) 'bitrate v))
  :read-fn (lambda (_s) (ffmpeg-transient--blank-nil
                         (read-string "Video bitrate (for example 2M, empty to remove): "))))

(ffmpeg-transient--define-field ffmpeg-transient--f-preset "Encoder preset"
  :getter (lambda (s) (ffmpeg-transient--output-opt s "preset"))
  :setter (lambda (s v) (ffmpeg-transient-set-option (ffmpeg-transient-session-cmd s) "preset" v))
  :read-fn (lambda (s) (ffmpeg-transient--blank-nil
                        (ffmpeg-transient-read-option-value
                         (ffmpeg-transient--video-encoder s) "preset"))))

(ffmpeg-transient--define-field ffmpeg-transient--f-tune "Encoder tune"
  :getter (lambda (s) (ffmpeg-transient--output-opt s "tune"))
  :setter (lambda (s v) (ffmpeg-transient-set-option (ffmpeg-transient-session-cmd s) "tune" v))
  :read-fn (lambda (s) (ffmpeg-transient--blank-nil
                        (ffmpeg-transient-read-option-value
                         (ffmpeg-transient--video-encoder s) "tune"))))

(ffmpeg-transient--define-field ffmpeg-transient--f-encoder-option "Encoder option"
  :getter #'ignore
  :setter (lambda (s v)
            (ffmpeg-transient-set-option (ffmpeg-transient-session-cmd s) (car v) (cdr v)))
  :read-fn (lambda (s)
             (let* ((enc (ffmpeg-transient--video-encoder s))
                    (name (ffmpeg-transient-read-encoder-option enc)))
               (cons name (ffmpeg-transient--blank-nil
                           (ffmpeg-transient-read-option-value enc name))))))

(ffmpeg-transient--define-field ffmpeg-transient--f-streams "Streams"
  :getter (lambda (s) (string-join (ffmpeg-transient-output-maps (ffmpeg-transient--output s)) " "))
  :setter (lambda (s v) (ffmpeg-transient-set-streams (ffmpeg-transient-session-cmd s) v))
  :read-fn (lambda (s) (delq nil (mapcar #'ffmpeg-transient--blank-nil
                                         (ffmpeg-transient-read-streams
                                          (ffmpeg-transient-session-media s)
                                          '(video audio subtitle) t)))))

(ffmpeg-transient--define-field ffmpeg-transient--f-output-pattern "Output name"
  :getter (lambda (s) (ffmpeg-transient-output-file (ffmpeg-transient--output s)))
  :setter (lambda (s v) (ffmpeg-transient-set-output-pattern (ffmpeg-transient-session-cmd s) v))
  :read-fn (lambda (s)
             (or (ffmpeg-transient--blank-nil
                  (read-string "Output name ({base} {ext} {dir} {n}): "
                               (ffmpeg-transient-output-file (ffmpeg-transient--output s))))
                 (user-error "The output name must not be empty"))))

(ffmpeg-transient--define-field ffmpeg-transient--f-overwrite "Overwrite files"
  :getter (lambda (s) (when (ffmpeg-transient-opt-has-p
                             (ffmpeg-transient-cmd-global (ffmpeg-transient-session-cmd s)) "y")
                        "yes"))
  :setter (lambda (s v) (ffmpeg-transient-set-overwrite (ffmpeg-transient-session-cmd s) v))
  :read-fn (lambda (s) (not (ffmpeg-transient-opt-has-p
                             (ffmpeg-transient-cmd-global (ffmpeg-transient-session-cmd s)) "y"))))

(transient-define-infix ffmpeg-transient--f-input-extra ()
  "Set the extra input arguments of the command."
  :class 'ffmpeg-transient-field
  :description "Input arguments"
  :getter (plist-get (ffmpeg-transient--extra-field 'input) :getter)
  :setter (plist-get (ffmpeg-transient--extra-field 'input) :setter)
  :read-fn (plist-get (ffmpeg-transient--extra-field 'input) :read-fn))

(transient-define-infix ffmpeg-transient--f-output-extra ()
  "Set the extra output arguments of the command."
  :class 'ffmpeg-transient-field
  :description "Output arguments"
  :getter (plist-get (ffmpeg-transient--extra-field 'output) :getter)
  :setter (plist-get (ffmpeg-transient--extra-field 'output) :setter)
  :read-fn (plist-get (ffmpeg-transient--extra-field 'output) :read-fn))

;;;; Actions

(defun ffmpeg-transient--existing-outputs (cmd)
  "Return the output files of CMD that exist."
  (cl-remove-if-not #'file-exists-p
                    (mapcar #'ffmpeg-transient-output-file
                            (ffmpeg-transient-cmd-outputs cmd))))

(defun ffmpeg-transient--no-overwrite-p (cmd)
  "Return non-nil if CMD does not write over files that exist."
  (ffmpeg-transient-opt-has-p (ffmpeg-transient-cmd-global cmd) "n"))

(defun ffmpeg-transient--history-add-cmd (cmd)
  "Add CMD to the history."
  (ffmpeg-transient-history-add
   (list :time (float-time) :cmd (ffmpeg-transient-cmd-to-plist cmd))))

(defun ffmpeg-transient--run-duration (cmd duration)
  "Return the length in seconds of the output of CMD, or nil if unknown.
DURATION is the length of the input.  The trim times of the first
input of CMD shorten the output."
  (let* ((opts (ffmpeg-transient-input-opts (car (ffmpeg-transient-cmd-inputs cmd))))
         (start (ffmpeg-transient-opt-get opts "ss"))
         (end (ffmpeg-transient-opt-get opts "to"))
         (from (if start (ffmpeg-transient-timestamp-seconds start) 0.0))
         (to (if end
                 (let ((seconds (ffmpeg-transient-timestamp-seconds end)))
                   (if duration (min seconds duration) seconds))
               duration)))
    (and to (max 0.0 (- to from)))))

(defun ffmpeg-transient--run-single (session)
  "Run the command of SESSION on its one file."
  (let* ((file (car (ffmpeg-transient-session-files session)))
         (media (ffmpeg-transient-session-media session))
         (cmd (ffmpeg-transient-apply (ffmpeg-transient-session-cmd session)
                                      file 1 media)))
    (ffmpeg-transient-check-outputs (list cmd))
    (let ((existing (ffmpeg-transient--existing-outputs cmd)))
      (when (and existing (ffmpeg-transient--no-overwrite-p cmd))
        (if (y-or-n-p (format "The file %s exists.  Overwrite it? " (car existing)))
            (ffmpeg-transient-set-overwrite cmd t)
          (user-error "The command did not run"))))
    (ffmpeg-transient-run (ffmpeg-transient-render cmd)
                          :label (file-name-nondirectory file)
                          :duration (ffmpeg-transient--run-duration
                                     cmd (ffmpeg-transient-media-duration media)))
    (ffmpeg-transient--history-add-cmd cmd)))

(defun ffmpeg-transient--run-batch (session)
  "Run the command of SESSION on each of its files, one at a time."
  (let* ((n 0)
         (items
          (mapcar
           (lambda (file)
             (cl-incf n)
             (let ((label (file-name-nondirectory file)))
               (condition-case err
                   (let* ((media (ffmpeg-transient-probe file))
                          (cmd (ffmpeg-transient-apply
                                (ffmpeg-transient-session-cmd session) file n media)))
                     (list :label label :cmd cmd
                           :duration (ffmpeg-transient--run-duration
                                      cmd (ffmpeg-transient-media-duration media))))
                 (user-error
                  (list :label label :skip (error-message-string err))))))
           (ffmpeg-transient-session-files session)))
         (runnable (cl-remove-if (lambda (i) (plist-get i :skip)) items)))
    (ffmpeg-transient-check-outputs
     (mapcar (lambda (i) (plist-get i :cmd)) runnable))
    (let ((existing (cl-remove-if-not
                     (lambda (i)
                       (let ((cmd (plist-get i :cmd)))
                         (and (ffmpeg-transient--existing-outputs cmd)
                              (ffmpeg-transient--no-overwrite-p cmd))))
                     runnable)))
      (when existing
        (let ((overwrite (y-or-n-p (format "%d output files exist.  Overwrite them? "
                                           (length existing)))))
          (dolist (i existing)
            (if overwrite
                (ffmpeg-transient-set-overwrite (plist-get i :cmd) t)
              (plist-put i :skip "The output file exists."))))))
    (ffmpeg-transient-run-queue
     (mapcar (lambda (i)
               (if (plist-get i :skip)
                   (list :label (plist-get i :label) :skip (plist-get i :skip))
                 (ffmpeg-transient--history-add-cmd (plist-get i :cmd))
                 (list :label (plist-get i :label)
                       :argv (ffmpeg-transient-render (plist-get i :cmd))
                       :duration (plist-get i :duration))))
             items))))

(defun ffmpeg-transient--run-session (session)
  "Run the command of SESSION on all of its files.
Signal a `user-error' if Emacs cannot find the ffmpeg program."
  (ffmpeg-transient--program 'ffmpeg-transient-ffmpeg-program)
  (if (cdr (ffmpeg-transient-session-files session))
      (ffmpeg-transient--run-batch session)
    (ffmpeg-transient--run-single session)))

(defun ffmpeg-transient--copy-session (session)
  "Copy the command of SESSION for its first file to the kill ring."
  (kill-new (ffmpeg-transient-render-display
             (ffmpeg-transient-render (ffmpeg-transient-session-preview session))))
  (message "The command is in the kill ring"))

(defvar-keymap ffmpeg-transient-edit-mode-map
  :doc "The keymap for `ffmpeg-transient-edit-mode'."
  "C-c C-c" #'ffmpeg-transient-edit-run
  "C-c C-k" #'ffmpeg-transient-edit-cancel)

(define-derived-mode ffmpeg-transient-edit-mode sh-mode "ffmpeg-edit"
  "The major mode to edit one ffmpeg command before it runs.
\\<ffmpeg-transient-edit-mode-map>Type \\[ffmpeg-transient-edit-run] to \
run the command exactly as written.  Type \\[ffmpeg-transient-edit-cancel] \
to cancel.")

(defun ffmpeg-transient--edit-session (session)
  "Open a buffer to edit the command of SESSION before it runs.
Signal a `user-error' if SESSION has more than one file."
  (let ((files (ffmpeg-transient-session-files session)))
    (when (cdr files)
      (user-error "Edit works on one file.  This batch has %d files" (length files))))
  (let ((buffer (get-buffer-create "*ffmpeg-transient edit*")))
    (with-current-buffer buffer
      (ffmpeg-transient-edit-mode)
      (erase-buffer)
      (insert (ffmpeg-transient-render-display
               (ffmpeg-transient-render (ffmpeg-transient-session-preview session))))
      (setq header-line-format
            (substitute-command-keys
             "\\<ffmpeg-transient-edit-mode-map>\\[ffmpeg-transient-edit-run]: run as written.  \\[ffmpeg-transient-edit-cancel]: cancel.")))
    (pop-to-buffer buffer)))

(defun ffmpeg-transient-edit-run ()
  "Run the command in this buffer through the shell exactly as written."
  (interactive)
  (let ((text (string-trim (buffer-string))))
    (when (string-empty-p text)
      (user-error "The buffer has no command"))
    (ffmpeg-transient-run-shell text :label "edited command")
    (ffmpeg-transient-history-add (list :time (float-time) :shell text))
    (quit-window t)))

(defun ffmpeg-transient-edit-cancel ()
  "Close this buffer and do not run the command."
  (interactive)
  (quit-window t))

(defun ffmpeg-transient--save-session-preset (session name description)
  "Save the command template of SESSION as a preset with NAME and DESCRIPTION."
  (ffmpeg-transient-presets-save
   (ffmpeg-transient-preset-from-cmd name description
                                     (ffmpeg-transient-session-cmd session))))

(defun ffmpeg-transient--call-or-reopen (function)
  "Call FUNCTION with the session of the active menu.
The menu closes before this call.  If FUNCTION signals a `user-error',
show the error and open the menu again with the same session."
  (let ((session (ffmpeg-transient--scope)))
    (condition-case err
        (funcall function session)
      (user-error
       (message "%s" (error-message-string err))
       (transient-setup 'ffmpeg-transient-menu nil nil :scope session)))))

(transient-define-suffix ffmpeg-transient--do-run ()
  "Run the command."
  :description "Run"
  (interactive)
  (ffmpeg-transient--call-or-reopen #'ffmpeg-transient--run-session))

(transient-define-suffix ffmpeg-transient--do-copy ()
  "Copy the command to the kill ring."
  :description "Copy command"
  (interactive)
  (ffmpeg-transient--copy-session (ffmpeg-transient--scope)))

(transient-define-suffix ffmpeg-transient--do-edit ()
  "Edit the command before it runs."
  :description "Edit, then run"
  (interactive)
  (ffmpeg-transient--call-or-reopen #'ffmpeg-transient--edit-session))

(transient-define-suffix ffmpeg-transient--do-save ()
  "Save the command as a preset."
  :description "Save as preset"
  :transient t
  (interactive)
  (let* ((session (ffmpeg-transient--scope))
         (name (or (ffmpeg-transient--blank-nil (read-string "Preset name: "))
                   (user-error "The preset name must not be empty")))
         (description (ffmpeg-transient--blank-nil
                       (read-string "Description (optional): "))))
    (ffmpeg-transient--save-session-preset session name description)
    (message "Saved the preset %s" name)))

;;;; Sections

(defconst ffmpeg-transient--section-names
  '(("Convert" . convert) ("Scale" . scale) ("Trim" . trim)
    ("Audio" . audio) ("Subtitles" . subtitles))
  "The section for each group description in the menu.")

(defun ffmpeg-transient--section-visible-p (section)
  "Return non-nil if the menu shows the group for SECTION.
The menu shows all groups for the convert task, or if the user asks
for all groups.  For other tasks, the menu shows only the group of the
task."
  (let ((s (ffmpeg-transient--scope)))
    (or (ffmpeg-transient-session-show-all s)
        (eq (ffmpeg-transient-session-task s) 'convert)
        (eq (ffmpeg-transient-session-task s) section))))

(defun ffmpeg-transient--spec-section (spec)
  "Return the section of the group SPEC, or nil if it has none."
  (let ((args (cl-find-if (lambda (e) (and (consp e) (keywordp (car e))))
                          (append spec nil))))
    (cdr (assoc (plist-get args :description) ffmpeg-transient--section-names))))

(defun ffmpeg-transient--order-sections (children)
  "Return the group specs CHILDREN in the section order of the task.
The group of the task comes first."
  (let ((order (ffmpeg-transient-task-sections
                (ffmpeg-transient-session-task (ffmpeg-transient--scope)))))
    (sort (copy-sequence children)
          (lambda (a b)
            (< (or (cl-position (ffmpeg-transient--spec-section a) order)
                   (length order))
               (or (cl-position (ffmpeg-transient--spec-section b) order)
                   (length order)))))))

(transient-define-suffix ffmpeg-transient--do-toggle-sections ()
  "Show all sections of the menu, or show only the section of the task."
  :description (lambda ()
                 (if (ffmpeg-transient-session-show-all (ffmpeg-transient--scope))
                     "Show fewer sections"
                   "Show all sections"))
  :transient t
  (interactive)
  (let ((s (ffmpeg-transient--scope)))
    (setf (ffmpeg-transient-session-show-all s)
          (not (ffmpeg-transient-session-show-all s)))))

;;;; Scale fields

(defun ffmpeg-transient--scale-arg (session key)
  "Return the value of KEY in the scale filter of SESSION, or nil."
  (cdr (assoc key (cdr (assoc "scale" (ffmpeg-transient-output-vfilters
                                       (ffmpeg-transient--output session)))))))

(defun ffmpeg-transient--set-scale-arg (session key value)
  "Set KEY of the scale filter of SESSION to VALUE.
KEY is \"w\" or \"h\".  If both values become nil, remove the filter."
  (let ((w (if (equal key "w") value (ffmpeg-transient--scale-arg session "w")))
        (h (if (equal key "h") value (ffmpeg-transient--scale-arg session "h"))))
    (ffmpeg-transient-set-scale (ffmpeg-transient-session-cmd session) w h)))

(defun ffmpeg-transient--read-size (prompt)
  "Read a size with PROMPT and return it as a string, or nil if empty.
A size is a whole number.  The value -2 keeps the aspect ratio."
  (let ((value (ffmpeg-transient--blank-nil (read-string prompt))))
    (when (and value (not (string-match-p "\\`-?[0-9]+\\'" value)))
      (user-error "The size %s is not valid.  Use a whole number, or -2" value))
    value))

(ffmpeg-transient--define-field ffmpeg-transient--f-width "Width"
  :getter (lambda (s) (ffmpeg-transient--scale-arg s "w"))
  :setter (lambda (s v) (ffmpeg-transient--set-scale-arg s "w" v))
  :read-fn (lambda (_s) (ffmpeg-transient--read-size
                         "Width in pixels (-2 keeps the aspect ratio): ")))

(ffmpeg-transient--define-field ffmpeg-transient--f-height "Height"
  :getter (lambda (s) (ffmpeg-transient--scale-arg s "h"))
  :setter (lambda (s v) (ffmpeg-transient--set-scale-arg s "h" v))
  :read-fn (lambda (_s) (ffmpeg-transient--read-size
                         "Height in pixels (-2 keeps the aspect ratio): ")))

(defun ffmpeg-transient--quick-scale (height)
  "Set the scale of the active menu to HEIGHT with the aspect ratio kept.
If HEIGHT is nil, remove the scale filter."
  (condition-case err
      (ffmpeg-transient-set-scale
       (ffmpeg-transient-session-cmd (ffmpeg-transient--scope))
       (and height "-2") height)
    (user-error (message "%s" (error-message-string err)))))

(transient-define-suffix ffmpeg-transient--do-scale-1080 ()
  "Scale the video to a height of 1080 pixels."
  :description "1080p" :transient t
  (interactive) (ffmpeg-transient--quick-scale "1080"))

(transient-define-suffix ffmpeg-transient--do-scale-720 ()
  "Scale the video to a height of 720 pixels."
  :description "720p" :transient t
  (interactive) (ffmpeg-transient--quick-scale "720"))

(transient-define-suffix ffmpeg-transient--do-scale-480 ()
  "Scale the video to a height of 480 pixels."
  :description "480p" :transient t
  (interactive) (ffmpeg-transient--quick-scale "480"))

(transient-define-suffix ffmpeg-transient--do-scale-2160 ()
  "Scale the video to a height of 2160 pixels."
  :description "2160p" :transient t
  (interactive) (ffmpeg-transient--quick-scale "2160"))

(transient-define-suffix ffmpeg-transient--do-scale-clear ()
  "Remove the scale filter."
  :description "No scale" :transient t
  (interactive) (ffmpeg-transient--quick-scale nil))

;;;; Trim fields

(defun ffmpeg-transient--trim-state (session)
  "Return the trim state of SESSION as a list (START END MODE)."
  (let ((opts (ffmpeg-transient-input-opts (ffmpeg-transient--input session))))
    (list (ffmpeg-transient-opt-get opts "ss")
          (ffmpeg-transient-opt-get opts "to")
          (if (equal (ffmpeg-transient--output-opt session "c") "copy") 'fast 'accurate))))

(defun ffmpeg-transient--set-trim-part (session part value)
  "Set PART of the trim state of SESSION to VALUE.
PART is 0 for the start, 1 for the end, or 2 for the mode."
  (let ((state (ffmpeg-transient--trim-state session)))
    (setf (nth part state) value)
    (apply #'ffmpeg-transient-set-trim (ffmpeg-transient-session-cmd session) state)))

(ffmpeg-transient--define-field ffmpeg-transient--f-trim-start "Start time"
  :getter (lambda (s) (nth 0 (ffmpeg-transient--trim-state s)))
  :setter (lambda (s v) (ffmpeg-transient--set-trim-part s 0 v))
  :read-fn (lambda (_s) (ffmpeg-transient--blank-nil
                         (read-string "Start time (90 or 1:30, empty to remove): "))))

(ffmpeg-transient--define-field ffmpeg-transient--f-trim-end "End time"
  :getter (lambda (s) (nth 1 (ffmpeg-transient--trim-state s)))
  :setter (lambda (s v) (ffmpeg-transient--set-trim-part s 1 v))
  :read-fn (lambda (_s) (ffmpeg-transient--blank-nil
                         (read-string "End time (90 or 1:30, empty to remove): "))))

(ffmpeg-transient--define-field ffmpeg-transient--f-trim-fast "Fast mode"
  :getter (lambda (s) (when (eq (nth 2 (ffmpeg-transient--trim-state s)) 'fast) "yes"))
  :setter (lambda (s v) (ffmpeg-transient--set-trim-part s 2 v))
  :read-fn (lambda (s) (if (eq (nth 2 (ffmpeg-transient--trim-state s)) 'fast)
                           'accurate
                         'fast)))

;;;; Stream fields

(defconst ffmpeg-transient--type-letters
  '((video . "v") (audio . "a") (subtitle . "s"))
  "The stream specifier letter for each stream type.")

(defun ffmpeg-transient--set-type-streams (session type specs)
  "Set the streams of TYPE in SESSION to the specifiers SPECS.
Keep the streams of other types.  If the command has no streams, keep
all video streams of the input, if it has video."
  (let* ((prefix (format "0:%s" (alist-get type ffmpeg-transient--type-letters)))
         (maps (or (ffmpeg-transient-output-maps (ffmpeg-transient--output session))
                   (list "0:v?")))
         (kept (cl-remove-if (lambda (m) (string-prefix-p prefix m)) maps)))
    (ffmpeg-transient-set-streams (ffmpeg-transient-session-cmd session)
                                  (append kept specs))))

(defun ffmpeg-transient--type-streams (session type)
  "Return the stream specifiers of TYPE in SESSION as one string."
  (let ((prefix (format "0:%s" (alist-get type ffmpeg-transient--type-letters))))
    (string-join (cl-remove-if-not (lambda (m) (string-prefix-p prefix m))
                                   (ffmpeg-transient-output-maps
                                    (ffmpeg-transient--output session)))
                 " ")))

(ffmpeg-transient--define-field ffmpeg-transient--f-audio-streams "Audio streams"
  :getter (lambda (s) (ffmpeg-transient--type-streams s 'audio))
  :setter (lambda (s v) (ffmpeg-transient--set-type-streams s 'audio v))
  :read-fn (lambda (s) (delq nil (mapcar #'ffmpeg-transient--blank-nil
                                         (ffmpeg-transient-read-streams
                                          (ffmpeg-transient-session-media s) '(audio) t)))))

(transient-define-infix ffmpeg-transient--f-audio-section-codec ()
  "Set the audio encoder of the command."
  :class 'ffmpeg-transient-field
  :description "Audio codec"
  :getter (plist-get (ffmpeg-transient--codec-field 'audio) :getter)
  :setter (plist-get (ffmpeg-transient--codec-field 'audio) :setter)
  :read-fn (plist-get (ffmpeg-transient--codec-field 'audio) :read-fn))

(ffmpeg-transient--define-field ffmpeg-transient--f-subtitle-streams "Subtitle streams"
  :getter (lambda (s) (ffmpeg-transient--type-streams s 'subtitle))
  :setter (lambda (s v) (ffmpeg-transient--set-type-streams s 'subtitle v))
  :read-fn (lambda (s) (delq nil (mapcar #'ffmpeg-transient--blank-nil
                                         (ffmpeg-transient-read-streams
                                          (ffmpeg-transient-session-media s) '(subtitle) t)))))

(defconst ffmpeg-transient--subtitle-extensions
  '(("srt" . "srt") ("subrip" . "srt") ("ass" . "ass") ("ssa" . "ass")
    ("webvtt" . "vtt"))
  "The output extension for each subtitle encoder.")

(defun ffmpeg-transient--set-subtitle-format (session encoder)
  "Set the subtitle encoder of SESSION to ENCODER.
For the subtitles task, also set the output extension for ENCODER."
  (let ((cmd (ffmpeg-transient-session-cmd session))
        (ext (cdr (assoc encoder ffmpeg-transient--subtitle-extensions))))
    (ffmpeg-transient-set-codec cmd 'subtitle encoder)
    (when (and ext (eq (ffmpeg-transient-session-task session) 'subtitles))
      (ffmpeg-transient-set-container cmd ext))))

(defun ffmpeg-transient--bitmap-subtitle-p (session)
  "Return non-nil if the selected subtitle stream of SESSION is an image.
If the command selects no subtitle stream, use the first subtitle
stream of the input."
  (let* ((media (ffmpeg-transient-session-media session))
         (spec (car (split-string (ffmpeg-transient--type-streams session 'subtitle))))
         (stream (cl-find-if
                  (lambda (st)
                    (and (eq (ffmpeg-transient-stream-type st) 'subtitle)
                         (or (null spec)
                             (equal (ffmpeg-transient-stream-spec st) spec))))
                  (ffmpeg-transient-media-streams media))))
    (and stream (ffmpeg-transient-stream-bitmap-p stream))))

(ffmpeg-transient--define-field ffmpeg-transient--f-subtitle-format "Format"
  :getter (lambda (s) (ffmpeg-transient--output-opt s "c:s"))
  :setter #'ffmpeg-transient--set-subtitle-format
  :read-fn (lambda (s) (ffmpeg-transient-read-encoder
                        'subtitle (ffmpeg-transient--encoder-muxer s))))

;;;; Menu

(transient-define-prefix ffmpeg-transient-menu ()
  "Build and run one ffmpeg command.
Open this menu with `ffmpeg-transient-convert' and the other task
commands."
  :refresh-suffixes t
  [:description ffmpeg-transient--header-info ""]
  [:setup-children ffmpeg-transient--order-sections
   ["Convert"
    :if (lambda () (ffmpeg-transient--section-visible-p 'convert))
    ("-f" ffmpeg-transient--f-container)
    ("-v" ffmpeg-transient--f-video-codec)
    ("-a" ffmpeg-transient--f-audio-codec)
    ("-s" ffmpeg-transient--f-subtitle-codec)
    ("-q" ffmpeg-transient--f-crf)
    ("-b" ffmpeg-transient--f-bitrate)
    ("-p" ffmpeg-transient--f-preset)
    ("-t" ffmpeg-transient--f-tune)
    ("-X" ffmpeg-transient--f-encoder-option)
    ("-m" ffmpeg-transient--f-streams)]
   ["Scale"
    :if (lambda () (ffmpeg-transient--section-visible-p 'scale))
    ("-w" ffmpeg-transient--f-width)
    ("-h" ffmpeg-transient--f-height)
    ("1" ffmpeg-transient--do-scale-1080)
    ("7" ffmpeg-transient--do-scale-720)
    ("4" ffmpeg-transient--do-scale-480)
    ("2" ffmpeg-transient--do-scale-2160)
    ("x" ffmpeg-transient--do-scale-clear)]
   ["Trim"
    :if (lambda () (ffmpeg-transient--section-visible-p 'trim))
    ("-S" ffmpeg-transient--f-trim-start)
    ("-E" ffmpeg-transient--f-trim-end)
    ("-F" ffmpeg-transient--f-trim-fast)
    (:info "Fast trim cuts at keyframes.")]
   ["Audio"
    :if (lambda () (ffmpeg-transient--section-visible-p 'audio))
    ("-A" ffmpeg-transient--f-audio-streams)
    ("-c" ffmpeg-transient--f-audio-section-codec)]
   ["Subtitles"
    :if (lambda () (ffmpeg-transient--section-visible-p 'subtitles))
    ("-T" ffmpeg-transient--f-subtitle-streams)
    ("-x" ffmpeg-transient--f-subtitle-format
     :if-not (lambda () (ffmpeg-transient--bitmap-subtitle-p (ffmpeg-transient--scope))))
    (:info "This subtitle is an image.  It can only be copied."
           :if (lambda () (ffmpeg-transient--bitmap-subtitle-p (ffmpeg-transient--scope))))]]
  [["Output"
    ("-o" ffmpeg-transient--f-output-pattern)
    ("-y" ffmpeg-transient--f-overwrite)
    ("-I" ffmpeg-transient--f-input-extra)
    ("-O" ffmpeg-transient--f-output-extra)]
   ["Actions"
    ("RET" ffmpeg-transient--do-run)
    ("w" ffmpeg-transient--do-copy)
    ("e" ffmpeg-transient--do-edit)
    ("S" ffmpeg-transient--do-save)
    ("P" ffmpeg-transient--do-preview)
    ("b" "Other task" ffmpeg-transient :transient transient--do-recurse)
    ("+" ffmpeg-transient--do-toggle-sections)]]
  (interactive)
  (ffmpeg-transient--open-task 'convert))

(defun ffmpeg-transient-menu-open (task files &optional cmd)
  "Open the menu for TASK on the list FILES.
If CMD is non-nil, use it as the command template."
  (transient-setup 'ffmpeg-transient-menu nil nil
                   :scope (ffmpeg-transient-session-new task files cmd)))

;;;; Task switch

(defun ffmpeg-transient-session-switch (session task)
  "Return a new session for TASK with the command of SESSION.
See `ffmpeg-transient-task-switch' for the values that the new
command keeps.  SESSION does not change."
  (make-ffmpeg-transient-session
   :cmd (ffmpeg-transient-task-switch (ffmpeg-transient-session-cmd session)
                                      (ffmpeg-transient-session-media session)
                                      task)
   :files (ffmpeg-transient-session-files session)
   :media (ffmpeg-transient-session-media session)
   :task task
   :show-all (ffmpeg-transient-session-show-all session)))

(defun ffmpeg-transient--open-task (task)
  "Open the menu for TASK.
If the main menu holds a session, open the menu with the command of
that session.  If the switch fails, show the error and open the old
menu again.  If the main menu holds no session, use the files of the
current buffer."
  (let ((session (transient-scope 'ffmpeg-transient)))
    (if (ffmpeg-transient-session-p session)
        (transient-setup
         'ffmpeg-transient-menu nil nil
         :scope (condition-case err
                    (ffmpeg-transient-session-switch session task)
                  (user-error
                   (message "%s" (error-message-string err))
                   session)))
      (ffmpeg-transient-menu-open task (ffmpeg-transient--context-files)))))

;;;; Preview

(defun ffmpeg-transient--seconds-text (time)
  "Return the time value TIME as a number of seconds in a string."
  (let ((seconds (ffmpeg-transient-timestamp-seconds time)))
    (if (= seconds (ffloor seconds))
        (format "%d" seconds)
      (number-to-string seconds))))

(defun ffmpeg-transient--preview-args (session program)
  "Return the argument list to play the first file of SESSION.
PROGRAM is the absolute path of the player.  If PROGRAM is mpv, the
arguments include the trim times of SESSION."
  (let ((file (car (ffmpeg-transient-session-files session))))
    (if (equal (file-name-base program) "mpv")
        (pcase-let ((`(,start ,end ,_) (ffmpeg-transient--trim-state session)))
          (append (list program)
                  (and start (list (concat "--start=" (ffmpeg-transient--seconds-text start))))
                  (and end (list (concat "--end=" (ffmpeg-transient--seconds-text end))))
                  (list "--" file)))
      (list program file))))

(defun ffmpeg-transient-preview (session)
  "Play the first file of SESSION with `ffmpeg-transient-preview-program'.
The player runs as a separate process.  Return the process."
  (let ((program (ffmpeg-transient--program 'ffmpeg-transient-preview-program)))
    (make-process :name "ffmpeg-transient-preview"
                  :command (ffmpeg-transient--preview-args session program)
                  :noquery t)))

(transient-define-suffix ffmpeg-transient--do-preview ()
  "Play the input file.  The menu stays open."
  :description "Preview input" :transient t
  (interactive)
  (condition-case err
      (ffmpeg-transient-preview (ffmpeg-transient--scope))
    (user-error (message "%s" (error-message-string err)))))

;;;; Entry points

(declare-function dired-get-marked-files "dired")

(defun ffmpeg-transient--context-files ()
  "Return the input files for a new menu.
In Dired, return the marked files, or the file at point.  In other
buffers, read one file name."
  (if (derived-mode-p 'dired-mode)
      (or (dired-get-marked-files)
          (user-error "Dired has no file at point"))
    (list (expand-file-name (read-file-name "Input file: " nil nil t)))))

;;;###autoload
(defun ffmpeg-transient-convert ()
  "Open the menu to convert files to a different format."
  (interactive)
  (ffmpeg-transient--open-task 'convert))

;;;###autoload
(defun ffmpeg-transient-scale ()
  "Open the menu to change the size of a video."
  (interactive)
  (ffmpeg-transient--open-task 'scale))

;;;###autoload
(defun ffmpeg-transient-trim ()
  "Open the menu to cut a part from a file."
  (interactive)
  (ffmpeg-transient--open-task 'trim))

;;;###autoload
(defun ffmpeg-transient-extract-audio ()
  "Open the menu to write the audio of a file to a new file."
  (interactive)
  (ffmpeg-transient--open-task 'audio))

;;;###autoload
(defun ffmpeg-transient-extract-subtitles ()
  "Open the menu to write the subtitles of a file to a new file."
  (interactive)
  (ffmpeg-transient--open-task 'subtitles))

;;;; Presets and history

(defun ffmpeg-transient--preset-task (preset)
  "Return the task of PRESET, or `convert' if the task is not known."
  (let ((task (plist-get (cdr preset) :task)))
    (if (memq task ffmpeg-transient-tasks) task 'convert)))

(defun ffmpeg-transient-apply-preset ()
  "Open the menu with a preset for the current files."
  (interactive)
  (let ((preset (ffmpeg-transient-read-preset)))
    (ffmpeg-transient-menu-open (ffmpeg-transient--preset-task preset)
                                (ffmpeg-transient--context-files)
                                (ffmpeg-transient-preset-to-cmd preset))))

(defun ffmpeg-transient--open-history-entry (entry)
  "Open the history ENTRY.
For a command from the menu, open the menu on its input file.  For a
command that the user edited, ask, and then run it again."
  (if-let* ((text (plist-get entry :shell)))
      (when (y-or-n-p (format "%s\nRun this command again? " text))
        (ffmpeg-transient-run-shell text :label "edited command"))
    (let* ((cmd (ffmpeg-transient-cmd-from-plist (plist-get entry :cmd)))
           (file (ffmpeg-transient-input-file (car (ffmpeg-transient-cmd-inputs cmd)))))
      (ffmpeg-transient-menu-open (or (ffmpeg-transient-cmd-task cmd) 'convert)
                                  (list file) cmd))))

(defun ffmpeg-transient-open-history ()
  "Select a command from the history and open it."
  (interactive)
  (ffmpeg-transient--open-history-entry (ffmpeg-transient-read-history)))

(provide 'ffmpeg-transient-menu)
;;; ffmpeg-transient-menu.el ends here
