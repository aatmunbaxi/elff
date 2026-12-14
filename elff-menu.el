;;; elff-menu.el --- Transient menus for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives the main menu, the prefix `elff'.  The menu holds a
;; session in the scope of the prefix.  The session has the command
;; template, the input files, and the media list of the first file.
;;
;; Each field of the menu is an infix of the class
;; `elff-field'.  A field reads a value, gives the value to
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
(require 'elff-custom)
(require 'elff-model)
(require 'elff-render)
(require 'elff-caps)
(require 'elff-probe)
(require 'elff-data)
(require 'elff-tasks)
(require 'elff-apply)
(require 'elff-graph)
(require 'elff-run)
(require 'elff-store)
(require 'elff-complete)

(defface elff-command
  '((t :inherit font-lock-string-face))
  "The face for the command in the menu header."
  :group 'elff)

;;;; Session

(cl-defstruct (elff-session (:copier nil))
  "The state of one menu.
CMD is the command template.  FILES is the list of absolute input
paths.  MEDIA is the media list of the first file: one media structure
for each input, in input order.  REPORT caches the batch report.  See
`elff-batch-report'.  PROBES is a hash table that caches the media of the
files.  See `elff-batch--probe'."
  cmd files media report probes)

(defun elff-session-new (files &optional cmd)
  "Return a new session for the list FILES.
If CMD is non-nil, use it as the command template.  If not, make a new
command for the media of the first file."
  (let* ((files (mapcar #'expand-file-name files))
         (media (if cmd
                    (elff-probe-inputs cmd (car files))
                  (list (elff-probe (car files))))))
    (make-elff-session
     :cmd (or cmd (elff-cmd-new (car media)))
     :files files
     :media media)))

(defun elff-session-preview (session)
  "Return the command of SESSION for its first file.
The command has the stream entries for the media list of SESSION."
  (elff-apply (elff-session-cmd session)
              (car (elff-session-files session))
              1 (elff-session-media session)))

(defun elff--scope ()
  "Return the session of the active menu."
  (transient-scope 'elff))

(defun elff--output (session)
  "Return the first output of the command template of SESSION."
  (car (elff-cmd-outputs (elff-session-cmd session))))

(defun elff--input (session)
  "Return the first input of the command template of SESSION."
  (car (elff-cmd-inputs (elff-session-cmd session))))

(defun elff--output-opt (session name)
  "Return the value of the output option NAME in SESSION."
  (elff-opt-get
   (elff-output-opts (elff--output session)) name))

(defun elff--session-muxer (session)
  "Return the muxer for the output extension of SESSION, or nil."
  (cdr (assoc (file-name-extension
               (elff-expand-name
                (elff-output-file (elff--output session))
                (car (elff-session-files session))))
              elff-data-extension-muxers)))

;;;; Targets

(defun elff--target-type (session target)
  "Return the stream type of TARGET in SESSION.
TARGET is a type symbol or the index of an entry, from 0."
  (if (symbolp target)
      target
    (elff-entry-type
     (elff--target-entry (elff--output session) target))))

(defun elff--entry-tag (session entry key)
  "Return the tag KEY of ENTRY in SESSION, or nil.
This is the tag of the entry.  If the entry has none, it is the tag of
its input stream in the media list of SESSION."
  (or (cdr (assoc key (plist-get entry :tags)))
      (let ((stream (elff--entry-stream entry (elff-session-media session))))
        (and stream
             (pcase key
               ("language" (elff-stream-language stream))
               ("title" (elff-stream-title stream)))))))

(defun elff--entry-language (session entry)
  "Return the language of ENTRY in SESSION, or \"und\" if it has none."
  (or (elff--entry-tag session entry "language") "und"))

;;;; Header

(declare-function elff-check "elff-check" (cmd))
(declare-function elff--stream-table-children "elff-stream-menu" (children))
(declare-function elff-check-line "elff-check" (result))
(declare-function elff-batch-line "elff-batch" (session))

(defun elff--has-filters-p (cmd)
  "Return non-nil if the command CMD has filters or a filter graph.
The filters of one stream count too."
  (let ((out (car (elff-cmd-outputs cmd))))
    (or (elff-cmd-graph cmd)
        (elff-output-vfilters out)
        (elff-output-afilters out)
        (cl-some (lambda (e) (plist-get e :filters))
                 (elff-output-streams out)))))

(defun elff--header-check (session)
  "Return the list of the check line of SESSION, or nil.
Return nil if the check is off or the command has no filters."
  (when (and elff-filter-check
             (elff--has-filters-p (elff-session-cmd session)))
    (condition-case nil
        (list (elff-check-line
               (elff-check (elff-session-preview session))))
      (error nil))))

(defun elff--display-command (argv)
  "Return ARGV as text for the menu header.
If `elff-wrap-command' is non-nil, the lines fit the width of the
selected frame.  The menu window has the width of the frame."
  (if elff-wrap-command
      (elff-render-wrap argv (1- (frame-width)))
    (elff-render-display argv)))

(defun elff--header (session)
  "Return the header text of the menu for SESSION.
The first line names the input files.  For a batch, it is the batch
line, and the second line names the first file.  Then come the warnings
and the check line.  The last line is the command for the first file."
  (let* ((files (elff-session-files session))
         (summary (elff-media-summary
                   (car (elff-session-media session))))
         (name (file-name-nondirectory (car files)))
         (first-lines (if (cdr files)
                          (list (elff-batch-line session)
                                (format "%s: %s" name summary))
                        (list (format "%s: %s" name summary))))
         (warnings (mapcar (lambda (w) (concat "Warning: " w))
                           (append
                            (ignore-errors
                              (elff-cmd-warnings
                               (elff-session-cmd session)
                               (elff-session-media session)))
                            (and (elff-cmd-graph
                                  (elff-session-cmd session))
                                 (ignore-errors
                                   (elff-graph-warnings
                                    (elff-session-cmd session)
                                    (elff-session-media session)))))))
         (command (condition-case err
                      (elff--display-command
                       (elff-render
                        (elff-session-preview session)))
                    (error (format "Error: %s" (error-message-string err))))))
    (string-join (append first-lines
                         warnings
                         (elff--header-check session)
                         (list (propertize command 'face 'elff-command)))
                 "\n")))

(defun elff--batch-p ()
  "Return non-nil if the active menu works on more than one file."
  (cdr (elff-session-files (elff--scope))))

(defun elff--header-info ()
  "Return the header text for the active menu."
  (elff--header (elff--scope)))

;;;; Field class

(defclass elff-field (transient-variable)
  ((getter :initarg :getter
           :documentation "A function that takes the session and returns the value text or nil.")
   (setter :initarg :setter
           :documentation "A function that takes the session and the new value.")
   (read-fn :initarg :read-fn
            :documentation "A function that takes the session and reads a new value.")
   (format :initform " %k %d %v"))
  "An infix that shows and changes one part of the session command.")

(cl-defmethod transient-init-value ((_obj elff-field))
  "Do nothing.  The getter gives the value."
  nil)

(cl-defgeneric elff--field-scope (obj)
  "Return the value that the functions of the field OBJ take.")

(cl-defmethod elff--field-scope ((_obj elff-field))
  "Return the session of the active menu."
  (elff--scope))

;; A `user-error' in a field must not close the menu.  Thus the field
;; shows the error as a message and keeps the old value.

(defun elff--field-read (obj)
  "Read a new value for OBJ.
If the reader signals a `user-error', show the error and return the
symbol `elff--unchanged'."
  (condition-case err
      (funcall (oref obj read-fn) (elff--field-scope obj))
    (user-error
     (message "%s" (error-message-string err))
     'elff--unchanged)))

(cl-defmethod transient-infix-read ((obj elff-field))
  "Read a new value for OBJ."
  (elff--field-read obj))

(cl-defmethod transient-infix-set ((obj elff-field) value)
  "Give VALUE to the setter of OBJ.
If VALUE is `elff--unchanged', do nothing.  If the setter
signals a `user-error', show the error and keep the old value."
  (unless (eq value 'elff--unchanged)
    (condition-case err
        (funcall (oref obj setter) (elff--field-scope obj) value)
      (user-error (message "%s" (error-message-string err))))))

(cl-defmethod transient-infix-value ((_obj elff-field))
  "Return nil.  The value of a field is not a command line argument."
  nil)

(cl-defmethod transient-format-value ((obj elff-field))
  "Return the current value text of OBJ."
  (let ((value (funcall (oref obj getter) (elff--field-scope obj))))
    (if (and value (not (string-empty-p value)))
        (propertize value 'face 'transient-value)
      "")))

;;;; Readers and helpers for fields

(defun elff--blank-nil (string)
  "Return nil if STRING is empty or only spaces.  If not, return STRING."
  (and string (not (string-blank-p string)) (string-trim string)))

(defun elff--read-number (prompt)
  "Read a number with PROMPT and return it as a string, or nil if empty."
  (let ((value (elff--blank-nil (read-string prompt))))
    (when (and value (not (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" value)))
      (user-error "The value %s is not a number" value))
    value))

(defun elff--set-container (session muxer)
  "Set the output container of SESSION to MUXER."
  (let* ((cmd (elff-session-cmd session))
         (ext (car (plist-get (elff-caps-muxer muxer) :extensions))))
    (elff-set-container cmd (or ext muxer) (elff-session-media session))
    ;; A muxer with no extension needs the -f option.
    (elff-set-option cmd "f" (unless ext muxer))))

(defun elff--extra-field (place)
  "Return the getter, setter, and reader for the extra arguments of PLACE.
PLACE is `input' or `output'."
  (let ((get (lambda (s)
               (if (eq place 'input)
                   (elff-input-extra (elff--input s))
                 (elff-output-extra (elff--output s))))))
    (list :getter (lambda (s) (combine-and-quote-strings (funcall get s)))
          :setter (lambda (s v)
                    (if (eq place 'input)
                        (setf (elff-input-extra (elff--input s)) v)
                      (setf (elff-output-extra (elff--output s)) v)))
          :read-fn (lambda (s)
                     (split-string-shell-command
                      (read-string (format "Extra %s arguments: " place)
                                   (combine-and-quote-strings (funcall get s))))))))

;;;; Fields

(defmacro elff--define-field (name description &rest slots)
  "Define the field NAME with DESCRIPTION and the slot values SLOTS."
  (declare (indent 2))
  `(transient-define-infix ,name ()
     ,(format "Set the %s of the command." (downcase description))
     :class 'elff-field
     :description ,description
     ,@slots))

(elff--define-field elff--f-container "Container"
  :getter (lambda (s) (file-name-extension
                       (elff-output-file (elff--output s))))
  :setter #'elff--set-container
  :read-fn (lambda (_s) (elff-read-container)))

(elff--define-field elff--f-output-pattern "Output name"
  :getter (lambda (s) (elff-output-file (elff--output s)))
  :setter (lambda (s v)
             (elff-set-output-pattern (elff-session-cmd s) v)
             (elff-fit-entries (elff-session-cmd s) (elff-session-media s)))
  :read-fn (lambda (s)
             (or (elff--blank-nil
                  (read-string "Output name ({base} {ext} {dir} {n}): "
                               (elff-output-file (elff--output s))))
                 (user-error "The output name must not be empty"))))

(elff--define-field elff--f-overwrite "Overwrite files"
  :getter (lambda (s) (when (elff-opt-has-p
                             (elff-cmd-global (elff-session-cmd s)) "y")
                        "yes"))
  :setter (lambda (s v) (elff-set-overwrite (elff-session-cmd s) v))
  :read-fn (lambda (s) (not (elff-opt-has-p
                             (elff-cmd-global (elff-session-cmd s)) "y"))))

(transient-define-infix elff--f-input-extra ()
  "Set the extra input arguments of the command."
  :class 'elff-field
  :description "Input arguments"
  :getter (plist-get (elff--extra-field 'input) :getter)
  :setter (plist-get (elff--extra-field 'input) :setter)
  :read-fn (plist-get (elff--extra-field 'input) :read-fn))

(transient-define-infix elff--f-output-extra ()
  "Set the extra output arguments of the command."
  :class 'elff-field
  :description "Output arguments"
  :getter (plist-get (elff--extra-field 'output) :getter)
  :setter (plist-get (elff--extra-field 'output) :setter)
  :read-fn (plist-get (elff--extra-field 'output) :read-fn))

;;;; Actions

(defun elff--existing-outputs (cmd)
  "Return the output files of CMD that exist."
  (cl-remove-if-not #'file-exists-p
                    (mapcar #'elff-output-file
                            (elff-cmd-outputs cmd))))

(defun elff--no-overwrite-p (cmd)
  "Return non-nil if CMD does not write over files that exist."
  (elff-opt-has-p (elff-cmd-global cmd) "n"))

(defun elff--history-add-cmd (cmd)
  "Add CMD to the history."
  (elff-history-add
   (list :time (float-time) :cmd (elff-cmd-to-plist cmd))))

(defun elff--apply-file (session file n media-list)
  "Return the command of SESSION for FILE and MEDIA-LIST.
N is the position of FILE in the batch.  Signal a `user-error' if the
command keeps streams but none of them is in FILE.  Then ffmpeg does
not select streams by its own rules."
  (let* ((template (elff-session-cmd session))
         (cmd (elff-apply template file n media-list)))
    (when (and (elff--kept-entries (car (elff-cmd-outputs template)))
               (null (elff--kept-entries (car (elff-cmd-outputs cmd)))))
      (user-error "The file %s has no stream for the output"
                  (file-name-nondirectory file)))
    cmd))

(defun elff--run-duration (cmd duration)
  "Return the length in seconds of the output of CMD, or nil if unknown.
DURATION is the length of the input.  The trim times of the first
input of CMD shorten the output."
  (let* ((opts (elff-input-opts (car (elff-cmd-inputs cmd))))
         (start (elff-opt-get opts "ss"))
         (end (elff-opt-get opts "to"))
         (from (if start (elff-timestamp-seconds start) 0.0))
         (to (if end
                 (let ((seconds (elff-timestamp-seconds end)))
                   (if duration (min seconds duration) seconds))
               duration)))
    (and to (max 0.0 (- to from)))))

(defun elff--run-single (session)
  "Run the command of SESSION on its one file."
  (let* ((file (car (elff-session-files session)))
         (media-list (elff-session-media session))
         (media (car media-list))
         (cmd (elff--apply-file session file 1 media-list)))
    (elff-check-outputs (list cmd))
    (let ((existing (elff--existing-outputs cmd)))
      (when (and existing (elff--no-overwrite-p cmd))
        (if (y-or-n-p (format "The file %s exists.  Overwrite it? " (car existing)))
            (elff-set-overwrite cmd t)
          (user-error "The command did not run"))))
    (elff-run (elff-render cmd)
                          :label (file-name-nondirectory file)
                          :duration (elff--run-duration
                                     cmd (elff-media-duration media)))
    (elff--history-add-cmd cmd)))

(defun elff--run-batch (session)
  "Run the command of SESSION on each of its files, one at a time."
  (let* ((n 0)
         (items
          (mapcar
           (lambda (file)
             (cl-incf n)
             (let ((label (file-name-nondirectory file)))
               (condition-case err
                   (let* ((media-list (elff-probe-inputs (elff-session-cmd session) file))
                          (media (car media-list))
                          (cmd (elff--apply-file session file n media-list)))
                     (list :label label :cmd cmd
                           :duration (elff--run-duration
                                      cmd (elff-media-duration media))))
                 (user-error
                  (list :label label :skip (error-message-string err))))))
           (elff-session-files session)))
         (runnable (cl-remove-if (lambda (i) (plist-get i :skip)) items)))
    (elff-check-outputs
     (mapcar (lambda (i) (plist-get i :cmd)) runnable))
    (let ((existing (cl-remove-if-not
                     (lambda (i)
                       (let ((cmd (plist-get i :cmd)))
                         (and (elff--existing-outputs cmd)
                              (elff--no-overwrite-p cmd))))
                     runnable)))
      (when existing
        (let ((overwrite (y-or-n-p (format "%d output files exist.  Overwrite them? "
                                           (length existing)))))
          (dolist (i existing)
            (if overwrite
                (elff-set-overwrite (plist-get i :cmd) t)
              (plist-put i :skip "The output file exists."))))))
    (elff-run-queue
     (mapcar (lambda (i)
               (if (plist-get i :skip)
                   (list :label (plist-get i :label) :skip (plist-get i :skip))
                 (elff--history-add-cmd (plist-get i :cmd))
                 (list :label (plist-get i :label)
                       :argv (elff-render (plist-get i :cmd))
                       :duration (plist-get i :duration))))
             items))))

(defun elff--run-session (session)
  "Run the command of SESSION on all of its files.
Signal a `user-error' if Emacs cannot find the ffmpeg program."
  (elff--program 'elff-ffmpeg-program)
  (if (cdr (elff-session-files session))
      (elff--run-batch session)
    (elff--run-single session)))

(defun elff--copy-session (session)
  "Copy the command of SESSION for its first file to the kill ring."
  (kill-new (elff-render-display
             (elff-render (elff-session-preview session))))
  (message "The command is in the kill ring"))

(defvar-keymap elff-edit-mode-map
  :doc "The keymap for `elff-edit-mode'."
  "C-c C-c" #'elff-edit-run
  "C-c C-k" #'elff-edit-cancel)

(define-derived-mode elff-edit-mode sh-mode "ffmpeg-edit"
  "The major mode to edit one ffmpeg command before it runs.
\\<elff-edit-mode-map>Type \\[elff-edit-run] to \
run the command exactly as written.  Type \\[elff-edit-cancel] \
to cancel.")

(defun elff--edit-session (session)
  "Open a buffer to edit the command of SESSION before it runs.
Signal a `user-error' if SESSION has more than one file."
  (let ((files (elff-session-files session)))
    (when (cdr files)
      (user-error "Edit works on one file.  This batch has %d files" (length files))))
  (let ((buffer (get-buffer-create "*elff edit*")))
    (with-current-buffer buffer
      (elff-edit-mode)
      (erase-buffer)
      (insert (elff-render-display
               (elff-render (elff-session-preview session))))
      (setq header-line-format
            (substitute-command-keys
             "\\<elff-edit-mode-map>\\[elff-edit-run]: run as written.  \\[elff-edit-cancel]: cancel.")))
    (pop-to-buffer buffer)))

(defun elff-edit-run ()
  "Run the command in this buffer through the shell exactly as written."
  (interactive)
  (let ((text (string-trim (buffer-string))))
    (when (string-empty-p text)
      (user-error "The buffer has no command"))
    (elff-run-shell text :label "edited command")
    (elff-history-add (list :time (float-time) :shell text))
    (quit-window t)))

(defun elff-edit-cancel ()
  "Close this buffer and do not run the command."
  (interactive)
  (quit-window t))

(defun elff--save-session-preset (session name description)
  "Save the command template of SESSION as a preset with NAME and DESCRIPTION."
  (elff-presets-save
   (elff-preset-from-cmd name description
                         (elff-session-cmd session))))

(defun elff--call-or-reopen (function)
  "Call FUNCTION with the session of the active menu.
The menu closes before this call.  If FUNCTION signals a `user-error',
show the error and open the menu again with the same session."
  (let ((session (elff--scope)))
    (condition-case err
        (funcall function session)
      (user-error
       (message "%s" (error-message-string err))
       (transient-setup 'elff nil nil :scope session)))))

(transient-define-suffix elff--do-run ()
  "Run the command."
  :description "Run"
  (interactive)
  (elff--call-or-reopen #'elff--run-session))

(transient-define-suffix elff--do-copy ()
  "Copy the command to the kill ring."
  :description "Copy command"
  (interactive)
  (elff--copy-session (elff--scope)))

(transient-define-suffix elff--do-edit ()
  "Edit the command before it runs."
  :description "Edit, then run"
  (interactive)
  (elff--call-or-reopen #'elff--edit-session))

(transient-define-suffix elff--do-save ()
  "Save the command as a preset."
  :description "Save as preset"
  :transient t
  (interactive)
  (let* ((session (elff--scope))
         (name (or (elff--blank-nil (read-string "Preset name: "))
                   (user-error "The preset name must not be empty")))
         (description (elff--blank-nil
                       (read-string "Description (optional): "))))
    (elff--save-session-preset session name description)
    (message "Saved the preset %s" name)))

;;;; Trim fields

(defun elff--trim-state (session)
  "Return the trim state of SESSION as a list (START END MODE)."
  (let ((opts (elff-input-opts (elff--input session))))
    (list (elff-opt-get opts "ss")
          (elff-opt-get opts "to")
          (if (equal (elff--output-opt session "c") "copy") 'fast 'accurate))))

(defun elff--set-trim-part (session part value)
  "Set PART of the trim state of SESSION to VALUE.
PART is 0 for the start, 1 for the end, or 2 for the mode."
  (let ((state (elff--trim-state session)))
    (setf (nth part state) value)
    (apply #'elff-set-trim (elff-session-cmd session) state)))

(elff--define-field elff--f-trim-start "Start time"
  :getter (lambda (s) (nth 0 (elff--trim-state s)))
  :setter (lambda (s v) (elff--set-trim-part s 0 v))
  :read-fn (lambda (_s) (elff--blank-nil
                         (read-string "Start time (90 or 1:30, empty to remove): "))))

(elff--define-field elff--f-trim-end "End time"
  :getter (lambda (s) (nth 1 (elff--trim-state s)))
  :setter (lambda (s v) (elff--set-trim-part s 1 v))
  :read-fn (lambda (_s) (elff--blank-nil
                         (read-string "End time (90 or 1:30, empty to remove): "))))

(elff--define-field elff--f-trim-fast "Fast mode"
  :getter (lambda (s) (when (eq (nth 2 (elff--trim-state s)) 'fast) "yes"))
  :setter (lambda (s v) (elff--set-trim-part s 2 v))
  :read-fn (lambda (s) (if (eq (nth 2 (elff--trim-state s)) 'fast)
                           'accurate
                         'fast)))

;;;; Menu

(declare-function elff-inputs-menu "elff-file-menu" ())
(declare-function elff-metadata-menu "elff-file-menu" ())
(declare-function elff-graph-menu "elff-filter-menu" (session))
(declare-function elff--do-batch-report "elff-batch" ())

(transient-define-prefix elff ()
  "Build and run one ffmpeg command.
The menu shows the stream table of the output.  Open a stream to edit
it.  In Dired, the menu works on the marked files."
  :refresh-suffixes t
  [:description elff--header-info ""]
  ["Streams" :class transient-column
   :setup-children elff--stream-table-children]
  [["Output"
    ("-f" elff--f-container)
    ("-o" elff--f-output-pattern)
    ("-y" elff--f-overwrite)
    ("-I" elff--f-input-extra)
    ("-O" elff--f-output-extra)
    ("I" "Input files" elff-inputs-menu :transient transient--do-recurse)
    ("M" "Metadata" elff-metadata-menu :transient transient--do-recurse)]
   ["Trim"
    ("-S" elff--f-trim-start)
    ("-E" elff--f-trim-end)
    ("-F" elff--f-trim-fast)
    (:info "Fast trim cuts at keyframes.")]]
  [["Filters"
    ("G" "Filter graph" elff-graph-menu
     :transient transient--do-recurse)]
   ["Saved"
    ("p" "Apply preset" elff-apply-preset :transient transient--do-exit)
    ("S" elff--do-save)
    ("h" "History" elff-open-history :transient transient--do-exit)
    ("y" "Copy preset for config" elff-copy-preset-for-config)]
   ["Actions"
    ("RET" elff--do-run)
    ("L" elff--do-batch-report :if elff--batch-p)
    ("w" elff--do-copy)
    ("e" elff--do-edit)
    ("P" elff--do-preview)]]
  (interactive)
  (elff-menu-open (elff--context-files)))

(defun elff-menu-open (files &optional cmd)
  "Open the main menu on the list FILES.
If CMD is non-nil, use it as the command template."
  (transient-setup 'elff nil nil
                   :scope (elff-session-new files cmd)))

;;;; Preview

(defun elff--seconds-text (time)
  "Return the time value TIME as a number of seconds in a string."
  (let ((seconds (elff-timestamp-seconds time)))
    (if (= seconds (ffloor seconds))
        (format "%d" seconds)
      (number-to-string seconds))))

(defun elff--preview-args (session program)
  "Return the argument list to play the first file of SESSION.
PROGRAM is the absolute path of the player.  If PROGRAM is mpv, the
arguments include the trim times of SESSION."
  (let ((file (car (elff-session-files session))))
    (if (equal (file-name-base program) "mpv")
        (pcase-let ((`(,start ,end ,_) (elff--trim-state session)))
          (append (list program)
                  (and start (list (concat "--start=" (elff--seconds-text start))))
                  (and end (list (concat "--end=" (elff--seconds-text end))))
                  (list "--" file)))
      (list program file))))

(defun elff-preview (session)
  "Play the first file of SESSION with `elff-preview-program'.
The player runs as a separate process.  Return the process."
  (let ((program (elff--program 'elff-preview-program)))
    (make-process :name "elff-preview"
                  :command (elff--preview-args session program)
                  :noquery t)))

(transient-define-suffix elff--do-preview ()
  "Play the input file.  The menu stays open."
  :description "Preview input" :transient t
  (interactive)
  (condition-case err
      (elff-preview (elff--scope))
    (user-error (message "%s" (error-message-string err)))))

;;;; Entry points

(declare-function dired-get-marked-files "dired")

(defun elff--context-files ()
  "Return the input files for a new menu.
In Dired, return the marked files, or the file at point.  In other
buffers, read one file name."
  (if (derived-mode-p 'dired-mode)
      (or (dired-get-marked-files)
          (user-error "Dired has no file at point"))
    (list (expand-file-name (read-file-name "Input file: " nil nil t)))))

;;;; Presets and history

(defun elff-apply-preset ()
  "Open the menu with a preset for the current files."
  (interactive)
  (let ((preset (elff-read-preset)))
    (elff-menu-open (if-let* ((session (transient-scope (quote elff))))
                      (elff-session-files session)
                    (elff--context-files))
                  (elff-preset-to-cmd preset))))

(defun elff--open-history-entry (entry)
  "Open the history ENTRY.
For a command from the menu, open the menu on its input file.  For a
command that the user edited, ask, and then run it again."
  (if-let* ((text (plist-get entry :shell)))
      (when (y-or-n-p (format "%s\nRun this command again? " text))
        (elff-run-shell text :label "edited command"))
    (let* ((cmd (elff-cmd-from-plist (plist-get entry :cmd)))
           (file (elff-input-file (car (elff-cmd-inputs cmd)))))
      (elff-menu-open (list file) cmd))))

(defun elff-open-history ()
  "Select a command from the history and open it."
  (interactive)
  (elff--open-history-entry (elff-read-history)))

(provide 'elff-menu)
;;; elff-menu.el ends here
