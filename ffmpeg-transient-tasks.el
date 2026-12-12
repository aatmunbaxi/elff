;;; ffmpeg-transient-tasks.el --- Task logic for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A task is one type of work, for example convert or trim.  This file
;; makes a new command for each task.  It also gives the setters that
;; change a command.
;;
;; A setter changes the command and returns it.  If the change makes a
;; conflict, the setter signals a `user-error' and does not change the
;; command.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ffmpeg-transient-model)
(require 'ffmpeg-transient-probe)
(require 'ffmpeg-transient-data)
(require 'ffmpeg-transient-caps)

(defconst ffmpeg-transient-tasks '(convert scale trim audio subtitles)
  "The tasks that the menu offers, in menu order.")

;;;; New commands

(defun ffmpeg-transient--first-stream (media type)
  "Return the first stream of TYPE in MEDIA, or nil if MEDIA has none."
  (cl-find type (ffmpeg-transient-media-streams media)
           :key #'ffmpeg-transient-stream-type))

(defun ffmpeg-transient--task-output (task media)
  "Return the output for a new command of TASK on MEDIA."
  (pcase task
    ('audio
     (let ((s (or (ffmpeg-transient--first-stream media 'audio)
                  (user-error "This file has no audio stream"))))
       (make-ffmpeg-transient-output
        :file (format "{base}-audio.%s"
                      (or (cdr (assoc (ffmpeg-transient-stream-codec s)
                                      ffmpeg-transient-data-audio-extensions))
                          "mka"))
        :maps (list (ffmpeg-transient-stream-spec s))
        :opts (list (cons "c:a" "copy")))))
    ('subtitles
     (let* ((s (or (ffmpeg-transient--first-stream media 'subtitle)
                   (user-error "This file has no subtitle stream")))
            (ext (cond ((not (ffmpeg-transient-stream-bitmap-p s)) "srt")
                       ((equal (ffmpeg-transient-stream-codec s) "hdmv_pgs_subtitle")
                        "sup")
                       (t "mks"))))
       (make-ffmpeg-transient-output
        :file (format "{base}-subtitles.%s" ext)
        :maps (list (ffmpeg-transient-stream-spec s))
        :opts (list (cons "c:s" (if (equal ext "srt") "srt" "copy"))))))
    (_ (make-ffmpeg-transient-output :file (format "{base}-%s.{ext}" task)))))

(defun ffmpeg-transient-task-new (task media)
  "Return a new command for TASK on the file that MEDIA describes.
The input file of the command is empty.  The function
`ffmpeg-transient-apply' sets it."
  (make-ffmpeg-transient-cmd
   :task task
   :global (list (list "hide_banner") (list "nostats")
                 (cons "progress" "pipe:1") (list "n"))
   :inputs (list (make-ffmpeg-transient-input :file ""))
   :outputs (list (ffmpeg-transient--task-output task media))))

(defun ffmpeg-transient--switch-default (current old new)
  "Return the value for a task switch.
CURRENT is the value in the command.  OLD is the default of the old
task.  NEW is the default of the new task.  If CURRENT is OLD, the user
did not change the value, so return NEW.  If not, return CURRENT."
  (if (equal current old) new current))

(defun ffmpeg-transient-task-switch (cmd media task)
  "Return a copy of CMD for TASK on the file that MEDIA describes.
The copy keeps all values that the user set.  The output name, the
streams, and the codec options that are still the defaults of the old
task get the defaults of TASK.  CMD does not change.  Signal a
`user-error' if MEDIA has no stream for TASK."
  (let* ((new (ffmpeg-transient-cmd-copy cmd))
         (out (car (ffmpeg-transient-cmd-outputs new)))
         (from (ffmpeg-transient--task-output
                (or (ffmpeg-transient-cmd-task cmd) 'convert) media))
         (to (ffmpeg-transient--task-output task media))
         (opts (ffmpeg-transient-output-opts out)))
    (dolist (name (delete-dups
                   (mapcar #'car (append (ffmpeg-transient-output-opts from)
                                         (ffmpeg-transient-output-opts to)))))
      (setq opts (ffmpeg-transient--set-opt
                  opts name
                  (ffmpeg-transient--switch-default
                   (ffmpeg-transient-opt-get opts name)
                   (ffmpeg-transient-opt-get (ffmpeg-transient-output-opts from) name)
                   (ffmpeg-transient-opt-get (ffmpeg-transient-output-opts to) name)))))
    (setf (ffmpeg-transient-output-opts out) opts
          (ffmpeg-transient-output-file out)
          (ffmpeg-transient--switch-default (ffmpeg-transient-output-file out)
                                            (ffmpeg-transient-output-file from)
                                            (ffmpeg-transient-output-file to))
          (ffmpeg-transient-output-maps out)
          (ffmpeg-transient--switch-default (ffmpeg-transient-output-maps out)
                                            (ffmpeg-transient-output-maps from)
                                            (ffmpeg-transient-output-maps to))
          (ffmpeg-transient-cmd-task new) task)
    new))

(defun ffmpeg-transient-task-sections (task)
  "Return the list of tasks for the menu sections, with TASK first."
  (cons task (remq task ffmpeg-transient-tasks)))

;;;; Conflicts

(defun ffmpeg-transient--check-output (out)
  "Signal a `user-error' if the output OUT has a conflict."
  (let ((opts (ffmpeg-transient-output-opts out)))
    (when (assoc "scale" (ffmpeg-transient-output-vfilters out))
      (when (equal (ffmpeg-transient-opt-get opts "c") "copy")
        (user-error "Fast trim copies the streams.  It cannot scale the video.  Use accurate trim"))
      (when (equal (ffmpeg-transient-opt-get opts "c:v") "copy")
        (user-error "The video copy option cannot scale the video.  Select a video encoder")))
    (when (and (equal (ffmpeg-transient-opt-get opts "c") "copy")
               (ffmpeg-transient-opt-get opts "c:v")
               (not (equal (ffmpeg-transient-opt-get opts "c:v") "copy")))
      (user-error "Fast trim copies the streams.  It cannot change the video codec.  Use accurate trim"))))

(defun ffmpeg-transient--update-output (cmd fn)
  "Change the first output of CMD with FN and return CMD.
FN takes a copy of the output and returns the changed output.  If the
changed output has a conflict, signal a `user-error' and keep CMD."
  (let* ((old (car (ffmpeg-transient-cmd-outputs cmd)))
         (new (funcall fn (ffmpeg-transient--output-copy old))))
    (ffmpeg-transient--check-output new)
    (setf (ffmpeg-transient-cmd-outputs cmd)
          (cons new (cdr (ffmpeg-transient-cmd-outputs cmd))))
    cmd))

(defun ffmpeg-transient--output-copy (out)
  "Return a deep copy of the output OUT."
  (car (ffmpeg-transient-cmd-outputs
        (ffmpeg-transient-cmd-copy (make-ffmpeg-transient-cmd :outputs (list out))))))

(defun ffmpeg-transient--set-opt (opts name value)
  "Return OPTS with NAME set to VALUE, or without NAME if VALUE is nil."
  (if value
      (ffmpeg-transient-opt-set opts name value)
    (ffmpeg-transient-opt-del opts name)))

;;;; Timestamps

(defconst ffmpeg-transient--timestamp-regexps
  '("\\`[0-9]+\\(?:\\.[0-9]+\\)?\\(s\\|ms\\|us\\)?\\'"
    "\\`\\(?:[0-9]+:[0-5]?[0-9]\\|[0-5]?[0-9]\\):[0-5][0-9]\\(?:\\.[0-9]+\\)?\\'")
  "The forms of a time value that ffmpeg accepts.
The first form is a number of seconds with an optional unit.  The
second form is [H:]MM:SS with optional fractions of a second.  The
minutes and the seconds are at most 59, as ffmpeg requires.")

(defun ffmpeg-transient-timestamp-valid-p (string)
  "Return non-nil if STRING is a time value that ffmpeg accepts."
  (and (stringp string)
       (cl-some (lambda (re) (string-match-p re string))
                ffmpeg-transient--timestamp-regexps)))

(defun ffmpeg-transient-timestamp-seconds (string)
  "Return the number of seconds in the time value STRING."
  (if (string-match (car ffmpeg-transient--timestamp-regexps) string)
      (/ (string-to-number string)
         (pcase (match-string 1 string)
           ("ms" 1000.0) ("us" 1000000.0) (_ 1.0)))
    (let ((total 0.0))
      (dolist (part (split-string string ":"))
        (setq total (+ (* total 60) (string-to-number part))))
      total)))

;;;; Setters

(defun ffmpeg-transient-set-scale (cmd w h)
  "Set the scale filter of CMD to width W and height H.
W and H are strings.  If both are nil, remove the scale filter."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (let ((filters (cl-remove "scale" (ffmpeg-transient-output-vfilters out)
                               :key #'car :test #'equal)))
       (setf (ffmpeg-transient-output-vfilters out)
             (if (or w h)
                 (append filters
                         (list (list "scale" (cons "w" (or w "-2"))
                                     (cons "h" (or h "-2")))))
               filters))
       out))))

(defun ffmpeg-transient-set-trim (cmd start end mode)
  "Set the trim times of CMD to START and END.
START and END are time strings or nil.  MODE is `fast' or `accurate'.
Fast mode copies the streams.  Accurate mode encodes them again."
  (dolist (time (list start end))
    (when (and time (not (ffmpeg-transient-timestamp-valid-p time)))
      (user-error "The time %s is not valid.  Use seconds (90) or H:MM:SS (1:30:00)"
                  time)))
  (when (and start end
             (<= (ffmpeg-transient-timestamp-seconds end)
                 (ffmpeg-transient-timestamp-seconds start)))
    (user-error "The end time must be after the start time"))
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (setf (ffmpeg-transient-output-opts out)
           (ffmpeg-transient--set-opt (ffmpeg-transient-output-opts out)
                                      "c" (and (eq mode 'fast) "copy")))
     out))
  (let ((in (car (ffmpeg-transient-cmd-inputs cmd))))
    (setf (ffmpeg-transient-input-opts in)
          (ffmpeg-transient--set-opt
           (ffmpeg-transient--set-opt (ffmpeg-transient-input-opts in) "ss" start)
           "to" end)))
  cmd)

(defun ffmpeg-transient--codec-opt (type)
  "Return the codec option name for streams of TYPE."
  (pcase type ('video "c:v") ('audio "c:a") ('subtitle "c:s")))

(defun ffmpeg-transient-set-codec (cmd type encoder)
  "Set the encoder of CMD for streams of TYPE to ENCODER.
TYPE is `video', `audio', or `subtitle'.  If ENCODER is nil, remove
the encoder option."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (setf (ffmpeg-transient-output-opts out)
           (ffmpeg-transient--set-opt (ffmpeg-transient-output-opts out)
                                      (ffmpeg-transient--codec-opt type) encoder))
     out)))

(defun ffmpeg-transient-set-quality (cmd kind value)
  "Set the video quality of CMD.
KIND is `crf' or `bitrate'.  VALUE is a string, or nil to remove the
option.  Each kind removes the other kind."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (let ((opts (ffmpeg-transient-output-opts out)))
       (setf (ffmpeg-transient-output-opts out)
             (pcase kind
               ('crf (ffmpeg-transient--set-opt
                      (if value (ffmpeg-transient-opt-del opts "b:v") opts)
                      "crf" value))
               ('bitrate (ffmpeg-transient--set-opt
                          (if value (ffmpeg-transient-opt-del opts "crf") opts)
                          "b:v" value))))
       out))))

(defun ffmpeg-transient-set-container (cmd ext)
  "Set the extension of the output name pattern of CMD to EXT."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (setf (ffmpeg-transient-output-file out)
           (concat (file-name-sans-extension (ffmpeg-transient-output-file out))
                   "." ext))
     out)))

(defun ffmpeg-transient-set-streams (cmd specs)
  "Set the streams of CMD to the stream specifiers SPECS.
If SPECS is nil, the command has no -map option.  Then ffmpeg selects
the streams."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out) (setf (ffmpeg-transient-output-maps out) specs) out)))

(defun ffmpeg-transient-set-option (cmd name value)
  "Set the output option NAME of CMD to VALUE.
If VALUE is nil, remove the option."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out)
     (setf (ffmpeg-transient-output-opts out)
           (ffmpeg-transient--set-opt (ffmpeg-transient-output-opts out) name value))
     out)))

(defun ffmpeg-transient-set-overwrite (cmd overwrite)
  "Make CMD write over files that exist if OVERWRITE is non-nil.
If OVERWRITE is nil, ffmpeg stops when the output file exists."
  (let ((from (if overwrite "n" "y"))
        (to (if overwrite "y" "n")))
    (setf (ffmpeg-transient-cmd-global cmd)
          (mapcar (lambda (o) (if (equal (car o) from) (list to) o))
                  (ffmpeg-transient-cmd-global cmd))))
  cmd)

(defun ffmpeg-transient-set-output-pattern (cmd pattern)
  "Set the output name pattern of CMD to PATTERN."
  (ffmpeg-transient--update-output
   cmd
   (lambda (out) (setf (ffmpeg-transient-output-file out) pattern) out)))

;;;; Warnings

(defun ffmpeg-transient--output-maps-type-p (out type)
  "Return non-nil if the output OUT can have a stream of TYPE.
TYPE is `video', `audio', or `subtitle'.  An output with no stream
selection can have all types.  If every selected stream has a stream
type, OUT can have TYPE only if one of them has this type."
  (let ((maps (ffmpeg-transient-output-maps out))
        (letter (pcase type ('video "v") ('audio "a") (_ "s"))))
    (or (null maps)
        (cl-some (lambda (spec)
                   (or (not (string-match "\\`[^:]+:\\([vas]\\):" spec))
                       (equal (match-string 1 spec) letter)))
                 maps))))

(defun ffmpeg-transient-cmd-warnings (cmd)
  "Return a list of warnings for CMD.
A warning tells that the output format cannot hold the codec of an
encoder.  An encoder for a stream type that the output does not select
gets no warning.  Warnings do not stop the command."
  (let (warnings)
    (dolist (out (ffmpeg-transient-cmd-outputs cmd))
      (let* ((ext (file-name-extension (ffmpeg-transient-output-file out)))
             (muxer (cdr (assoc ext ffmpeg-transient-data-extension-muxers))))
        (when muxer
          (dolist (opt (ffmpeg-transient-output-opts out))
            (let ((type (pcase (car opt)
                          ("c:v" 'video) ("c:a" 'audio) ("c:s" 'subtitle))))
              (when (and type (cdr opt) (not (equal (cdr opt) "copy"))
                         (ffmpeg-transient--output-maps-type-p out type))
                (let ((codec (ffmpeg-transient-caps-encoder-codec (cdr opt))))
                  (when (and codec
                             (null (ffmpeg-transient-codec-fits-p muxer codec type)))
                    (push (format "The %s format cannot hold %s %s."
                                  ext codec
                                  (if (eq type 'subtitle) "subtitles" type))
                          warnings)))))))))
    (nreverse warnings)))

(provide 'ffmpeg-transient-tasks)
;;; ffmpeg-transient-tasks.el ends here
