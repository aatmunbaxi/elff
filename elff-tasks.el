;;; elff-tasks.el --- Command rules for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file makes a new command.  It also gives the setters that
;; change a command, and the rules that a command must obey: the
;; container fit, the copy rule, and the fast trim rule.
;;
;; A setter changes the command and returns it.  If the change makes a
;; conflict, the setter signals a `user-error' and does not change the
;; command.
;;
;; A target is the thing that a submenu changes.  A target is a type
;; symbol (`video', `audio', or `subtitle') for the type defaults, or an
;; integer for one entry.  The integer is the index of the entry, from
;; 0.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'elff-model)
(require 'elff-streams)
(require 'elff-probe)
(require 'elff-data)
(require 'elff-caps)

;;;; New commands

(defun elff--first-stream (media type)
  "Return the first stream of TYPE in MEDIA, or nil if MEDIA has none."
  (cl-find type (elff-media-streams media)
           :key #'elff-stream-type))

(defun elff-cmd-new (media)
  "Return a new command for the file that MEDIA describes.
The command keeps each stream of MEDIA that the container of the
output can hold.  The container is the container of the input file.
The input file of the command is empty.  The function `elff-apply'
sets it."
  (let ((cmd (make-elff-cmd
              :global (list (list "hide_banner") (list "nostats")
                            (cons "progress" "pipe:1") (list "n"))
              :inputs (list (make-elff-input :file "" :kind 'main))
              :outputs (list (make-elff-output
                              :file (format "{base}-convert.%s"
                                            (or (file-name-extension
                                                 (or (elff-media-file media) ""))
                                                "mkv"))
                              :streams (elff-entries-for-media media))))))
    (elff-fit-entries cmd (list media))))

;;;; Container fit

(defconst elff--graph-drop "Used by the filter graph."
  "The drop reason of an entry that the filter graph uses.
The container fit does not change an entry with this reason.")

(defun elff--output-ext (out)
  "Return the extension of the file name of the output OUT, or nil."
  (file-name-extension (elff-output-file out)))

(defun elff--output-muxer (out)
  "Return the muxer for the extension of the output OUT, or nil.
An extension that is not in `elff-data-extension-muxers' is the name
of the muxer.  An extension with a token, for example {ext}, gives nil."
  (let ((ext (elff--output-ext out)))
    (or (cdr (assoc ext elff-data-extension-muxers))
        (and ext (string-match-p "\\`[A-Za-z0-9_]+\\'" ext) ext))))

(defun elff--entry-stream (entry media-list)
  "Return the input stream of ENTRY in MEDIA-LIST, or nil.
Only an entry for one stream, for example \"0:a:1\", has an input
stream.  MEDIA-LIST has one media structure for each input."
  (let ((source (string-remove-suffix "?" (plist-get entry :source)))
        (type (elff-entry-type entry)))
    (when (string-match "\\`\\([0-9]+\\):[vasdt]:\\([0-9]+\\)\\'" source)
      (let ((media (nth (string-to-number (match-string 1 source)) media-list))
            (k (string-to-number (match-string 2 source))))
        (and media
             (cl-find-if (lambda (s) (and (eq (elff-stream-type s) type)
                                          (eql (elff-stream-type-index s) k)))
                         (elff-media-streams media)))))))

(defun elff--entry-codec (out entry)
  "Return the effective encoder of ENTRY in the output OUT, or nil.
This is the encoder of the entry.  If the entry has none, it is the
default encoder of its type in OUT."
  (or (elff-opt-get (plist-get entry :opts) "c")
      (let ((name (elff--codec-opt (elff-entry-type entry))))
        (and name (elff-opt-get (elff-output-opts out) name)))))

(defun elff--image-subtitles-p (muxer)
  "Return non-nil if the muxer MUXER can hold image subtitles."
  (or (not (assoc muxer elff-data-container-codecs))
      (cl-some (lambda (codec) (elff-codec-fits-p muxer codec 'subtitle))
               elff-data-bitmap-subtitle-codecs)))

(defun elff--no-default-p (muxer type)
  "Return non-nil if MUXER has no default encoder for TYPE.
A muxer that gives no default for any type does not count.  Its help
text has no data."
  (let ((help (elff-caps-muxer muxer)))
    (and (or (plist-get help :video) (plist-get help :audio)
             (plist-get help :subtitle))
         (null (plist-get help (intern (format ":%s" type)))))))

(defun elff--fit-reason (out entry stream)
  "Return the reason why the output OUT cannot hold ENTRY, or nil.
STREAM is the input stream of ENTRY.  A stream that the output copies
must have a codec that the container can hold.  A stream with no
encoder needs a default encoder of the container.  Fast trim copies all
streams."
  (let* ((ext (elff--output-ext out))
         (muxer (elff--output-muxer out))
         (type (elff-entry-type entry))
         (codec (elff-stream-codec stream)))
    (when muxer
      (cond
       ((memq type '(attachment data))
        (unless (elff-codec-fits-p muxer codec type)
          (if (eq type 'attachment)
              (format "The %s format cannot hold attachments." ext)
            (format "The %s format cannot hold data streams." ext))))
       ((and (eq type 'subtitle) (elff-stream-bitmap-p stream)
             (not (elff--image-subtitles-p muxer)))
        (format "The %s format cannot hold image subtitles." ext))
       ((and (equal (or (elff--entry-codec out entry)
                        (elff-opt-get (elff-output-opts out) "c"))
                    "copy")
             (null (elff-codec-fits-p muxer codec type)))
        (format "The %s format cannot hold %s." ext codec))
       ((and (memq type '(video audio subtitle))
             (not (or (elff--entry-codec out entry)
                      (elff-opt-get (elff-output-opts out) "c")))
             (elff--no-default-p muxer type))
        (format "The %s format has no default %s encoder." ext type))))))

(defun elff-fit-entries (cmd media-list)
  "Set the automatic drops of CMD for the container of its output.
MEDIA-LIST has one media structure for each input.  A kept entry whose
stream cannot go into the container gets a reason as its drop value.
If the stream of an entry with a reason now fits, the output keeps the
entry again.  A drop that the user made, and a drop for the filter
graph, do not change.  Return CMD."
  (let ((out (car (elff-cmd-outputs cmd))))
    (when out
      (elff--entries-put
       cmd
       (elff--entries-map
        cmd
        (lambda (_i e)
          (let ((drop (plist-get e :drop))
                (stream (elff--entry-stream e media-list)))
            (if (or (eq drop t) (equal drop elff--graph-drop) (null stream))
                e
              (plist-put e :drop (elff--fit-reason out e stream))))))))
    cmd))

;;;; Conflicts

(defun elff--label-type (label)
  "Return the stream type of LABEL, or nil if LABEL has no known type.
LABEL is a stream specifier such as \"0:v:0\" or \"0:a?\", or the
label of a filter pad such as \"v1\" or \"a2\".  The type is
`video' or `audio'."
  (when (or (string-match "\\`[0-9]+:\\([va]\\)\\(?:[:?]\\|\\'\\)" label)
            (string-match "\\`\\([va]\\)[0-9]+\\'" label))
    (if (equal (match-string 1 label) "v") 'video 'audio)))

(defun elff--graph-types (graph)
  "Return the stream types of the filter outputs in GRAPH."
  (delete-dups
   (delq nil (mapcar #'elff--label-type
                     (mapcan (lambda (step)
                               (copy-sequence (elff-chain-out step)))
                             graph)))))

(defun elff--kept-entries (out)
  "Return the entries of the output OUT that the output keeps."
  (cl-remove-if (lambda (e) (plist-get e :drop)) (elff-output-streams out)))

(defun elff--entry-chain (out entry)
  "Return the effective filter chain of ENTRY in the output OUT.
This is the chain of the entry.  If the entry has none, it is the
default chain of its type.  An entry from the filter graph has no
default chain.  An entry with its own copy encoder has no default chain
too."
  (or (plist-get entry :filters)
      (and (elff-entry-input entry)
           (not (equal (elff-opt-get (plist-get entry :opts) "c") "copy"))
           (memq (elff-entry-type entry) '(video audio))
           (elff--output-filters out (elff-entry-type entry)))))

(defun elff--check-entries (out)
  "Signal a `user-error' if an entry of the output OUT has a conflict.
The function checks each kept entry with its effective encoder and its
effective filter chain.  Thus the copy rules of a type apply only if a
kept entry uses the default of the type.  A stream from the filter
graph needs encoding."
  (let ((opts (elff-output-opts out))
        (kept (elff--kept-entries out)))
    (when (equal (elff-opt-get opts "c") "copy")
      (when (cl-some (lambda (e) (plist-get e :filters)) kept)
        (user-error "Fast trim copies the streams.  It cannot use filters.  Use accurate trim"))
      (dolist (e kept)
        (let ((codec (elff-opt-get (plist-get e :opts) "c")))
          (when (and codec (not (equal codec "copy")))
            (user-error "Fast trim copies the streams.  It cannot change the %s codec.  Use accurate trim"
                        (elff-entry-type e))))))
    (dolist (e kept)
      (let ((graph (null (elff-entry-input e)))
            (chain (elff--entry-chain out e)))
        (when (and graph (plist-get e :filters))
          (user-error "This stream comes from the filter graph.  Change its filters in the graph menu"))
        (when (and (equal (elff--entry-codec out e) "copy") (or graph chain))
          (if (and (eq (elff-entry-type e) 'video) (not graph)
                   (not (plist-get e :filters))
                   (not (elff-opt-has-p (plist-get e :opts) "c"))
                   (assoc "scale" chain))
              (user-error "The video copy option cannot scale the video.  Select a video encoder")
            (user-error "Filters need encoding.  Select a %s encoder, not copy"
                        (elff-entry-type e))))))))

(defun elff--check-output (out &optional graph-types)
  "Signal a `user-error' if the output OUT has a conflict.
GRAPH-TYPES is the list of stream types that the filter graph of the
command gives.  The streams of these types need encoding."
  (let ((opts (elff-output-opts out)))
    (when (and (equal (elff-opt-get opts "c") "copy")
               (or (elff-output-vfilters out)
                   (elff-output-afilters out)
                   graph-types)
               (not (assoc "scale" (elff-output-vfilters out))))
      (user-error "Fast trim copies the streams.  It cannot use filters.  Use accurate trim"))
    (when (and (assoc "scale" (elff-output-vfilters out))
               (equal (elff-opt-get opts "c") "copy"))
      (user-error "Fast trim copies the streams.  It cannot scale the video.  Use accurate trim"))
    (when (and (equal (elff-opt-get opts "c") "copy")
               (elff-opt-get opts "c:v")
               (not (equal (elff-opt-get opts "c:v") "copy")))
      (user-error "Fast trim copies the streams.  It cannot change the video codec.  Use accurate trim"))
    (elff--check-entries out)))

(defun elff--update-output (cmd fn)
  "Change the first output of CMD with FN and return CMD.
FN takes a copy of the output and returns the changed output.  If the
changed output has a conflict, signal a `user-error' and keep CMD.
The filter graph of CMD is part of the check."
  (let* ((old (car (elff-cmd-outputs cmd)))
         (new (funcall fn (elff--output-copy old))))
    (elff--check-output
     new (elff--graph-types (elff-cmd-graph cmd)))
    (setf (elff-cmd-outputs cmd)
          (cons new (cdr (elff-cmd-outputs cmd))))
    cmd))

(defun elff--output-copy (out)
  "Return a deep copy of the output OUT."
  (car (elff-cmd-outputs
        (elff-cmd-copy (make-elff-cmd :outputs (list out))))))

(defun elff--set-opt (opts name value)
  "Return OPTS with NAME set to VALUE, or without NAME if VALUE is nil."
  (if value
      (elff-opt-set opts name value)
    (elff-opt-del opts name)))

;;;; Timestamps

(defconst elff--timestamp-regexps
  '("\\`[0-9]+\\(?:\\.[0-9]+\\)?\\(s\\|ms\\|us\\)?\\'"
    "\\`\\(?:[0-9]+:[0-5]?[0-9]\\|[0-5]?[0-9]\\):[0-5][0-9]\\(?:\\.[0-9]+\\)?\\'")
  "The forms of a time value that ffmpeg accepts.
The first form is a number of seconds with an optional unit.  The
second form is [H:]MM:SS with optional fractions of a second.  The
minutes and the seconds are at most 59, as ffmpeg requires.")

(defun elff-timestamp-valid-p (string)
  "Return non-nil if STRING is a time value that ffmpeg accepts."
  (and (stringp string)
       (cl-some (lambda (re) (string-match-p re string))
                elff--timestamp-regexps)))

(defun elff-timestamp-seconds (string)
  "Return the number of seconds in the time value STRING."
  (if (string-match (car elff--timestamp-regexps) string)
      (/ (string-to-number string)
         (pcase (match-string 1 string)
           ("ms" 1000.0) ("us" 1000000.0) (_ 1.0)))
    (let ((total 0.0))
      (dolist (part (split-string string ":"))
        (setq total (+ (* total 60) (string-to-number part))))
      total)))

;;;; Setters

(defun elff--output-filters (out type)
  "Return the filter chain of the output OUT for TYPE.
TYPE is `video' or `audio'."
  (if (eq type 'video)
      (elff-output-vfilters out)
    (elff-output-afilters out)))

(defun elff-chain-candidates (type)
  "Return the names of the filters for a chain of TYPE.
TYPE is `video' or `audio'.  A filter fits if its input and its output
both have the one stream type TYPE."
  (let (names)
    (dolist (f (elff-caps-filters))
      (when (and (equal (plist-get f :in) (list type))
                 (equal (plist-get f :out) (list type)))
        (push (plist-get f :name) names)))
    (nreverse names)))

(defun elff--target-entry (out target)
  "Return the entry TARGET of the output OUT.
TARGET is the index of the entry, from 0.  Signal a `user-error' if OUT
has no such entry."
  (let ((entries (elff-output-streams out)))
    (unless (and (natnump target) (< target (length entries)))
      (user-error "The output has no stream %s"
                  (if (natnump target) (1+ target) target)))
    (nth target entries)))

(defun elff--update-target (cmd target fn)
  "Change the TARGET of CMD with FN and return CMD.
If TARGET is a type, FN takes a copy of the output and returns it.  If
TARGET is an index, FN takes a copy of the output and a copy of the
entry, and returns the changed entry.  If the change makes a conflict,
signal a `user-error' and keep CMD."
  (if (symbolp target)
      (elff--update-output cmd fn)
    (elff--target-entry (car (elff-cmd-outputs cmd)) target)
    (elff--update-output
     cmd
     (lambda (out)
       (let ((i -1))
         (setf (elff-output-streams out)
               (mapcar (lambda (e)
                         (if (= (cl-incf i) target) (funcall fn out e) e))
                       (elff-output-streams out))))
       out))))

(defun elff-target-chain (cmd target)
  "Return the filter chain of TARGET in CMD.
For a type, this is the default chain of the type.  For an entry, this
is the chain of the entry.  The chain is a list of (NAME . ARGS)."
  (let ((out (car (elff-cmd-outputs cmd))))
    (cond ((memq target '(video audio)) (elff--output-filters out target))
          ((symbolp target) nil)
          (t (plist-get (elff--target-entry out target) :filters)))))

(defun elff-target-codec (cmd target)
  "Return the effective encoder of TARGET in CMD, or nil.
For a type, this is the default encoder of the type.  For an entry,
this is the encoder of the entry.  If the entry has none, it is the
default encoder of its type."
  (let ((out (car (elff-cmd-outputs cmd))))
    (if (symbolp target)
        (elff-opt-get (elff-output-opts out) (elff--codec-opt target))
      (elff--entry-codec out (elff--target-entry out target)))))

(defun elff-default-encoder (muxer type)
  "Return the name of the default encoder of MUXER for TYPE, or nil.
The codec is the default codec of MUXER for TYPE.  The encoder is the
first encoder of ffmpeg for this codec.  An encoder that is not
experimental comes before an experimental encoder."
  (let* ((codec (plist-get (elff-caps-muxer muxer)
                           (intern (format ":%s" type))))
         (encoders (and codec
                        (cl-remove-if-not
                         (lambda (e) (equal (plist-get e :codec) codec))
                         (elff-caps-encoders)))))
    (plist-get (or (cl-find-if-not (lambda (e) (plist-get e :experimental))
                                   encoders)
                   (car encoders))
               :name)))

(defun elff--set-target-chain (cmd target filters drop-copy)
  "Set the filter chain of TARGET in CMD to FILTERS and return CMD.
If DROP-COPY is non-nil and FILTERS is not empty, remove the copy
encoder of TARGET.  See `elff-set-target-chain'."
  (when (and (symbolp target) (not (memq target '(video audio))))
    (user-error "Only video and audio streams have filters"))
  (elff--update-target
   cmd target
   (if (symbolp target)
       (lambda (out)
         (if (eq target 'video)
             (setf (elff-output-vfilters out) filters)
           (setf (elff-output-afilters out) filters))
         (if (and filters drop-copy) (elff--drop-copy out target) out))
     (lambda (out e)
       (let ((type (elff-entry-type e)))
         (when (and filters drop-copy (elff-entry-input e)
                    (equal (elff--entry-codec out e) "copy"))
           (setq e (plist-put
                    e :opts
                    (elff--set-opt (plist-get e :opts) "c"
                                   (let ((muxer (elff--output-muxer out)))
                                     (and muxer (elff-default-encoder muxer type))))))
           (message "Filters need encoding.  The %s encoder is now the default of the container"
                    type))
         (plist-put e :filters filters))))))

(defun elff-set-target-chain (cmd target filters)
  "Set the filter chain of TARGET in CMD to FILTERS and return CMD.
FILTERS is a list of (NAME . ARGS).  Filters need encoding.  Thus, if
FILTERS is not empty and the effective encoder of TARGET is copy, the
copy goes.  For a type, the function removes the encoder option of the
type.  For an entry, the entry gets the default encoder of the
container for its type.  The default encoder of the type stays copy for
the other streams.  A stream from the filter graph gets no chain.  See
`elff--check-entries'."
  (elff--set-target-chain cmd target filters t))

(defun elff--drop-copy (out type)
  "Remove the copy encoder for TYPE from the output OUT and return OUT.
Filters of TYPE need encoding.  If the codec option of TYPE is copy,
remove this option and show a message.  Then the encoder is the default
of the container."
  (let ((codec (elff--codec-opt type)))
    (when (equal (elff-opt-get (elff-output-opts out) codec)
                 "copy")
      (setf (elff-output-opts out)
            (elff-opt-del (elff-output-opts out) codec))
      (message "Filters need encoding.  The %s encoder is now the default of the container"
               type)))
  out)

(defun elff-set-scale (cmd target w h)
  "Set the scale filter of TARGET in CMD to width W and height H.
TARGET is `video' for the default chain, or the index of a video
entry.  W and H are strings.  If both are nil, remove the scale filter.
An old scale filter keeps its place in the chain.  A new one goes at
the end.  The scale filter does not remove a copy encoder."
  (let* ((chain (elff-target-chain cmd target))
         (new (and (or w h)
                   (list "scale" (cons "w" (or w "-2"))
                         (cons "h" (or h "-2")))))
         (old (assoc "scale" chain)))
    (elff--set-target-chain
     cmd target
     (cond ((null new) (cl-remove "scale" chain :key #'car :test #'equal))
           (old (mapcar (lambda (f) (if (eq f old) new f)) chain))
           (t (append chain (list new))))
     nil)))

(defun elff-set-trim (cmd start end mode)
  "Set the trim times of CMD to START and END.
START and END are time strings or nil.  MODE is `fast' or `accurate'.
Fast mode copies the streams.  Accurate mode encodes them again."
  (dolist (time (list start end))
    (when (and time (not (elff-timestamp-valid-p time)))
      (user-error "The time %s is not valid.  Use seconds (90) or H:MM:SS (1:30:00)"
                  time)))
  (when (and start end
             (<= (elff-timestamp-seconds end)
                 (elff-timestamp-seconds start)))
    (user-error "The end time must be after the start time"))
  (elff--update-output
   cmd
   (lambda (out)
     (setf (elff-output-opts out)
           (elff--set-opt (elff-output-opts out)
                                      "c" (and (eq mode 'fast) "copy")))
     out))
  (let ((in (car (elff-cmd-inputs cmd))))
    (setf (elff-input-opts in)
          (elff--set-opt
           (elff--set-opt (elff-input-opts in) "ss" start)
           "to" end)))
  cmd)

(defun elff--codec-opt (type)
  "Return the codec option name for streams of TYPE."
  (pcase type ('video "c:v") ('audio "c:a") ('subtitle "c:s")))

(defun elff-set-codec (cmd type encoder)
  "Set the encoder of CMD for streams of TYPE to ENCODER.
TYPE is `video', `audio', or `subtitle'.  If ENCODER is nil, remove
the encoder option."
  (elff--update-output
   cmd
   (lambda (out)
     (setf (elff-output-opts out)
           (elff--set-opt (elff-output-opts out)
                                      (elff--codec-opt type) encoder))
     out)))

(defun elff-set-target-opt (cmd target name value)
  "Set the option NAME of TARGET in CMD to VALUE and return CMD.
NAME has no stream specifier, for example \"c\" or \"b\".  For a type,
the options \"c\" and \"b\" get the letter of the type, for example
\"b:a\" for audio.  Other options keep their name.  For an entry, the
entry gets the option NAME.  If VALUE is nil, remove the option."
  (elff--update-target
   cmd target
   (if (symbolp target)
       (lambda (out)
         (setf (elff-output-opts out)
               (elff--set-opt (elff-output-opts out)
                              (if (member name '("c" "b"))
                                  (format "%s:%s" name
                                          (car (rassq target elff--entry-types)))
                                name)
                              value))
         out)
     (lambda (_out e)
       (plist-put e :opts (elff--set-opt (plist-get e :opts) name value))))))

(defun elff-set-target-codec (cmd target encoder)
  "Set the encoder of TARGET in CMD to ENCODER and return CMD.
For a type, set the default encoder of the type.  For an entry, set the
encoder of the entry.  If ENCODER is nil, remove the encoder option."
  (elff-set-target-opt cmd target "c" encoder))

(defun elff-set-quality (cmd kind value)
  "Set the video quality of CMD.
KIND is `crf' or `bitrate'.  VALUE is a string, or nil to remove the
option.  Each kind removes the other kind."
  (elff--update-output
   cmd
   (lambda (out)
     (let ((opts (elff-output-opts out)))
       (setf (elff-output-opts out)
             (pcase kind
               ('crf (elff--set-opt
                      (if value (elff-opt-del opts "b:v") opts)
                      "crf" value))
               ('bitrate (elff--set-opt
                          (if value (elff-opt-del opts "crf") opts)
                          "b:v" value))))
       out))))

(defun elff-set-container (cmd ext media-list)
  "Set the extension of the output name pattern of CMD to EXT.
Then set the automatic drops of the entries for the new container.
MEDIA-LIST has one media structure for each input.  See
`elff-fit-entries'."
  (elff--update-output
   cmd
   (lambda (out)
     (setf (elff-output-file out)
           (concat (file-name-sans-extension (elff-output-file out))
                   "." ext))
     out))
  (elff-fit-entries cmd media-list))

(defun elff-set-option (cmd name value)
  "Set the output option NAME of CMD to VALUE.
If VALUE is nil, remove the option."
  (elff--update-output
   cmd
   (lambda (out)
     (setf (elff-output-opts out)
           (elff--set-opt (elff-output-opts out) name value))
     out)))

(defun elff-set-file-tag (cmd key value)
  "Set the file tag KEY of CMD to VALUE and return CMD.
If VALUE is nil, remove the tag.  A new tag goes at the end."
  (elff--update-output
   cmd
   (lambda (out)
     (let ((tags (elff-output-tags out)))
       (setf (elff-output-tags out)
             (cond ((null value) (assoc-delete-all key (copy-alist tags)))
                   ((assoc key tags)
                    (mapcar (lambda (tag)
                              (if (equal (car tag) key) (cons key value) tag))
                            tags))
                   (t (append tags (list (cons key value))))))
       out))))

(defun elff-set-strip (cmd flag)
  "Make CMD remove the source metadata if FLAG is non-nil.
Return CMD."
  (elff--update-output
   cmd
   (lambda (out) (setf (elff-output-strip out) (and flag t)) out)))

(defun elff-set-chapters (cmd mode)
  "Set the chapters of CMD to MODE and return CMD.
MODE is the symbol `keep' or the symbol `drop'."
  (unless (memq mode '(keep drop))
    (user-error "The chapters setting must be keep or drop"))
  (elff--update-output
   cmd
   (lambda (out) (setf (elff-output-chapters out) mode) out)))

(defun elff-set-overwrite (cmd overwrite)
  "Make CMD write over files that exist if OVERWRITE is non-nil.
If OVERWRITE is nil, ffmpeg stops when the output file exists."
  (let ((from (if overwrite "n" "y"))
        (to (if overwrite "y" "n")))
    (setf (elff-cmd-global cmd)
          (mapcar (lambda (o) (if (equal (car o) from) (list to) o))
                  (elff-cmd-global cmd))))
  cmd)

(defun elff-set-output-pattern (cmd pattern)
  "Set the output name pattern of CMD to PATTERN."
  (elff--update-output
   cmd
   (lambda (out) (setf (elff-output-file out) pattern) out)))

;;;; Warnings

(defun elff-cmd-warnings (cmd &optional media-list)
  "Return a list of warnings for CMD.
A warning tells that the output format cannot hold the codec of the
effective encoder of a kept entry.  If MEDIA-LIST is non-nil, a warning
also tells that the output format cannot hold a stream that the user
keeps.  MEDIA-LIST has one media structure for each input.  Warnings do
not stop the command."
  (let* ((out (car (elff-cmd-outputs cmd)))
         (ext (and out (elff--output-ext out)))
         (muxer (cdr (assoc ext elff-data-extension-muxers)))
         (i -1)
         warnings)
    (when muxer
      (dolist (e (elff-output-streams out))
        (cl-incf i)
        (let ((type (elff-entry-type e))
              (encoder (elff--entry-codec out e))
              (stream (elff--entry-stream e media-list)))
          (unless (plist-get e :drop)
            (when (and (memq type '(video audio subtitle))
                       encoder (not (equal encoder "copy")))
              (let ((codec (elff-caps-encoder-codec encoder)))
                (when (and codec (null (elff-codec-fits-p muxer codec type)))
                  (cl-pushnew (format "The %s format cannot hold %s %s."
                                      ext codec
                                      (if (eq type 'subtitle) "subtitles" type))
                              warnings :test #'equal))))
            (when (and stream (elff--fit-reason out e stream))
              (push (format "The %s format cannot hold stream %s."
                            ext (elff-entry-output-number cmd i))
                    warnings))))))
    (nreverse warnings)))

(provide 'elff-tasks)
;;; elff-tasks.el ends here
