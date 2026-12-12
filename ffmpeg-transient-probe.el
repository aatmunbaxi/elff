;;; ffmpeg-transient-probe.el --- Read the streams of an input file  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file runs ffprobe on one input file.  It turns the JSON output
;; into a media structure with one stream structure for each stream.

;;; Code:

(require 'cl-lib)
(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-data)

(cl-defstruct (ffmpeg-transient-media (:copier nil))
  "The data that ffprobe gives for one file.
DURATION is a number of seconds, or nil if ffprobe gives no duration."
  file duration streams)

(cl-defstruct (ffmpeg-transient-stream (:copier nil))
  "The data that ffprobe gives for one stream.
TYPE-INDEX is the zero-based position of the stream among the streams
of the same TYPE."
  index type type-index codec language title width height channel-layout
  bitmap-p)

(defun ffmpeg-transient-probe--number (value)
  "Return VALUE as a number, or nil if VALUE is not a number."
  (cond ((numberp value) value)
        ((and (stringp value) (string-match-p "\\`[0-9.]+\\'" value))
         (string-to-number value))))

(defun ffmpeg-transient-probe-parse (json file)
  "Return the media structure for the ffprobe JSON output of FILE.
JSON is a string."
  (let* ((data (json-parse-string json :object-type 'alist
                                  :null-object nil :false-object nil))
         (counts nil)
         (streams
          (mapcar
           (lambda (s)
             (let* ((type (intern (or (alist-get 'codec_type s) "data")))
                    (n (alist-get type counts 0))
                    (tags (alist-get 'tags s))
                    (codec (alist-get 'codec_name s)))
               (setf (alist-get type counts) (1+ n))
               (make-ffmpeg-transient-stream
                :index (alist-get 'index s)
                :type type
                :type-index n
                :codec codec
                :language (alist-get 'language tags)
                :title (alist-get 'title tags)
                :width (alist-get 'width s)
                :height (alist-get 'height s)
                :channel-layout (alist-get 'channel_layout s)
                :bitmap-p (and (member codec ffmpeg-transient-data-bitmap-subtitle-codecs)
                               t))))
           (alist-get 'streams data))))
    (make-ffmpeg-transient-media
     :file file
     :duration (ffmpeg-transient-probe--number
                (alist-get 'duration (alist-get 'format data)))
     :streams streams)))

(defun ffmpeg-transient-probe--check-json ()
  "Signal a `user-error' if this Emacs cannot read JSON.
Emacs reads JSON with the library libjansson.  Some builds of
Emacs 29.1 do not have this library."
  (unless (and (fboundp 'json-parse-string)
               (or (not (fboundp 'json-available-p))
                   (json-available-p)))
    (user-error "This Emacs cannot read JSON, so it cannot read ffprobe data.  \
Use an Emacs that has libjansson")))

(defun ffmpeg-transient-probe (file)
  "Run ffprobe on FILE and return its media structure.
Signal a `user-error' if ffprobe cannot read FILE, or if this Emacs
cannot read JSON."
  (ffmpeg-transient-probe--check-json)
  (let ((program (ffmpeg-transient--program 'ffmpeg-transient-ffprobe-program)))
    (with-temp-buffer
      (let ((status (call-process program nil (list t nil) nil
                                  "-v" "error" "-show_format" "-show_streams"
                                  "-of" "json" (expand-file-name file))))
        (unless (eql status 0)
          (user-error "The program ffprobe cannot read %s" file))
        (ffmpeg-transient-probe-parse (buffer-string) file)))))

(defun ffmpeg-transient-stream-spec (stream)
  "Return the ffmpeg stream specifier for STREAM, for example \"0:a:0\"."
  (format "0:%s:%d"
          (pcase (ffmpeg-transient-stream-type stream)
            ('video "v") ('audio "a") ('subtitle "s") ('data "d")
            ('attachment "t"))
          (ffmpeg-transient-stream-type-index stream)))

(defun ffmpeg-transient-stream-label (stream)
  "Return a short label for STREAM, for example \"subtitle #2 (spa, subrip)\"."
  (format "%s #%d (%s)"
          (ffmpeg-transient-stream-type stream)
          (1+ (ffmpeg-transient-stream-type-index stream))
          (mapconcat #'identity
                     (delq nil (list (ffmpeg-transient-stream-language stream)
                                     (ffmpeg-transient-stream-codec stream)))
                     ", ")))

(defun ffmpeg-transient-media-summary (media)
  "Return a one-line summary of the streams in MEDIA."
  (let* ((streams (ffmpeg-transient-media-streams media))
         (of-type (lambda (type)
                    (cl-remove-if-not
                     (lambda (s) (eq (ffmpeg-transient-stream-type s) type))
                     streams)))
         (video (car (funcall of-type 'video)))
         (audio (car (funcall of-type 'audio)))
         (subs (funcall of-type 'subtitle)))
    (mapconcat
     #'identity
     (delq nil
           (list
            (when video
              (format "%s %sx%s" (ffmpeg-transient-stream-codec video)
                      (ffmpeg-transient-stream-width video)
                      (ffmpeg-transient-stream-height video)))
            (when audio
              (string-trim-right
               (format "%s %s" (ffmpeg-transient-stream-codec audio)
                       (or (ffmpeg-transient-stream-channel-layout audio) ""))))
            (when subs
              (format "%d %s: %s" (length subs)
                      (if (cdr subs) "subtitles" "subtitle")
                      (mapconcat (lambda (s)
                                   (or (ffmpeg-transient-stream-language s) "und"))
                                 subs ", ")))))
     ", ")))

(provide 'ffmpeg-transient-probe)
;;; ffmpeg-transient-probe.el ends here
