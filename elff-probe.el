;;; elff-probe.el --- Read the streams of an input file  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file runs ffprobe on one input file.  It turns the JSON output
;; into a media structure with one stream structure for each stream.

;;; Code:

(require 'cl-lib)
(require 'elff-custom)
(require 'elff-data)

(cl-defstruct (elff-media (:copier nil))
  "The data that ffprobe gives for one file.
DURATION is a number of seconds, or nil if ffprobe gives no duration.
FORMAT is the ffprobe format name, for example \"matroska,webm\"."
  file duration streams format)

(cl-defstruct (elff-stream (:copier nil))
  "The data that ffprobe gives for one stream.
TYPE-INDEX is the zero-based position of the stream among the streams
of the same TYPE.
INPUT is the number of the input file that holds the stream.
FRAME-RATE is a string such as \"25\" or \"23.98\".
BIT-DEPTH and SAMPLE-RATE are integers, or nil if ffprobe gives none.
COVER-P is non-nil if the stream is an attached picture."
  index type type-index codec language title width height channel-layout
  bitmap-p (input 0) frame-rate pix-fmt bit-depth sample-rate cover-p)

(defun elff-probe--number (value)
  "Return VALUE as a number, or nil if VALUE is not a number."
  (cond ((numberp value) value)
        ((and (stringp value) (string-match-p "\\`[0-9.]+\\'" value))
         (string-to-number value))))

(defun elff-probe--frame-rate (text)
  "Return the frame rate in TEXT as a string, or nil.
TEXT is an ffprobe fraction such as \"25/1\".  Show a whole number
without decimals.  Show other values with two decimals."
  (when (and (stringp text)
             (string-match "\\`\\([0-9]+\\)/\\([0-9]+\\)\\'" text))
    (let ((num (string-to-number (match-string 1 text)))
          (den (string-to-number (match-string 2 text))))
      (when (and (> num 0) (> den 0))
        (if (zerop (% num den))
            (number-to-string (/ num den))
          (format "%.2f" (/ (float num) den)))))))

(defun elff-probe-parse (json file &optional input)
  "Return the media structure for the ffprobe JSON output of FILE.
JSON is a string.  INPUT is the number of the input for each stream.
The default is 0."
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
               (make-elff-stream
                :index (alist-get 'index s)
                :type type
                :type-index n
                :codec codec
                :language (alist-get 'language tags)
                :title (alist-get 'title tags)
                :width (alist-get 'width s)
                :height (alist-get 'height s)
                :channel-layout (alist-get 'channel_layout s)
                :bitmap-p (and (member codec elff-data-bitmap-subtitle-codecs)
                               t)
                :input (or input 0)
                :frame-rate (elff-probe--frame-rate
                             (alist-get 'avg_frame_rate s))
                :pix-fmt (alist-get 'pix_fmt s)
                :bit-depth (let ((n (elff-probe--number
                                     (alist-get 'bits_per_raw_sample s))))
                             (and n (floor n)))
                :sample-rate (let ((n (elff-probe--number
                                       (alist-get 'sample_rate s))))
                               (and n (floor n)))
                :cover-p (eql (alist-get 'attached_pic
                                         (alist-get 'disposition s))
                              1))))
           (alist-get 'streams data))))
    (make-elff-media
     :file file
     :duration (elff-probe--number
                (alist-get 'duration (alist-get 'format data)))
     :streams streams
     :format (alist-get 'format_name (alist-get 'format data)))))

(defun elff-probe--check-json ()
  "Signal a `user-error' if this Emacs cannot read JSON.
Emacs reads JSON with the library libjansson.  Some builds of
Emacs 29.1 do not have this library."
  (unless (and (fboundp 'json-parse-string)
               (or (not (fboundp 'json-available-p))
                   (json-available-p)))
    (user-error "This Emacs cannot read JSON, so it cannot read ffprobe data.  \
Use an Emacs that has libjansson")))

(defun elff-probe (file &optional input)
  "Run ffprobe on FILE and return its media structure.
INPUT is the input number for each stream.  The default is 0.
Signal a `user-error' if ffprobe cannot read FILE, or if this Emacs
cannot read JSON."
  (elff-probe--check-json)
  (let ((program (elff--program 'elff-ffprobe-program)))
    (with-temp-buffer
      (let ((status (call-process program nil (list t nil) nil
                                  "-v" "error" "-show_format" "-show_streams"
                                  "-of" "json" (expand-file-name file))))
        (unless (eql status 0)
          (user-error "The program ffprobe cannot read %s" file))
        (elff-probe-parse (buffer-string) file input)))))

(defun elff-stream-spec (stream)
  "Return the ffmpeg stream specifier for STREAM, for example \"0:a:0\"."
  (format "%d:%s:%d"
          (elff-stream-input stream)
          (pcase (elff-stream-type stream)
            ('video "v") ('audio "a") ('subtitle "s") ('data "d")
            ('attachment "t"))
          (elff-stream-type-index stream)))

(defun elff-probe--join (parts)
  "Return the non-nil strings in PARTS, joined with spaces."
  (mapconcat #'identity (delq nil (copy-sequence parts)) " "))

(defun elff-stream-summary (stream)
  "Return a short description of the format of STREAM.
For example \"h264 1280x720 25 fps yuv420p\".  The description
does not include the language or the title."
  (let ((codec (elff-stream-codec stream))
        (bits (elff-stream-bit-depth stream))
        (rate (elff-stream-sample-rate stream))
        (fps (elff-stream-frame-rate stream))
        (size (and (elff-stream-width stream)
                   (format "%dx%d" (elff-stream-width stream)
                           (elff-stream-height stream)))))
    (elff-probe--join
     (pcase (elff-stream-type stream)
       ('video
        (if (elff-stream-cover-p stream)
            (list (format "cover art (%s)"
                          (elff-probe--join (list codec size))))
          (list codec size (and fps (format "%s fps" fps))
                (elff-stream-pix-fmt stream)
                (and bits (> bits 8) (format "%d-bit" bits)))))
       ('audio
        (list codec (elff-stream-channel-layout stream)
              (and rate (format "%g kHz" (/ rate 1000.0)))))
       ('attachment (list "attachment"))
       (_ (list codec))))))

(defun elff-stream-label (stream)
  "Return a short label for STREAM, for example \"subtitle #2 (spa, subrip)\"."
  (format "%s #%d (%s)"
          (elff-stream-type stream)
          (1+ (elff-stream-type-index stream))
          (mapconcat #'identity
                     (delq nil (list (elff-stream-language stream)
                                     (elff-stream-codec stream)))
                     ", ")))

(defun elff-media-summary (media)
  "Return a one-line summary of the streams in MEDIA."
  (let* ((streams (elff-media-streams media))
         (of-type (lambda (type)
                    (cl-remove-if-not
                     (lambda (s) (eq (elff-stream-type s) type))
                     streams)))
         (video (car (funcall of-type 'video)))
         (audio (car (funcall of-type 'audio)))
         (subs (funcall of-type 'subtitle)))
    (mapconcat
     #'identity
     (delq nil
           (list
            (when video
              (format "%s %sx%s" (elff-stream-codec video)
                      (elff-stream-width video)
                      (elff-stream-height video)))
            (when audio
              (string-trim-right
               (format "%s %s" (elff-stream-codec audio)
                       (or (elff-stream-channel-layout audio) ""))))
            (when subs
              (format "%d %s: %s" (length subs)
                      (if (cdr subs) "subtitles" "subtitle")
                      (mapconcat (lambda (s)
                                   (or (elff-stream-language s) "und"))
                                 subs ", ")))))
     ", ")))

(provide 'elff-probe)
;;; elff-probe.el ends here
