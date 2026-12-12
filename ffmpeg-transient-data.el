;;; ffmpeg-transient-data.el --- Fixed data tables for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file holds fixed tables that are not text for people to read.
;; The text for people to read is in `ffmpeg-transient-text'.

;;; Code:

(defconst ffmpeg-transient-data-bitmap-subtitle-codecs
  '("hdmv_pgs_subtitle" "dvd_subtitle" "dvb_subtitle" "xsub")
  "The subtitle codecs that store images, not text.")

(defconst ffmpeg-transient-data-gpu-suffixes
  '(("_nvenc" :group "NVIDIA GPU" :with "an NVIDIA GPU" :needs "NVIDIA GPU")
    ("_amf" :group "AMD GPU" :with "an AMD GPU" :needs "AMD GPU")
    ("_qsv" :group "Intel GPU" :with "an Intel GPU" :needs "Intel GPU")
    ("_vaapi" :group "VA-API GPU" :with "a GPU through VA-API"
     :needs "GPU with VA-API support")
    ("_vulkan" :group "Vulkan GPU" :with "a GPU through Vulkan"
     :needs "GPU with Vulkan support")
    ("_videotoolbox" :group "Apple hardware" :with "Apple hardware"
     :needs "Apple hardware"))
  "The encoder name suffixes that mark a GPU encoder.
Each value is a plist.  The value of :group is the completion group.
The value of :with completes the phrase \"Encodes X with\".  The value
of :needs completes the phrase \"this computer has no\".")

(defconst ffmpeg-transient-data-container-codecs
  '(("mp4" :video ("h264" "hevc" "av1" "mpeg4" "vp9")
     :audio ("aac" "mp3" "ac3" "eac3" "opus" "flac" "alac")
     :subtitle ("mov_text"))
    ("mov" :video ("h264" "hevc" "prores" "mpeg4" "mjpeg")
     :audio ("aac" "alac" "pcm_s16le" "mp3" "ac3")
     :subtitle ("mov_text"))
    ("matroska" :video t :audio t :subtitle t)
    ("webm" :video ("vp8" "vp9" "av1") :audio ("opus" "vorbis")
     :subtitle ("webvtt"))
    ("ogg" :video ("theora") :audio ("vorbis" "opus" "flac") :subtitle nil)
    ("ipod" :video nil :audio ("aac" "alac") :subtitle nil)
    ("opus" :video nil :audio ("opus") :subtitle nil)
    ("mp3" :video nil :audio ("mp3") :subtitle nil)
    ("flac" :video nil :audio ("flac") :subtitle nil)
    ("srt" :video nil :audio nil :subtitle ("subrip"))
    ("ass" :video nil :audio nil :subtitle ("ass" "ssa"))
    ("webvtt" :video nil :audio nil :subtitle ("webvtt"))
    ("sup" :video nil :audio nil :subtitle ("hdmv_pgs_subtitle")))
  "The codecs that each muxer can hold.
Each value is a plist with the keys :video, :audio, and :subtitle.  The
value of a key is a list of codec names, or t for all codecs.")

(defun ffmpeg-transient-codec-fits-p (muxer codec type)
  "Return t if the muxer MUXER can hold CODEC as a stream of TYPE.
Return nil if it cannot.  Return `unknown' if the table
`ffmpeg-transient-data-container-codecs' has no row for MUXER."
  (let ((row (assoc muxer ffmpeg-transient-data-container-codecs)))
    (if (null row)
        'unknown
      (let ((codecs (plist-get (cdr row) (intern (format ":%s" type)))))
        (and (or (eq codecs t) (member codec codecs)) t)))))

(defconst ffmpeg-transient-data-audio-extensions
  '(("aac" . "m4a") ("alac" . "m4a") ("mp3" . "mp3") ("opus" . "opus")
    ("flac" . "flac") ("vorbis" . "ogg"))
  "The file extension for an audio stream that keeps its codec.
A codec that is not in this list uses the extension \"mka\".")

(defconst ffmpeg-transient-data-extension-muxers
  '(("m4a" . "ipod") ("mka" . "matroska") ("mks" . "matroska")
    ("mkv" . "matroska") ("ogg" . "ogg") ("opus" . "opus") ("mp3" . "mp3")
    ("flac" . "flac") ("srt" . "srt") ("ass" . "ass") ("vtt" . "webvtt")
    ("sup" . "sup") ("mp4" . "mp4") ("mov" . "mov") ("webm" . "webm"))
  "The muxer for each file extension.
Some extensions, for example \"mka\", have no muxer with the same name.")

(defconst ffmpeg-transient-data-option-values
  (let ((x26x-presets '("ultrafast" "superfast" "veryfast" "faster" "fast"
                        "medium" "slow" "slower" "veryslow" "placebo")))
    `((("libx264" . "preset") ,@x26x-presets)
      (("libx265" . "preset") ,@x26x-presets)
      (("libx264" . "tune") "film" "animation" "grain" "stillimage"
       "fastdecode" "zerolatency" "psnr" "ssim")
      (("libx265" . "tune") "psnr" "ssim" "grain" "zerolatency" "fastdecode"
       "animation")))
  "The values of encoder options that ffmpeg reports as free text.
Each key is a cons of an encoder name and an option name.")

(provide 'ffmpeg-transient-data)
;;; ffmpeg-transient-data.el ends here
