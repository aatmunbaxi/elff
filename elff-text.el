;;; elff-text.el --- Annotation text for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file holds all of the text that completion shows next to each
;; candidate.  The text follows the rules of ASD-STE100 Simplified
;; Technical English.  It uses short sentences, active voice, simple
;; tenses, and no semicolons.
;;
;; Text comes from two sources.  Curated text covers the common
;; encoders and containers.  Templates make the text for all other
;; candidates from the facts that ffmpeg gives.
;;
;; The function `elff-text-check' finds some breaks of the
;; rules.  The tests run it on every string.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'elff-data)
(require 'elff-probe)

;;;; Names

(defconst elff-text-codec-names
  '(("h264" . "H.264") ("hevc" . "H.265") ("av1" . "AV1") ("vp8" . "VP8")
    ("vp9" . "VP9") ("mpeg4" . "MPEG-4 Part 2") ("prores" . "ProRes")
    ("mjpeg" . "Motion JPEG") ("theora" . "Theora") ("aac" . "AAC")
    ("mp3" . "MP3") ("opus" . "Opus") ("vorbis" . "Vorbis") ("flac" . "FLAC")
    ("alac" . "ALAC") ("ac3" . "AC-3") ("eac3" . "E-AC-3") ("dts" . "DTS")
    ("truehd" . "TrueHD") ("pcm_s16le" . "16-bit PCM")
    ("pcm_s24le" . "24-bit PCM") ("subrip" . "SubRip") ("ass" . "ASS")
    ("ssa" . "SSA") ("webvtt" . "WebVTT") ("mov_text" . "MP4 text"))
  "The names that people use for codecs.")

(defconst elff-text-languages
  '(("eng" . "English") ("spa" . "Spanish") ("fra" . "French")
    ("fre" . "French") ("deu" . "German") ("ger" . "German")
    ("ita" . "Italian") ("por" . "Portuguese") ("rus" . "Russian")
    ("jpn" . "Japanese") ("kor" . "Korean") ("zho" . "Chinese")
    ("chi" . "Chinese") ("ara" . "Arabic") ("hin" . "Hindi"))
  "The names of languages for ISO 639-2 language codes.")

(defconst elff-text-subtitle-formats
  '(("subrip" . "SubRip text") ("ass" . "ASS text") ("webvtt" . "WebVTT text")
    ("mov_text" . "MP4 text") ("hdmv_pgs_subtitle" . "PGS image")
    ("dvd_subtitle" . "DVD image") ("dvb_subtitle" . "DVB image"))
  "The names of subtitle formats.")

(defun elff-text--codec-name (codec)
  "Return the name that people use for CODEC."
  (or (cdr (assoc codec elff-text-codec-names))
      (upcase (or codec "unknown"))))

;;;; Curated text

(defconst elff-text-encoders
  '(("copy" . "Copies the stream without a change. This is fast and keeps all of the quality.")
    ("libx264" . "Encodes H.264 video with the CPU. The output loses some quality. Most devices can play it.")
    ("libx264rgb" . "Encodes H.264 video in RGB color with the CPU. The output loses some quality. Few devices can play it.")
    ("libx265" . "Encodes H.265 video with the CPU. The output loses some quality. The files are smaller than H.264 files of the same quality.")
    ("libsvtav1" . "Encodes AV1 video with the CPU. The output loses some quality. This AV1 encoder is fast and makes small files.")
    ("libaom-av1" . "Encodes AV1 video with the CPU. The output loses some quality. This AV1 encoder is very slow.")
    ("librav1e" . "Encodes AV1 video with the CPU. The output loses some quality. This AV1 encoder is slow.")
    ("libvpx" . "Encodes VP8 video with the CPU. The output loses some quality. Use it for old WebM files.")
    ("libvpx-vp9" . "Encodes VP9 video with the CPU. The output loses some quality. Web browsers can play it.")
    ("mpeg4" . "Encodes MPEG-4 Part 2 video with the CPU. The output loses some quality. Old devices can play it.")
    ("prores_ks" . "Encodes ProRes video with the CPU. The output loses very little quality. Video editors use it. The files are large.")
    ("mjpeg" . "Encodes each frame as a JPEG image with the CPU. The output loses some quality. The files are large.")
    ("aac" . "Encodes AAC audio with the CPU. The output loses some quality. Most devices can play it.")
    ("libfdk_aac" . "Encodes AAC audio with the CPU. The output loses some quality. The sound is better than the sound from the aac encoder.")
    ("libmp3lame" . "Encodes MP3 audio with the CPU. The output loses some quality. Almost all devices can play it.")
    ("libopus" . "Encodes Opus audio with the CPU. The output loses some quality. The sound is good at low bitrates.")
    ("libvorbis" . "Encodes Vorbis audio with the CPU. The output loses some quality. Use it for Ogg and WebM files.")
    ("flac" . "Encodes FLAC audio with the CPU. The output keeps all of the quality.")
    ("alac" . "Encodes ALAC audio with the CPU. The output keeps all of the quality. Apple devices can play it.")
    ("ac3" . "Encodes AC-3 audio with the CPU. The output loses some quality. DVD players and home theaters can play it.")
    ("eac3" . "Encodes E-AC-3 audio with the CPU. The output loses some quality. It is a newer version of AC-3.")
    ("pcm_s16le" . "Writes 16-bit PCM audio with no compression. The output keeps all of the quality. The files are large.")
    ("srt" . "Writes SubRip text subtitles. Most players can show them.")
    ("ass" . "Writes ASS text subtitles. They can keep styles and positions.")
    ("webvtt" . "Writes WebVTT text subtitles. Web browsers can show them.")
    ("mov_text" . "Writes text subtitles for MP4 and MOV files.")
    ("h264_nvenc" . "Encodes H.264 video with an NVIDIA GPU. The output loses some quality. This encoder can fail if this computer has no NVIDIA GPU."))
  "The curated annotation text for encoders.")

(defconst elff-text-containers
  '(("mp4" . "Holds video, audio, and subtitles. Most devices can play it. It cannot hold SubRip subtitles.")
    ("mov" . "Holds video, audio, and subtitles. Apple software and video editors use it.")
    ("matroska" . "Holds almost all types of video, audio, and subtitles.")
    ("webm" . "Holds VP8, VP9, or AV1 video and Opus or Vorbis audio. Web browsers can play it.")
    ("ogg" . "Holds Vorbis, Opus, or FLAC audio, or Theora video.")
    ("ipod" . "Holds AAC or ALAC audio in a .m4a file. Apple devices can play it.")
    ("opus" . "Holds Opus audio only.")
    ("mp3" . "Holds MP3 audio only. Almost all devices can play it.")
    ("flac" . "Holds FLAC audio only. The audio keeps all of the quality.")
    ("srt" . "Holds SubRip text subtitles only.")
    ("ass" . "Holds ASS text subtitles only. The subtitles can keep styles.")
    ("webvtt" . "Holds WebVTT text subtitles only.")
    ("sup" . "Holds PGS image subtitles only.")
    ("null" . "Writes no file. Use it to test a command."))
  "The curated annotation text for containers.")

;;;; Templates

(defun elff-text--gpu (name)
  "Return the GPU plist for the encoder NAME, or nil for a CPU encoder."
  (cdr (cl-find-if (lambda (row) (string-suffix-p (car row) name))
                   elff-data-gpu-suffixes)))

(defun elff-text-encoder (enc codecs)
  "Return the annotation text for the encoder ENC.
ENC is an encoder plist from `elff-caps-parse-encoders'.
CODECS is the hash table from `elff-caps-parse-codecs'."
  (let ((name (plist-get enc :name)))
    (or (cdr (assoc name elff-text-encoders))
        (let* ((type (plist-get enc :type))
               (codec (plist-get enc :codec))
               (info (gethash codec codecs))
               (gpu (elff-text--gpu name))
               (kind (pcase type
                       ('video "video") ('audio "audio") (_ "subtitles"))))
          (string-join
           (delq nil
                 (list
                  (cond (gpu (format "Encodes %s %s with %s."
                                     (elff-text--codec-name codec)
                                     kind (plist-get gpu :with)))
                        ((eq type 'subtitle)
                         (format "Encodes %s subtitles."
                                 (elff-text--codec-name codec)))
                        (t (format "Encodes %s %s with the CPU."
                                   (elff-text--codec-name codec)
                                   kind)))
                  (cond ((plist-get info :lossless)
                         "The output keeps all of the quality.")
                        ((plist-get info :lossy)
                         "The output loses some quality."))
                  (when gpu
                    (format "This encoder can fail if this computer has no %s."
                            (plist-get gpu :needs)))
                  (when (plist-get enc :experimental)
                    "This encoder is not complete. It can make bad output.")))
           " ")))))

(defun elff-text-container (muxer)
  "Return the annotation text for the muxer MUXER."
  (or (cdr (assoc muxer elff-text-containers))
      (format "Writes the %s format." muxer)))

(defun elff-text-stream (stream)
  "Return the annotation text for STREAM."
  (let* ((type (elff-stream-type stream))
         (codec (elff-stream-codec stream))
         (lang (elff-stream-language stream))
         (format
          (pcase type
            ('subtitle (or (cdr (assoc codec elff-text-subtitle-formats))
                           (elff-text--codec-name codec)))
            ('audio (string-join
                     (delq nil (list (elff-text--codec-name codec)
                                     (elff-stream-channel-layout stream)))
                     ", "))
            ('video (if (elff-stream-width stream)
                        (format "%s, %sx%s" (elff-text--codec-name codec)
                                (elff-stream-width stream)
                                (elff-stream-height stream))
                      (elff-text--codec-name codec)))
            (_ (elff-text--codec-name codec)))))
    (string-join
     (delq nil
           (list
            (format "%s stream %d."
                    (capitalize (symbol-name type))
                    (1+ (elff-stream-type-index stream)))
            (when (and lang (not (equal lang "und")))
              (format "Language: %s."
                      (or (cdr (assoc lang elff-text-languages)) lang)))
            (format "Format: %s." format)
            (when (elff-stream-bitmap-p stream)
              "You cannot change it to text.")))
     " ")))

(defun elff-text-option-value (option value)
  "Return the annotation text for VALUE of the encoder option OPTION."
  (format "Sets -%s to %s." option value))

(defun elff-text-filter (filter)
  "Return the annotation text for FILTER.
FILTER is a plist from `elff-caps-filters'.  The text is
the signature of the filter, two spaces, and the description of ffmpeg
with a final period.  If the description is empty, the text is only the
signature."
  (let ((sig (plist-get filter :sig))
        (description (plist-get filter :description)))
    (if (or (null description) (string-empty-p description))
        sig
      (format "%s  %s." sig description))))

(defun elff-text-pad (pad)
  "Return the annotation text for PAD.
PAD is a plist with the keys :type and :text.  The text is the type of
the pad and its source text."
  (format "%s.  %s" (capitalize (symbol-name (plist-get pad :type)))
          (plist-get pad :text)))

;;;; Checker

(defconst elff-text--banned-words
  '("seamless" "robust" "powerful" "effortless" "simply" "just")
  "The words that annotation text must not use.")

(defun elff-text-check (string)
  "Return a list of problems in STRING.
The checker finds semicolons, sentences with more than 25 words, and
words from `elff-text--banned-words'.  An empty list means
that the checker found no problem."
  (let (problems)
    (when (string-search ";" string)
      (push "The text has a semicolon." problems))
    (dolist (sentence (split-string string "\\. " t))
      (let ((n (length (split-string sentence "[ \t\n]+" t))))
        (when (> n 25)
          (push (format "A sentence has %d words: %s" n sentence) problems))))
    (dolist (word elff-text--banned-words)
      (when (string-match-p (concat "\\b" word "\\b") (downcase string))
        (push (format "The text uses the word %s." word) problems)))
    (nreverse problems)))

(provide 'elff-text)
;;; elff-text.el ends here
