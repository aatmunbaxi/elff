;;; ffmpeg-transient-text-test.el --- Tests for data tables and annotation text  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the annotation text and the container table.

;;; Code:

(require 'ert)
(require 'seq)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-caps)
(require 'ffmpeg-transient-probe)
(require 'ffmpeg-transient-data)
(require 'ffmpeg-transient-text)

(defvar ffmpeg-transient-text-test--codecs
  (ffmpeg-transient-caps-parse-codecs (ffmpeg-transient-test-read-fixture "codecs.txt"))
  "The parsed codec fixture.")

(defvar ffmpeg-transient-text-test--encoders
  (ffmpeg-transient-caps-parse-encoders (ffmpeg-transient-test-read-fixture "encoders.txt"))
  "The parsed encoder fixture.")

(defun ffmpeg-transient-text-test--enc (name)
  "Return the encoder plist for NAME from the fixture."
  (seq-find (lambda (e) (equal (plist-get e :name) name)) ffmpeg-transient-text-test--encoders))

(ert-deftest ffmpeg-transient-text-spec-examples ()
  (let ((c ffmpeg-transient-text-test--codecs))
    (should (equal (ffmpeg-transient-text-encoder (ffmpeg-transient-text-test--enc "libx264") c)
                   "Encodes H.264 video with the CPU. The output loses some quality. Most devices can play it."))
    (should (equal (ffmpeg-transient-text-encoder (ffmpeg-transient-text-test--enc "h264_nvenc") c)
                   "Encodes H.264 video with an NVIDIA GPU. The output loses some quality. This encoder can fail if this computer has no NVIDIA GPU."))
    (should (equal (ffmpeg-transient-text-encoder (ffmpeg-transient-text-test--enc "flac") c)
                   "Encodes FLAC audio with the CPU. The output keeps all of the quality."))
    (should (equal (ffmpeg-transient-text-encoder '(:name "copy") c)
                   "Copies the stream without a change. This is fast and keeps all of the quality."))
    (should (equal (ffmpeg-transient-text-container "mp4")
                   "Holds video, audio, and subtitles. Most devices can play it. It cannot hold SubRip subtitles."))
    (should (equal (ffmpeg-transient-text-container "matroska")
                   "Holds almost all types of video, audio, and subtitles."))
    (should (equal (ffmpeg-transient-text-stream
                    (make-ffmpeg-transient-stream :type 'subtitle :type-index 1 :language "eng" :codec "subrip"))
                   "Subtitle stream 2. Language: English. Format: SubRip text."))
    (should (equal (ffmpeg-transient-text-stream
                    (make-ffmpeg-transient-stream :type 'subtitle :type-index 2 :language "eng"
                                                  :codec "hdmv_pgs_subtitle" :bitmap-p t))
                   "Subtitle stream 3. Language: English. Format: PGS image. You cannot change it to text."))))

(ert-deftest ffmpeg-transient-text-generated-gpu ()
  (let ((s (ffmpeg-transient-text-encoder (ffmpeg-transient-text-test--enc "hevc_vaapi")
                                          ffmpeg-transient-text-test--codecs)))
    (should (string-prefix-p "Encodes H.265 video with a GPU through VA-API." s))
    (should (string-match-p "can fail if this computer has no GPU with VA-API support\\." s))))

(ert-deftest ffmpeg-transient-text-stream-audio-and-und ()
  (should (equal (ffmpeg-transient-text-stream
                  (make-ffmpeg-transient-stream :type 'audio :type-index 0 :language "und"
                                                :codec "aac" :channel-layout "stereo"))
                 "Audio stream 1. Format: AAC, stereo.")))

(ert-deftest ffmpeg-transient-text-all-strings-pass-check ()
  (dolist (e ffmpeg-transient-text-test--encoders)
    (let ((s (ffmpeg-transient-text-encoder e ffmpeg-transient-text-test--codecs)))
      (should (equal (list (plist-get e :name) nil)
                     (list (plist-get e :name) (ffmpeg-transient-text-check s))))))
  (dolist (m (cons "null" (mapcar #'car ffmpeg-transient-data-container-codecs)))
    (should (null (ffmpeg-transient-text-check (ffmpeg-transient-text-container m))))))

(ert-deftest ffmpeg-transient-text-check-catches ()
  (should (ffmpeg-transient-text-check "It works; it is fast."))
  (should (ffmpeg-transient-text-check "A seamless encoder."))
  (should (ffmpeg-transient-text-check
           (concat (mapconcat #'identity (make-list 26 "word") " ") "."))))

(ert-deftest ffmpeg-transient-data-codec-fits ()
  (should (eq (ffmpeg-transient-codec-fits-p "webm" "aac" 'audio) nil))
  (should (eq (ffmpeg-transient-codec-fits-p "webm" "opus" 'audio) t))
  (should (eq (ffmpeg-transient-codec-fits-p "matroska" "dts" 'audio) t))
  (should (eq (ffmpeg-transient-codec-fits-p "nut" "aac" 'audio) 'unknown)))

(provide 'ffmpeg-transient-text-test)
;;; ffmpeg-transient-text-test.el ends here
