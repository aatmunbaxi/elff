;;; elff-text-test.el --- Tests for data tables and annotation text  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the annotation text and the container table.

;;; Code:

(require 'ert)
(require 'seq)
(require 'elff-test-helper)
(require 'elff-caps)
(require 'elff-probe)
(require 'elff-data)
(require 'elff-text)

(defvar elff-text-test--codecs
  (elff-caps-parse-codecs (elff-test-read-fixture "codecs.txt"))
  "The parsed codec fixture.")

(defvar elff-text-test--encoders
  (elff-caps-parse-encoders (elff-test-read-fixture "encoders.txt"))
  "The parsed encoder fixture.")

(defun elff-text-test--enc (name)
  "Return the encoder plist for NAME from the fixture."
  (seq-find (lambda (e) (equal (plist-get e :name) name)) elff-text-test--encoders))

(ert-deftest elff-text-spec-examples ()
  (let ((c elff-text-test--codecs))
    (should (equal (elff-text-encoder (elff-text-test--enc "libx264") c)
                   "Encodes H.264 video with the CPU. The output loses some quality. Most devices can play it."))
    (should (equal (elff-text-encoder (elff-text-test--enc "h264_nvenc") c)
                   "Encodes H.264 video with an NVIDIA GPU. The output loses some quality. This encoder can fail if this computer has no NVIDIA GPU."))
    (should (equal (elff-text-encoder (elff-text-test--enc "flac") c)
                   "Encodes FLAC audio with the CPU. The output keeps all of the quality."))
    (should (equal (elff-text-encoder '(:name "copy") c)
                   "Copies the stream without a change. This is fast and keeps all of the quality."))
    (should (equal (elff-text-container "mp4")
                   "Holds video, audio, and subtitles. Most devices can play it. It cannot hold SubRip subtitles."))
    (should (equal (elff-text-container "matroska")
                   "Holds almost all types of video, audio, and subtitles."))
    (should (equal (elff-text-stream
                    (make-elff-stream :type 'subtitle :type-index 1 :language "eng" :codec "subrip"))
                   "Subtitle stream 2. Language: English. Format: SubRip text."))
    (should (equal (elff-text-stream
                    (make-elff-stream :type 'subtitle :type-index 2 :language "eng"
                                                  :codec "hdmv_pgs_subtitle" :bitmap-p t))
                   "Subtitle stream 3. Language: English. Format: PGS image. You cannot change it to text."))))

(ert-deftest elff-text-generated-gpu ()
  (let ((s (elff-text-encoder (elff-text-test--enc "hevc_vaapi")
                                          elff-text-test--codecs)))
    (should (string-prefix-p "Encodes H.265 video with a GPU through VA-API." s))
    (should (string-match-p "can fail if this computer has no GPU with VA-API support\\." s))))

(ert-deftest elff-text-stream-audio-and-und ()
  (should (equal (elff-text-stream
                  (make-elff-stream :type 'audio :type-index 0 :language "und"
                                                :codec "aac" :channel-layout "stereo"))
                 "Audio stream 1. Format: AAC, stereo.")))

(ert-deftest elff-text-all-strings-pass-check ()
  (dolist (e elff-text-test--encoders)
    (let ((s (elff-text-encoder e elff-text-test--codecs)))
      (should (equal (list (plist-get e :name) nil)
                     (list (plist-get e :name) (elff-text-check s))))))
  (dolist (m (cons "null" (mapcar #'car elff-data-container-codecs)))
    (should (null (elff-text-check (elff-text-container m))))))

(ert-deftest elff-text-check-catches ()
  (should (elff-text-check "It works; it is fast."))
  (should (elff-text-check "A seamless encoder."))
  (should (elff-text-check
           (concat (mapconcat #'identity (make-list 26 "word") " ") "."))))

(ert-deftest elff-data-codec-fits ()
  (should (eq (elff-codec-fits-p "webm" "aac" 'audio) nil))
  (should (eq (elff-codec-fits-p "webm" "opus" 'audio) t))
  (should (eq (elff-codec-fits-p "matroska" "dts" 'audio) t))
  (should (eq (elff-codec-fits-p "nut" "aac" 'audio) 'unknown)))


(ert-deftest elff-text-filter-annotation ()
  (should (equal (elff-text-filter
                  '(:name "amix" :sig "N->A" :description "Audio mixing"))
                 "N->A  Audio mixing."))
  (should (equal (elff-text-filter '(:name "x" :sig "V->V" :description ""))
                 "V->V")))

(ert-deftest elff-text-filter-annotation-all-filters ()
  ;; A filter with an empty description has only its signature.
  (dolist (f (elff-caps-parse-filters
              (elff-test-read-fixture "filters.txt")))
    (let ((s (elff-text-filter f)))
      (should (string-prefix-p (plist-get f :sig) s))
      (if (string-empty-p (plist-get f :description))
          (should (equal s (plist-get f :sig)))
        (should (string-suffix-p "." s))))))

(ert-deftest elff-text-pad-annotation ()
  (should (equal (elff-text-pad
                  '(:label "[v1]" :type video :source filter :text "Output of crop."))
                 "Video.  Output of crop.")))

(provide 'elff-text-test)
;;; elff-text-test.el ends here
