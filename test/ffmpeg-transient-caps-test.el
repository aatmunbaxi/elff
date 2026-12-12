;;; ffmpeg-transient-caps-test.el --- Tests for capability discovery  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the parsers for ffmpeg list output and the cache.

;;; Code:

(require 'ert)
(require 'seq)
(require 'cl-lib)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-caps)

(ert-deftest ffmpeg-transient-caps-parse-encoders ()
  (let* ((encs (ffmpeg-transient-caps-parse-encoders (ffmpeg-transient-test-read-fixture "encoders.txt")))
         (find (lambda (n) (seq-find (lambda (e) (equal (plist-get e :name) n)) encs))))
    (should (equal (plist-get (funcall find "libx264") :codec) "h264"))
    (should (eq (plist-get (funcall find "libx264") :type) 'video))
    (should (equal (plist-get (funcall find "aac") :codec) "aac"))
    (should (eq (plist-get (funcall find "srt") :type) 'subtitle))
    (should (equal (plist-get (funcall find "srt") :codec) "subrip"))
    (should-not (funcall find "Encoders:"))))

(ert-deftest ffmpeg-transient-caps-parse-codecs ()
  (let ((codecs (ffmpeg-transient-caps-parse-codecs (ffmpeg-transient-test-read-fixture "codecs.txt"))))
    (should (plist-get (gethash "h264" codecs) :lossy))
    (should (plist-get (gethash "flac" codecs) :lossless))
    (should (eq (plist-get (gethash "subrip" codecs) :type) 'subtitle))))

(ert-deftest ffmpeg-transient-caps-parse-muxers ()
  (let ((names (mapcar (lambda (m) (plist-get m :name))
                       (ffmpeg-transient-caps-parse-muxers (ffmpeg-transient-test-read-fixture "muxers.txt")))))
    (should (member "mp4" names))
    (should (member "matroska" names))
    (should (member "sup" names))))

(ert-deftest ffmpeg-transient-caps-parse-muxer-help ()
  (let ((mp4 (ffmpeg-transient-caps-parse-muxer-help (ffmpeg-transient-test-read-fixture "muxer-mp4.txt")))
        (mkv (ffmpeg-transient-caps-parse-muxer-help (ffmpeg-transient-test-read-fixture "muxer-matroska.txt"))))
    (should (equal (plist-get mp4 :extensions) '("mp4")))
    (should (equal (plist-get mp4 :video) "h264"))
    (should (equal (plist-get mp4 :audio) "aac"))
    (should (equal (plist-get mkv :subtitle) "ass"))))

(ert-deftest ffmpeg-transient-caps-parse-encoder-help ()
  (let* ((nv (ffmpeg-transient-caps-parse-encoder-help (ffmpeg-transient-test-read-fixture "encoder-h264_nvenc.txt")))
         (x  (ffmpeg-transient-caps-parse-encoder-help (ffmpeg-transient-test-read-fixture "encoder-libx264.txt")))
         (opt (lambda (l n) (seq-find (lambda (o) (equal (plist-get o :name) n)) l))))
    (should (equal (plist-get (funcall opt nv "preset") :type) "int"))
    (should (assoc "slow" (plist-get (funcall opt nv "preset") :values)))
    (should (equal (plist-get (funcall opt x "preset") :type) "string"))
    (should (equal (plist-get (funcall opt x "preset") :default) "medium"))
    (should (null (plist-get (funcall opt x "preset") :values)))))

(ert-deftest ffmpeg-transient-caps-cache ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'ffmpeg-transient-caps--run)
               (lambda (&rest args)
                 (cl-incf calls)
                 (if (member "-version" args) "ffmpeg version 9.0.2\n"
                   (ffmpeg-transient-test-read-fixture "encoders.txt"))))
              ((symbol-function 'ffmpeg-transient--program) (lambda (_) "/usr/bin/ffmpeg")))
      (ffmpeg-transient-caps-refresh)
      (ffmpeg-transient-caps-encoders)
      (ffmpeg-transient-caps-encoders)
      (should (= calls 2))
      (ffmpeg-transient-caps-refresh)
      (ffmpeg-transient-caps-encoders)
      (should (= calls 4)))))

;; Review Focus 5
(ert-deftest ffmpeg-transient-caps-missing-ffmpeg ()
  (let ((ffmpeg-transient-ffmpeg-program "ffmpeg-transient-no-such-program"))
    (ffmpeg-transient-caps-refresh)
    (should-error (ffmpeg-transient-caps-encoders) :type 'user-error)))

(provide 'ffmpeg-transient-caps-test)
;;; ffmpeg-transient-caps-test.el ends here
