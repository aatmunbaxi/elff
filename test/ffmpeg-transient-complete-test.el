;;; ffmpeg-transient-complete-test.el --- Tests for completion  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the completion tables and the read functions.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-complete)

(defmacro ffmpeg-transient-complete-test--with-caps (&rest body)
  "Run BODY with the capability functions stubbed to read fixtures."
  `(cl-letf (((symbol-function 'ffmpeg-transient-caps-encoders)
              (lambda () (ffmpeg-transient-caps-parse-encoders (ffmpeg-transient-test-read-fixture "encoders.txt"))))
             ((symbol-function 'ffmpeg-transient-caps-codecs)
              (lambda () (ffmpeg-transient-caps-parse-codecs (ffmpeg-transient-test-read-fixture "codecs.txt"))))
             ((symbol-function 'ffmpeg-transient-caps-muxers)
              (lambda () (ffmpeg-transient-caps-parse-muxers (ffmpeg-transient-test-read-fixture "muxers.txt"))))
             ((symbol-function 'ffmpeg-transient-caps-encoder-options)
              (lambda (n) (when (equal n "h264_nvenc")
                            (ffmpeg-transient-caps-parse-encoder-help
                             (ffmpeg-transient-test-read-fixture "encoder-h264_nvenc.txt"))))))
     ,@body))

(ert-deftest ffmpeg-transient-complete-encoder-candidates ()
  (ffmpeg-transient-complete-test--with-caps
   (let ((c (ffmpeg-transient-complete--encoder-candidates 'audio "webm")))
     (should (equal (car c) "copy"))
     (should (member "libopus" c))
     (should-not (member "aac" c)))
   (should (member "aac" (ffmpeg-transient-complete--encoder-candidates 'audio "nut")))))

(ert-deftest ffmpeg-transient-complete-metadata ()
  (ffmpeg-transient-complete-test--with-caps
   (let* ((tbl (ffmpeg-transient-complete--encoder-table 'video nil))
          (md (cdr (funcall tbl "" nil 'metadata))))
     (should (eq (alist-get 'category md) 'ffmpeg-encoder))
     (should (string-match-p "Encodes H.264 video with the CPU"
                             (funcall (alist-get 'annotation-function md) "libx264")))
     (should (equal (funcall (alist-get 'group-function md) "h264_nvenc" nil) "NVIDIA GPU"))
     (should (equal (funcall (alist-get 'group-function md) "libx264" nil) "Software"))
     (should (equal (funcall (alist-get 'group-function md) "copy" nil) "Copy")))))

(ert-deftest ffmpeg-transient-complete-option-values ()
  (ffmpeg-transient-complete-test--with-caps
   (should (member "slow" (ffmpeg-transient-complete--option-values "h264_nvenc" "preset")))
   (should (member "veryslow" (ffmpeg-transient-complete--option-values "libx264" "preset")))
   (should (null (ffmpeg-transient-complete--option-values "libx264" "crf")))))

(ert-deftest ffmpeg-transient-complete-read-option-value-free-text ()
  (ffmpeg-transient-complete-test--with-caps
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "20"))
             ((symbol-function 'completing-read) (lambda (&rest _) (error "Not expected"))))
     (should (equal (ffmpeg-transient-read-option-value "libx264" "crf") "20")))))

(ert-deftest ffmpeg-transient-complete-read-streams ()
  (let ((m (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-movie.json") "/v/m.mkv"))
        seen)
    (cl-letf (((symbol-function 'completing-read-multiple)
               (lambda (_p coll &rest _) (setq seen (all-completions "" coll)) '("0:s:1"))))
      (should (equal (ffmpeg-transient-read-streams m '(subtitle) t) '("0:s:1")))
      (should (equal seen '("0:s:0" "0:s:1"))))))

(ert-deftest ffmpeg-transient-complete-read-container-groups ()
  (ffmpeg-transient-complete-test--with-caps
   (let (seen md)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p coll &rest _)
                  (setq seen (all-completions "" coll)
                        md (cdr (funcall coll "" nil 'metadata)))
                  "mp4")))
       (should (equal (ffmpeg-transient-read-container) "mp4"))
       (should (equal (car seen) "mp4"))
       (should (equal (funcall (alist-get 'group-function md) "matroska" nil) "Common"))
       (should (equal (funcall (alist-get 'group-function md) "nut" nil) "Other"))
       (should (member "nut" seen))))))

(provide 'ffmpeg-transient-complete-test)
;;; ffmpeg-transient-complete-test.el ends here
