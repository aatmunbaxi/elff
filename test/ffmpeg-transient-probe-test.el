;;; ffmpeg-transient-probe-test.el --- Tests for input probing  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how ffprobe output becomes media data.

;;; Code:

(require 'ert)
(require 'seq)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-probe)

(ert-deftest ffmpeg-transient-probe-parse-movie ()
  (let* ((m (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-movie.json") "/v/movie.mkv"))
         (subs (seq-filter (lambda (s) (eq (ffmpeg-transient-stream-type s) 'subtitle))
                           (ffmpeg-transient-media-streams m))))
    (should (< (abs (- (ffmpeg-transient-media-duration m) 10.0)) 0.1))
    (should (= (length (ffmpeg-transient-media-streams m)) 4))
    (should (equal (ffmpeg-transient-stream-spec (cadr subs)) "0:s:1"))
    (should (equal (ffmpeg-transient-stream-language (cadr subs)) "spa"))
    (should-not (ffmpeg-transient-stream-bitmap-p (car subs)))
    (should (equal (ffmpeg-transient-stream-label (cadr subs)) "subtitle #2 (spa, subrip)"))
    (should (equal (ffmpeg-transient-media-summary m)
                   "h264 1280x720, aac stereo, 2 subtitles: eng, spa"))))

(ert-deftest ffmpeg-transient-probe-parse-pgs ()
  (let ((m (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-pgs.json") "/v/m.mkv")))
    (should (ffmpeg-transient-stream-bitmap-p
             (seq-find (lambda (s) (eq (ffmpeg-transient-stream-type s) 'subtitle))
                       (ffmpeg-transient-media-streams m))))))

;; Review Focus 3
(ert-deftest ffmpeg-transient-probe-no-duration ()
  (should (null (ffmpeg-transient-media-duration
                 (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-noduration.json") "/v/m.mkv")))))

;; Review Focus 5
(ert-deftest ffmpeg-transient-probe-missing-ffprobe ()
  (let ((ffmpeg-transient-ffprobe-program "ffmpeg-transient-no-such-program"))
    (should-error (ffmpeg-transient-probe "/tmp/x.mkv") :type 'user-error)))

(ert-deftest ffmpeg-transient-probe-unreadable-file ()
  (skip-unless (executable-find ffmpeg-transient-ffprobe-program))
  (should-error (ffmpeg-transient-probe "/nonexistent/ffmpeg-transient.mkv") :type 'user-error))

(ert-deftest ffmpeg-transient-probe-no-json-support ()
  "Emacs without native JSON support gives an error that names the cause."
  (cl-letf (((symbol-function 'json-available-p) (lambda () nil)))
    (let ((err (should-error (ffmpeg-transient-probe "/tmp/x.mkv")
                             :type 'user-error)))
      (should (string-match-p "JSON" (cadr err)))
      (should (string-match-p "libjansson" (cadr err))))))

(provide 'ffmpeg-transient-probe-test)
;;; ffmpeg-transient-probe-test.el ends here
