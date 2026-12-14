;;; elff-probe-test.el --- Tests for input probing  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how ffprobe output becomes media data.

;;; Code:

(require 'ert)
(require 'seq)
(require 'elff-test-helper)
(require 'elff-probe)

(ert-deftest elff-probe-parse-movie ()
  (let* ((m (elff-probe-parse (elff-test-read-fixture "probe-movie.json") "/v/movie.mkv"))
         (subs (seq-filter (lambda (s) (eq (elff-stream-type s) 'subtitle))
                           (elff-media-streams m))))
    (should (< (abs (- (elff-media-duration m) 10.0)) 0.1))
    (should (= (length (elff-media-streams m)) 4))
    (should (equal (elff-stream-spec (cadr subs)) "0:s:1"))
    (should (equal (elff-stream-language (cadr subs)) "spa"))
    (should-not (elff-stream-bitmap-p (car subs)))
    (should (equal (elff-stream-label (cadr subs)) "subtitle #2 (spa, subrip)"))
    (should (equal (elff-media-summary m)
                   "h264 1280x720, aac stereo, 2 subtitles: eng, spa"))))

(ert-deftest elff-probe-parse-pgs ()
  (let ((m (elff-probe-parse (elff-test-read-fixture "probe-pgs.json") "/v/m.mkv")))
    (should (elff-stream-bitmap-p
             (seq-find (lambda (s) (eq (elff-stream-type s) 'subtitle))
                       (elff-media-streams m))))))

;; Review Focus 3
(ert-deftest elff-probe-no-duration ()
  (should (null (elff-media-duration
                 (elff-probe-parse (elff-test-read-fixture "probe-noduration.json") "/v/m.mkv")))))

;; Review Focus 5
(ert-deftest elff-probe-missing-ffprobe ()
  (let ((elff-ffprobe-program "elff-no-such-program"))
    (should-error (elff-probe "/tmp/x.mkv") :type 'user-error)))

(ert-deftest elff-probe-unreadable-file ()
  (skip-unless (executable-find elff-ffprobe-program))
  (should-error (elff-probe "/nonexistent/elff.mkv") :type 'user-error))

(ert-deftest elff-probe-no-json-support ()
  "Emacs without native JSON support gives an error that names the cause."
  (cl-letf (((symbol-function 'json-available-p) (lambda () nil)))
    (let ((err (should-error (elff-probe "/tmp/x.mkv")
                             :type 'user-error)))
      (should (string-match-p "JSON" (cadr err)))
      (should (string-match-p "libjansson" (cadr err))))))

(ert-deftest elff-probe-multi-streams ()
  (let* ((m (elff-probe-parse (elff-test-read-fixture "probe-multi.json") "/m.mkv" 1))
         (s (elff-media-streams m)))
    (should (equal (mapcar #'elff-stream-spec s) '("1:v:0" "1:a:0" "1:a:1" "1:s:0" "1:t:0")))
    (should (equal (elff-stream-summary (nth 0 s)) "h264 1280x720 25 fps yuv420p"))
    (should (equal (elff-stream-summary (nth 2 s)) "aac 5.1 44.1 kHz"))
    (should (equal (elff-stream-title (nth 2 s)) "Japanese"))
    (should (equal (elff-stream-summary (nth 3 s)) "subrip"))
    (should (equal (elff-stream-summary (nth 4 s)) "attachment"))))

(ert-deftest elff-probe-stream-details ()
  (let* ((m (elff-probe-parse (elff-test-read-fixture "probe-multi.json") "/m.mkv"))
         (v (car (elff-media-streams m)))
         (a (cadr (elff-media-streams m))))
    (should (= (elff-stream-input v) 0))
    (should (equal (elff-stream-frame-rate v) "25"))
    (should (equal (elff-stream-pix-fmt v) "yuv420p"))
    (should (= (elff-stream-bit-depth v) 8))
    (should (= (elff-stream-sample-rate a) 44100))
    (should-not (elff-stream-cover-p v))))

(ert-deftest elff-probe-frame-rate-text ()
  (should (equal (elff-probe--frame-rate "25/1") "25"))
  (should (equal (elff-probe--frame-rate "24000/1001") "23.98"))
  (should-not (elff-probe--frame-rate "0/0")))

(ert-deftest elff-probe-summary-10-bit ()
  (should (equal (elff-stream-summary
                  (make-elff-stream :type 'video :codec "hevc" :width 1920
                                    :height 1080 :frame-rate "23.98"
                                    :pix-fmt "yuv420p10le" :bit-depth 10))
                 "hevc 1920x1080 23.98 fps yuv420p10le 10-bit")))

(ert-deftest elff-probe-cover-and-format ()
  (let ((c (elff-probe-parse (elff-test-read-fixture "probe-cover.json") "/c.mka")))
    (should (elff-stream-cover-p (cl-find 'video (elff-media-streams c) :key #'elff-stream-type)))
    (should (equal (elff-stream-summary (cl-find 'video (elff-media-streams c) :key #'elff-stream-type))
                   "cover art (mjpeg 600x600)")))
  (should (equal (elff-media-format (elff-probe-parse (elff-test-read-fixture "probe-ffmetadata.json") "/x.txt"))
                 "ffmetadata"))
  (should (equal (elff-media-format (elff-probe-parse (elff-test-read-fixture "probe-image.json") "/x.png"))
                 "png_pipe")))

(provide 'elff-probe-test)
;;; elff-probe-test.el ends here
