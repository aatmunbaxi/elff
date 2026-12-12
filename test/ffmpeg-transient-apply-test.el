;;; ffmpeg-transient-apply-test.el --- Tests for output names and apply  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check output name patterns and how a command applies to
;; one file.

;;; Code:

(require 'ert)
(require 'ffmpeg-transient-apply)

(ert-deftest ffmpeg-transient-apply-expand-name ()
  (should (equal (ffmpeg-transient-expand-name "{base}-720p.{ext}" "/v/My Movie.mkv") "/v/My Movie-720p.mkv"))
  (should (equal (ffmpeg-transient-expand-name "{dir}/out/{base}-{n}.mp4" "/v/a.mkv" 3) "/v/out/a-3.mp4"))
  (should (equal (ffmpeg-transient-expand-name "out/{base}.mp4" "/v/a.mkv") "/v/out/a.mp4")))

(ert-deftest ffmpeg-transient-apply-expand-name-edge-cases ()
  (should (equal (ffmpeg-transient-expand-name "{base}-x.{ext}" "/v/noext") "/v/noext-x.mkv"))
  (should (equal (ffmpeg-transient-expand-name "pipe:1" "/v/a.mkv") "pipe:1")))

(ert-deftest ffmpeg-transient-apply-fills-copy ()
  (let* ((tpl (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}-x.mp4")))))
         (cmd (ffmpeg-transient-apply tpl "/v/a.mkv")))
    (should (equal (ffmpeg-transient-input-file (car (ffmpeg-transient-cmd-inputs cmd))) "/v/a.mkv"))
    (should (equal (ffmpeg-transient-output-file (car (ffmpeg-transient-cmd-outputs cmd))) "/v/a-x.mp4"))
    (should (equal (ffmpeg-transient-output-file (car (ffmpeg-transient-cmd-outputs tpl))) "{base}-x.mp4"))))

(ert-deftest ffmpeg-transient-apply-missing-stream ()
  (let ((tpl (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}.srt" :maps ("0:s:0"))))))
        (m (make-ffmpeg-transient-media :file "/v/a.mkv"
                                        :streams (list (make-ffmpeg-transient-stream :type 'video :type-index 0)))))
    (should-error (ffmpeg-transient-apply tpl "/v/a.mkv" 1 m) :type 'ffmpeg-transient-missing-stream)
    (should-error (ffmpeg-transient-apply tpl "/v/a.mkv" 1 m) :type 'user-error)))

;; Review Focus 2
(ert-deftest ffmpeg-transient-apply-check-outputs ()
  (let ((same (ffmpeg-transient-apply
               (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}.{ext}"))))
               "/v/a.mkv"))
        (a (ffmpeg-transient-apply
            (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "/v/out.mp4"))))
            "/v/a.mkv"))
        (b (ffmpeg-transient-apply
            (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "/v/out.mp4"))))
            "/v/b.mkv"))
        (ok (ffmpeg-transient-apply
             (ffmpeg-transient-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}-x.mp4"))))
             "/v/b.mkv")))
    (should-error (ffmpeg-transient-check-outputs (list same)) :type 'user-error)
    (should-error (ffmpeg-transient-check-outputs (list a b)) :type 'user-error)
    (should-not (ffmpeg-transient-check-outputs (list a ok)))))

(provide 'ffmpeg-transient-apply-test)
;;; ffmpeg-transient-apply-test.el ends here
