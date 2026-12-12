;;; ffmpeg-transient-model-test.el --- Tests for the command model  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the command model and the customization helpers.

;;; Code:

(require 'ert)
(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-model)

(ert-deftest ffmpeg-transient-model-opt-set-keeps-order ()
  (should (equal (ffmpeg-transient-opt-set '(("c:v" . "libx264") ("crf" . "23")) "c:v" "libx265")
                 '(("c:v" . "libx265") ("crf" . "23"))))
  (should (equal (ffmpeg-transient-opt-set '(("c:v" . "libx264")) "crf" "20")
                 '(("c:v" . "libx264") ("crf" . "20")))))

(ert-deftest ffmpeg-transient-model-opt-flags-and-delete ()
  (should (ffmpeg-transient-opt-has-p '(("vn")) "vn"))
  (should-not (ffmpeg-transient-opt-get '(("vn")) "vn"))
  (should (equal (ffmpeg-transient-opt-del '(("a" . "1") ("b")) "a") '(("b")))))

(ert-deftest ffmpeg-transient-model-plist-round-trip ()
  (let ((plist '(:task convert :global (("hide_banner"))
                 :inputs ((:file nil :opts (("ss" . "10")) :extra nil))
                 :graph nil
                 :outputs ((:file "{base}-720p.mp4" :maps ("0:v:0")
                            :opts (("c:v" . "libx264"))
                            :vfilters (("scale" ("w" . "-2") ("h" . "720")))
                            :afilters nil :extra ("-movflags" "+faststart"))))))
    (should (equal (ffmpeg-transient-cmd-to-plist (ffmpeg-transient-cmd-from-plist plist)) plist))))

(ert-deftest ffmpeg-transient-model-from-plist-missing-keys ()
  (let ((cmd (ffmpeg-transient-cmd-from-plist '(:outputs ((:file "x.mp4"))))))
    (should (null (ffmpeg-transient-cmd-inputs cmd)))
    (should (equal (ffmpeg-transient-output-file (car (ffmpeg-transient-cmd-outputs cmd))) "x.mp4"))))

(ert-deftest ffmpeg-transient-model-copy-is-deep ()
  (let* ((a (ffmpeg-transient-cmd-from-plist '(:outputs ((:file "x.mp4" :opts (("crf" . "23")))))))
         (b (ffmpeg-transient-cmd-copy a)))
    (setf (ffmpeg-transient-output-opts (car (ffmpeg-transient-cmd-outputs b))) '(("crf" . "18")))
    (should (equal (ffmpeg-transient-output-opts (car (ffmpeg-transient-cmd-outputs a))) '(("crf" . "23"))))))

(ert-deftest ffmpeg-transient-custom-missing-program ()
  (let ((ffmpeg-transient-ffmpeg-program "ffmpeg-transient-no-such-program"))
    (should-error (ffmpeg-transient--program 'ffmpeg-transient-ffmpeg-program) :type 'user-error)))

(provide 'ffmpeg-transient-model-test)
;;; ffmpeg-transient-model-test.el ends here
