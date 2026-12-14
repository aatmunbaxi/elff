;;; elff-model-test.el --- Tests for the command model  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the command model and the customization helpers.

;;; Code:

(require 'ert)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-apply)
(require 'elff-test-helper)

(ert-deftest elff-model-opt-set-keeps-order ()
  (should (equal (elff-opt-set '(("c:v" . "libx264") ("crf" . "23")) "c:v" "libx265")
                 '(("c:v" . "libx265") ("crf" . "23"))))
  (should (equal (elff-opt-set '(("c:v" . "libx264")) "crf" "20")
                 '(("c:v" . "libx264") ("crf" . "20")))))

(ert-deftest elff-model-opt-flags-and-delete ()
  (should (elff-opt-has-p '(("vn")) "vn"))
  (should-not (elff-opt-get '(("vn")) "vn"))
  (should (equal (elff-opt-del '(("a" . "1") ("b")) "a") '(("b")))))

(ert-deftest elff-model-plist-round-trip ()
  (let ((plist '(:global (("hide_banner"))
                 :inputs ((:file nil :kind main :opts (("ss" . "10")) :extra nil))
                 :graph nil
                 :outputs ((:file "{base}-720p.mp4"
                            :streams ((:source "0:v:0" :drop nil :opts nil :filters nil
                                       :tags nil :disposition nil))
                            :drop-others (audio)
                            :opts (("c:v" . "libx264"))
                            :vfilters (("scale" ("w" . "-2") ("h" . "720")))
                            :afilters nil :tags (("title" . "T")) :strip t
                            :chapters drop :extra ("-movflags" "+faststart"))))))
    (should (equal (elff-cmd-to-plist (elff-cmd-from-plist plist)) plist))))

(ert-deftest elff-model-from-plist-missing-keys ()
  (let ((cmd (elff-cmd-from-plist '(:outputs ((:file "x.mp4"))))))
    (should (null (elff-cmd-inputs cmd)))
    (should (equal (elff-output-file (car (elff-cmd-outputs cmd))) "x.mp4"))))

(ert-deftest elff-model-copy-is-deep ()
  (let* ((a (elff-cmd-from-plist '(:outputs ((:file "x.mp4" :opts (("crf" . "23")))))))
         (b (elff-cmd-copy a)))
    (setf (elff-output-opts (car (elff-cmd-outputs b))) '(("crf" . "18")))
    (should (equal (elff-output-opts (car (elff-cmd-outputs a))) '(("crf" . "23"))))))

(ert-deftest elff-custom-missing-program ()
  (let ((elff-ffmpeg-program "elff-no-such-program"))
    (should-error (elff--program 'elff-ffmpeg-program) :type 'user-error)))

(ert-deftest elff-model-old-maps-drop-others ()
  (let ((all '(video audio subtitle data attachment)))
    (should (equal (elff-output-drop-others
                    (car (elff-cmd-outputs
                          (elff-cmd-from-plist '(:outputs ((:file "a" :maps ("0:v?"))))))))
                   all))
    (should (equal (elff-output-drop-others
                    (car (elff-cmd-outputs
                          (elff-cmd-from-plist '(:outputs ((:file "a" :maps nil)))))))
                   all))
    (should (equal (elff-output-drop-others
                    (car (elff-cmd-outputs
                          (elff-cmd-from-plist '(:outputs ((:file "a")))))))
                   all))
    (should (equal (elff-output-drop-others
                    (car (elff-cmd-outputs
                          (elff-cmd-from-plist
                           '(:outputs ((:file "a" :maps ("0:v?") :streams nil
                                       :drop-others (audio))))))))
                   '(audio)))))

(ert-deftest elff-model-old-empty-maps-keep-first-of-each-type ()
  "An old plist with `:maps nil' renders the first stream of each type."
  (let* ((media (elff-probe-parse (elff-test-read-fixture "probe-multi.json")
                                  "/m.mkv"))
         (cmd (elff-cmd-from-plist
               '(:inputs ((:file "" :kind main))
                 :outputs ((:file "{base}-x.mkv" :maps nil)))))
         (new (elff-apply cmd "/m.mkv" nil (list media))))
    (should (equal (mapcar (lambda (e) (plist-get e :source))
                           (elff-cmd-entries cmd))
                   '("0:v:0?" "0:a:0?" "0:s:0?")))
    (should (equal (elff-test-kept-sources new)
                   '("0:v:0" "0:a:0" "0:s:0")))))

(provide 'elff-model-test)
;;; elff-model-test.el ends here
