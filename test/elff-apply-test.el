;;; elff-apply-test.el --- Tests for output names and apply  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check output name patterns and how a command applies to
;; one file.

;;; Code:

(require 'ert)
(require 'elff-apply)

(ert-deftest elff-apply-expand-name ()
  (should (equal (elff-expand-name "{base}-720p.{ext}" "/v/My Movie.mkv") "/v/My Movie-720p.mkv"))
  (should (equal (elff-expand-name "{dir}/out/{base}-{n}.mp4" "/v/a.mkv" 3) "/v/out/a-3.mp4"))
  (should (equal (elff-expand-name "out/{base}.mp4" "/v/a.mkv") "/v/out/a.mp4")))

(ert-deftest elff-apply-expand-name-edge-cases ()
  (should (equal (elff-expand-name "{base}-x.{ext}" "/v/noext") "/v/noext-x.mkv"))
  (should (equal (elff-expand-name "pipe:1" "/v/a.mkv") "pipe:1")))

(ert-deftest elff-apply-fills-copy ()
  (let* ((tpl (elff-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}-x.mp4")))))
         (cmd (elff-apply tpl "/v/a.mkv")))
    (should (equal (elff-input-file (car (elff-cmd-inputs cmd))) "/v/a.mkv"))
    (should (equal (elff-output-file (car (elff-cmd-outputs cmd))) "/v/a-x.mp4"))
    (should (equal (elff-output-file (car (elff-cmd-outputs tpl))) "{base}-x.mp4"))))

(ert-deftest elff-apply-missing-stream ()
  ;; A missing stream of a map is not an error.  The command leaves it out.
  (let* ((tpl (elff-cmd-from-plist
               '(:inputs ((:file nil))
                 :outputs ((:file "{base}.mkv" :streams ((:source "0:v:0") (:source "0:s:0")))))))
         (m (make-elff-media :file "/v/a.mkv"
                             :streams (list (make-elff-stream :type 'video :type-index 0))))
         (cmd (elff-apply tpl "/v/a.mkv" 1 (list m))))
    (should (equal (mapcar (lambda (e) (plist-get e :source)) (elff-cmd-entries cmd))
                   '("0:v:0")))
    ;; Without media, the entries stay as they are.
    (should (equal (length (elff-cmd-entries (elff-apply tpl "/v/a.mkv"))) 2))))

;; Review Focus 2
(ert-deftest elff-apply-check-outputs ()
  (let ((same (elff-apply
               (elff-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}.{ext}"))))
               "/v/a.mkv"))
        (a (elff-apply
            (elff-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "/v/out.mp4"))))
            "/v/a.mkv"))
        (b (elff-apply
            (elff-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "/v/out.mp4"))))
            "/v/b.mkv"))
        (ok (elff-apply
             (elff-cmd-from-plist '(:inputs ((:file nil)) :outputs ((:file "{base}-x.mp4"))))
             "/v/b.mkv")))
    (should-error (elff-check-outputs (list same)) :type 'user-error)
    (should-error (elff-check-outputs (list a b)) :type 'user-error)
    (should-not (elff-check-outputs (list a ok)))))

(provide 'elff-apply-test)
;;; elff-apply-test.el ends here
