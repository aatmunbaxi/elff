;;; ffmpeg-transient-store-test.el --- Tests for presets and history  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how presets and history entries are stored.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ffmpeg-transient-store)
(require 'ffmpeg-transient-complete)

(defun ffmpeg-transient-store-test--cmd ()
  "Return a sample command for the tests."
  (ffmpeg-transient-cmd-from-plist
   '(:inputs ((:file "/v/a.mkv")) :outputs ((:file "{base}-720p.mp4" :opts (("crf" . "23")))))))

(ert-deftest ffmpeg-transient-store-preset-round-trip ()
  (let* ((p (ffmpeg-transient-preset-from-cmd "phone" "Small file" (ffmpeg-transient-store-test--cmd)))
         (c (ffmpeg-transient-preset-to-cmd p)))
    (should (equal (ffmpeg-transient-preset-name p) "phone"))
    (should (null (ffmpeg-transient-input-file (car (ffmpeg-transient-cmd-inputs c)))))
    (should (equal (ffmpeg-transient-output-file (car (ffmpeg-transient-cmd-outputs c))) "{base}-720p.mp4"))))

(ert-deftest ffmpeg-transient-store-file-io ()
  (let* ((dir (make-temp-file "fft" t))
         (file (expand-file-name "sub/presets.eld" dir))
         (p (ffmpeg-transient-preset-from-cmd "phone" nil (ffmpeg-transient-store-test--cmd))))
    (should (null (ffmpeg-transient-presets-read-file file)))
    (ffmpeg-transient-presets-save p file)
    (ffmpeg-transient-presets-save p file)
    (should (equal (ffmpeg-transient-presets-read-file file) (list p)))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-prefix-p ";;; ffmpeg-transient presets." (buffer-string))))
    (with-temp-file file (insert "(oops"))
    (should-error (ffmpeg-transient-presets-read-file file) :type 'user-error)
    (delete-directory dir t)))

(ert-deftest ffmpeg-transient-store-merge-collision ()
  (let* ((p (ffmpeg-transient-preset-from-cmd "phone" nil (ffmpeg-transient-store-test--cmd)))
         (ffmpeg-transient-presets (list p)))
    (cl-letf (((symbol-function 'ffmpeg-transient-presets-read-file) (lambda (&rest _) (list p))))
      (should (equal (mapcar #'car (ffmpeg-transient-presets-all)) '("phone" "phone [file]"))))))

(ert-deftest ffmpeg-transient-store-config-entry-readable ()
  (let ((p (ffmpeg-transient-preset-from-cmd "phone" "d" (ffmpeg-transient-store-test--cmd))))
    (should (equal (car (read-from-string (ffmpeg-transient-preset-config-entry p))) p))))

(ert-deftest ffmpeg-transient-store-history ()
  (let ((ffmpeg-transient-history nil) (ffmpeg-transient-history-length 2))
    (dotimes (i 3) (ffmpeg-transient-history-add (list :time (float i) :shell "ffmpeg -version")))
    (should (= (length ffmpeg-transient-history) 2))
    (should (= (plist-get (car ffmpeg-transient-history) :time) 2.0))
    (should (equal (car (read-from-string (prin1-to-string ffmpeg-transient-history))) ffmpeg-transient-history))))

(ert-deftest ffmpeg-transient-store-read-history ()
  (let ((ffmpeg-transient-history
         (list (list :time 0.0 :shell "ffmpeg -version")
               (list :time 0.0 :cmd (ffmpeg-transient-cmd-to-plist (ffmpeg-transient-store-test--cmd)))))
        seen md)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_p coll &rest _)
                 (setq seen (all-completions "" coll)
                       md (cdr (funcall coll "" nil 'metadata)))
                 "ffmpeg -version")))
      (should (equal (ffmpeg-transient-read-history) (car ffmpeg-transient-history)))
      (should (eq (alist-get 'category md) 'ffmpeg-history))
      (should (equal (cadr seen) "ffmpeg -i /v/a.mkv -crf 23 '{base}-720p.mp4'")))))

(provide 'ffmpeg-transient-store-test)
;;; ffmpeg-transient-store-test.el ends here
