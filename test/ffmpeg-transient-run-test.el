;;; ffmpeg-transient-run-test.el --- Tests for the runner  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check progress parsing, runs, the queue, and shell runs.

;;; Code:

(require 'ert)
(require 'ffmpeg-transient-run)

(ert-deftest ffmpeg-transient-run-progress ()
  (let ((a (ffmpeg-transient-progress-parse "frame=10\nout_time_us=5000000\nprogress=continue\n")))
    (should (equal (cdr (assoc "out_time_us" a)) "5000000"))
    (should (= (ffmpeg-transient-progress-percent a 10.0) 50))
    (should (= (ffmpeg-transient-progress-percent '(("out_time_ms" . "2500000")) 10.0) 25))
    ;; Review Focus 3
    (should (null (ffmpeg-transient-progress-percent a nil)))
    (should (null (ffmpeg-transient-progress-percent a 0)))
    (should (null (ffmpeg-transient-progress-percent '(("out_time_us" . "N/A")) 10.0)))))

(defun ffmpeg-transient-run-test--wait (pred)
  "Wait until PRED returns non-nil."
  (with-timeout (30 (error "Timed out"))
    (while (not (funcall pred)) (accept-process-output nil 0.1))))

(ert-deftest ffmpeg-transient-run-real-ffmpeg ()
  (skip-unless (executable-find "ffmpeg"))
  (let* ((out (make-temp-file "fft" nil ".mkv")) code)
    (delete-file out)
    (ffmpeg-transient-run (list "ffmpeg" "-hide_banner" "-nostats" "-progress" "pipe:1" "-n"
                                "-f" "lavfi" "-i" "testsrc=d=0.5:s=64x64" out)
                          :label "t" :duration 0.5 :on-finish (lambda (c) (setq code c)))
    (ffmpeg-transient-run-test--wait (lambda () code))
    (should (= code 0))
    (should (file-exists-p out))
    (with-current-buffer "*ffmpeg: t*"
      (should (string-prefix-p "ffmpeg -hide_banner" (buffer-string))))
    (delete-file out)))

(ert-deftest ffmpeg-transient-run-queue-statuses ()
  (skip-unless (executable-find "ffmpeg"))
  (let ((ok (list "ffmpeg" "-hide_banner" "-n" "-f" "lavfi" "-i" "testsrc=d=0.2:s=32x32" "-f" "null" "-"))
        (bad (list "ffmpeg" "-hide_banner" "-i" "/nonexistent/x.mkv" "-f" "null" "-"))
        result)
    (ffmpeg-transient-run-queue (list (list :label "a" :argv ok)
                                      (list :label "b" :skip "This file has no stream 0:s:0.")
                                      (list :label "c" :argv bad))
                                (lambda (s) (setq result s)))
    (ffmpeg-transient-run-test--wait (lambda () result))
    (should (equal result '(done skipped failed)))
    (with-current-buffer "*ffmpeg: c*"
      (should (string-match-p "/nonexistent/x.mkv" (buffer-string))))
    (with-current-buffer "*ffmpeg queue*"
      (should (string-match-p "skipped: This file has no stream" (buffer-string)))
      (should (string-match-p "failed (exit [0-9]+)" (buffer-string))))))

(ert-deftest ffmpeg-transient-run-shell-as-typed ()
  (let (code)
    (ffmpeg-transient-run-shell "echo hello; exit 3" :label "s" :on-finish (lambda (c) (setq code c)))
    (ffmpeg-transient-run-test--wait (lambda () code))
    (should (= code 3))
    (with-current-buffer "*ffmpeg: s*"
      (should (string-match-p "^hello$" (buffer-string))))))

(ert-deftest ffmpeg-transient-run-shell-uses-posix-shell ()
  "A user shell such as fish must not change the text of the command."
  (let ((shell-file-name "/no/such/shell") (shell-command-switch "-x") code)
    (ffmpeg-transient-run-shell "printf '%s\\n' 'a\\\\b'" :label "p"
                                :on-finish (lambda (c) (setq code c)))
    (ffmpeg-transient-run-test--wait (lambda () code))
    (should (= code 0))
    (with-current-buffer "*ffmpeg: p*"
      (should (string-match-p "^a\\\\\\\\b$" (buffer-string))))))

(ert-deftest ffmpeg-transient-run-start-failure-cleans-up ()
  (let ((before (length (process-list))))
    (should-error (ffmpeg-transient-run '("/no/such/program/ffmpeg-transient") :label "x"))
    (should (= (length (process-list)) before))))

(provide 'ffmpeg-transient-run-test)
;;; ffmpeg-transient-run-test.el ends here
