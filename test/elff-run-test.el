;;; elff-run-test.el --- Tests for the runner  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check progress parsing, runs, the queue, and shell runs.

;;; Code:

(require 'ert)
(require 'elff-run)

(ert-deftest elff-run-progress ()
  (let ((a (elff-progress-parse "frame=10\nout_time_us=5000000\nprogress=continue\n")))
    (should (equal (cdr (assoc "out_time_us" a)) "5000000"))
    (should (= (elff-progress-percent a 10.0) 50))
    (should (= (elff-progress-percent '(("out_time_ms" . "2500000")) 10.0) 25))
    ;; Review Focus 3
    (should (null (elff-progress-percent a nil)))
    (should (null (elff-progress-percent a 0)))
    (should (null (elff-progress-percent '(("out_time_us" . "N/A")) 10.0)))))

(defun elff-run-test--wait (pred)
  "Wait until PRED returns non-nil."
  (with-timeout (30 (error "Timed out"))
    (while (not (funcall pred)) (accept-process-output nil 0.1))))

(ert-deftest elff-run-progress-many-blocks ()
  "Each progress block gives its own percent, and the header shows it."
  (skip-unless (executable-find "sh"))
  (let ((blocks (mapconcat
                 (lambda (us)
                   (format "frame=1\nout_time_us=%d\nout_time_ms=%d\nout_time=x\nspeed=1x\nprogress=continue\n"
                           us us))
                 '(1000000 2000000 3000000) ""))
        percents code)
    (elff-run (list "sh" "-c" (concat "printf '%s' " (shell-quote-argument blocks)))
              :label "blocks" :duration 4.0
              :on-progress (lambda (p) (push p percents))
              :on-finish (lambda (c) (setq code c)))
    (elff-run-test--wait (lambda () code))
    (should (equal (nreverse percents) '(25 50 75)))))

(defun elff-run-test--header-shows (header)
  "Return the text that the mode line shows for the string HEADER.
A \"%%\" shows as \"%\".  Signal an error for any other \"%\", because the
mode line takes it as a format code and changes or drops it."
  (let ((rest (replace-regexp-in-string "%%" "" header)))
    (when (string-search "%" rest)
      (error "The header has a lone %%: %S" header)))
  (replace-regexp-in-string "%%" "%" header t t))

(ert-deftest elff-run-header-shows-percent-sign ()
  "The header shows \"25%\", also if the label has a percent sign.
The header is a mode line format.  A lone \"%\" in it is a format code,
so the text must have \"%%\" for each \"%\"."
  (skip-unless (executable-find "sh"))
  (let* ((block "out_time_us=1000000\nprogress=continue\n")
         (label "100% done.mkv")
         (buffer (format "*ffmpeg: %s*" label))
         shown code)
    (elff-run (list "sh" "-c" (concat "printf '%s' " (shell-quote-argument block)))
              :label label :duration 4.0
              :on-progress (lambda (_p)
                             (with-current-buffer buffer
                               (push (elff-run-test--header-shows header-line-format)
                                     shown)))
              :on-finish (lambda (c) (setq code c)))
    (elff-run-test--wait (lambda () code))
    (should (equal shown '("ffmpeg: 100% done.mkv  25%")))
    (with-current-buffer buffer
      (should (equal (elff-run-test--header-shows header-line-format)
                     "ffmpeg: 100% done.mkv  finished")))))

(ert-deftest elff-run-real-ffmpeg ()
  (skip-unless (executable-find "ffmpeg"))
  (let* ((out (make-temp-file "fft" nil ".mkv")) code)
    (delete-file out)
    (elff-run (list "ffmpeg" "-hide_banner" "-nostats" "-progress" "pipe:1" "-n"
                                "-f" "lavfi" "-i" "testsrc=d=0.5:s=64x64" out)
                          :label "t" :duration 0.5 :on-finish (lambda (c) (setq code c)))
    (elff-run-test--wait (lambda () code))
    (should (= code 0))
    (should (file-exists-p out))
    (with-current-buffer "*ffmpeg: t*"
      (should (string-prefix-p "ffmpeg -hide_banner" (buffer-string))))
    (delete-file out)))

(ert-deftest elff-run-queue-statuses ()
  (skip-unless (executable-find "ffmpeg"))
  (let ((ok (list "ffmpeg" "-hide_banner" "-n" "-f" "lavfi" "-i" "testsrc=d=0.2:s=32x32" "-f" "null" "-"))
        (bad (list "ffmpeg" "-hide_banner" "-i" "/nonexistent/x.mkv" "-f" "null" "-"))
        result)
    (elff-run-queue (list (list :label "a" :argv ok)
                                      (list :label "b" :skip "This file has no stream 0:s:0.")
                                      (list :label "c" :argv bad))
                                (lambda (s) (setq result s)))
    (elff-run-test--wait (lambda () result))
    (should (equal result '(done skipped failed)))
    (with-current-buffer "*ffmpeg: c*"
      (should (string-match-p "/nonexistent/x.mkv" (buffer-string))))
    (with-current-buffer "*ffmpeg queue*"
      (should (string-match-p "skipped: This file has no stream" (buffer-string)))
      (should (string-match-p "failed (exit [0-9]+)" (buffer-string))))))

(ert-deftest elff-run-shell-as-typed ()
  (let (code)
    (elff-run-shell "echo hello; exit 3" :label "s" :on-finish (lambda (c) (setq code c)))
    (elff-run-test--wait (lambda () code))
    (should (= code 3))
    (with-current-buffer "*ffmpeg: s*"
      (should (string-match-p "^hello$" (buffer-string))))))

(ert-deftest elff-run-shell-uses-posix-shell ()
  "A user shell such as fish must not change the text of the command."
  (let ((shell-file-name "/no/such/shell") (shell-command-switch "-x") code)
    (elff-run-shell "printf '%s\\n' 'a\\\\b'" :label "p"
                                :on-finish (lambda (c) (setq code c)))
    (elff-run-test--wait (lambda () code))
    (should (= code 0))
    (with-current-buffer "*ffmpeg: p*"
      (should (string-match-p "^a\\\\\\\\b$" (buffer-string))))))

(ert-deftest elff-run-start-failure-cleans-up ()
  (let ((before (length (process-list))))
    (should-error (elff-run '("/no/such/program/elff") :label "x"))
    (should (= (length (process-list)) before))))

(provide 'elff-run-test)
;;; elff-run-test.el ends here
