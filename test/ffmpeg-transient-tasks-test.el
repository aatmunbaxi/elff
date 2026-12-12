;;; ffmpeg-transient-tasks-test.el --- Tests for task logic  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how each task makes and changes a command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-tasks)

(defun ffmpeg-transient-tasks-test--media (&optional fixture)
  "Return the media from FIXTURE, or from the movie fixture."
  (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture (or fixture "probe-movie.json")) "/v/m.mkv"))
(defun ffmpeg-transient-tasks-test--out (cmd)
  "Return the first output of CMD."
  (car (ffmpeg-transient-cmd-outputs cmd)))
(defun ffmpeg-transient-tasks-test--in (cmd)
  "Return the first input of CMD."
  (car (ffmpeg-transient-cmd-inputs cmd)))

(ert-deftest ffmpeg-transient-tasks-new-convert ()
  (let ((cmd (ffmpeg-transient-task-new 'convert (ffmpeg-transient-tasks-test--media))))
    (should (equal (ffmpeg-transient-output-file (ffmpeg-transient-tasks-test--out cmd)) "{base}-convert.{ext}"))
    (should (equal (ffmpeg-transient-cmd-global cmd)
                   '(("hide_banner") ("nostats") ("progress" . "pipe:1") ("n"))))))

(ert-deftest ffmpeg-transient-tasks-new-audio-copies ()
  (let* ((cmd (ffmpeg-transient-task-new 'audio (ffmpeg-transient-tasks-test--media)))
         (out (ffmpeg-transient-tasks-test--out cmd)))
    (should (equal (ffmpeg-transient-output-file out) "{base}-audio.m4a"))
    (should (equal (ffmpeg-transient-output-maps out) '("0:a:0")))
    (should (equal (ffmpeg-transient-output-opts out) '(("c:a" . "copy"))))))

(ert-deftest ffmpeg-transient-tasks-new-subtitles ()
  (let ((srt (ffmpeg-transient-tasks-test--out (ffmpeg-transient-task-new 'subtitles (ffmpeg-transient-tasks-test--media))))
        (pgs (ffmpeg-transient-tasks-test--out (ffmpeg-transient-task-new 'subtitles (ffmpeg-transient-tasks-test--media "probe-pgs.json")))))
    (should (equal (ffmpeg-transient-output-file srt) "{base}-subtitles.srt"))
    (should (equal (ffmpeg-transient-output-opts srt) '(("c:s" . "srt"))))
    (should (equal (ffmpeg-transient-output-file pgs) "{base}-subtitles.sup"))
    (should (equal (ffmpeg-transient-output-opts pgs) '(("c:s" . "copy"))))))

(ert-deftest ffmpeg-transient-tasks-new-no-stream ()
  (let ((m (make-ffmpeg-transient-media
            :file "/v/a.mkv"
            :streams (list (make-ffmpeg-transient-stream :type 'video :type-index 0)))))
    (should-error (ffmpeg-transient-task-new 'audio m) :type 'user-error)
    (should-error (ffmpeg-transient-task-new 'subtitles m) :type 'user-error)))

(ert-deftest ffmpeg-transient-tasks-trim-modes ()
  (let ((cmd (ffmpeg-transient-task-new 'trim (ffmpeg-transient-tasks-test--media))))
    (ffmpeg-transient-set-trim cmd "1:30" "2:00" 'fast)
    (should (equal (ffmpeg-transient-input-opts (ffmpeg-transient-tasks-test--in cmd)) '(("ss" . "1:30") ("to" . "2:00"))))
    (should (ffmpeg-transient-opt-has-p (ffmpeg-transient-output-opts (ffmpeg-transient-tasks-test--out cmd)) "c"))
    (ffmpeg-transient-set-trim cmd "1:30" "2:00" 'accurate)
    (should-not (ffmpeg-transient-opt-has-p (ffmpeg-transient-output-opts (ffmpeg-transient-tasks-test--out cmd)) "c"))))

(ert-deftest ffmpeg-transient-tasks-conflicts ()
  (let ((cmd (ffmpeg-transient-task-new 'convert (ffmpeg-transient-tasks-test--media))))
    (ffmpeg-transient-set-scale cmd "-2" "720")
    (should (equal (ffmpeg-transient-output-vfilters (ffmpeg-transient-tasks-test--out cmd))
                   '(("scale" ("w" . "-2") ("h" . "720")))))
    (should-error (ffmpeg-transient-set-trim cmd "10" "20" 'fast) :type 'user-error)
    (should-error (ffmpeg-transient-set-codec cmd 'video "copy") :type 'user-error)
    (ffmpeg-transient-set-scale cmd nil nil)
    (should (null (ffmpeg-transient-output-vfilters (ffmpeg-transient-tasks-test--out cmd))))))

(ert-deftest ffmpeg-transient-tasks-refused-setter-keeps-command ()
  (let ((cmd (ffmpeg-transient-task-new 'convert (ffmpeg-transient-tasks-test--media))))
    (ffmpeg-transient-set-scale cmd "-2" "720")
    (ignore-errors (ffmpeg-transient-set-trim cmd "10" "20" 'fast))
    (ignore-errors (ffmpeg-transient-set-codec cmd 'video "copy"))
    (should (null (ffmpeg-transient-input-opts (ffmpeg-transient-tasks-test--in cmd))))
    (should (null (ffmpeg-transient-output-opts (ffmpeg-transient-tasks-test--out cmd))))
    (ffmpeg-transient-set-scale cmd nil nil)
    (ffmpeg-transient-set-codec cmd 'video "copy")
    (should-error (ffmpeg-transient-set-scale cmd "-2" "720") :type 'user-error)
    (should (null (ffmpeg-transient-output-vfilters (ffmpeg-transient-tasks-test--out cmd))))))

;; Review Focus 4
(ert-deftest ffmpeg-transient-tasks-timestamps ()
  (dolist (ok '("90" "1.5" "500ms" "1:30" "00:01:30.5" "1:02:03"))
    (should (ffmpeg-transient-timestamp-valid-p ok)))
  (dolist (bad '("" "1m30" "abc" "1:3" "-5"))
    (should-not (ffmpeg-transient-timestamp-valid-p bad)))
  (should (= (ffmpeg-transient-timestamp-seconds "1:30") 90.0))
  (should (= (ffmpeg-transient-timestamp-seconds "500ms") 0.5))
  (let ((cmd (ffmpeg-transient-task-new 'trim (ffmpeg-transient-tasks-test--media))))
    (should-error (ffmpeg-transient-set-trim cmd "1m30" nil 'accurate) :type 'user-error)
    (should-error (ffmpeg-transient-set-trim cmd "2:00" "1:00" 'accurate) :type 'user-error)))

(ert-deftest ffmpeg-transient-tasks-overwrite-and-sections ()
  (let ((cmd (ffmpeg-transient-task-new 'convert (ffmpeg-transient-tasks-test--media))))
    (ffmpeg-transient-set-overwrite cmd t)
    (should (ffmpeg-transient-opt-has-p (ffmpeg-transient-cmd-global cmd) "y"))
    (should-not (ffmpeg-transient-opt-has-p (ffmpeg-transient-cmd-global cmd) "n")))
  (should (equal (ffmpeg-transient-task-sections 'trim) '(trim convert scale audio subtitles))))

(ert-deftest ffmpeg-transient-tasks-warnings ()
  (cl-letf (((symbol-function 'ffmpeg-transient-caps-encoder-codec)
             (lambda (n) (cdr (assoc n '(("aac" . "aac") ("libopus" . "opus")))))))
    (let ((cmd (ffmpeg-transient-task-new 'convert (ffmpeg-transient-tasks-test--media))))
      (ffmpeg-transient-set-container cmd "webm")
      (ffmpeg-transient-set-codec cmd 'audio "aac")
      (should (equal (ffmpeg-transient-cmd-warnings cmd) '("The webm format cannot hold aac audio.")))
      (ffmpeg-transient-set-codec cmd 'audio "libopus")
      (should (null (ffmpeg-transient-cmd-warnings cmd))))))

(ert-deftest ffmpeg-transient-tasks-fast-trim-refuses-video-codec ()
  (let ((cmd (ffmpeg-transient-task-new 'trim (ffmpeg-transient-tasks-test--media))))
    (ffmpeg-transient-set-trim cmd "10" "20" 'fast)
    (should-error (ffmpeg-transient-set-codec cmd 'video "libx264") :type 'user-error)
    (should-not (ffmpeg-transient-opt-has-p
                 (ffmpeg-transient-output-opts (ffmpeg-transient-tasks-test--out cmd)) "c:v"))
    (ffmpeg-transient-set-codec cmd 'video "copy")
    (ffmpeg-transient-set-codec cmd 'video nil)
    (ffmpeg-transient-set-trim cmd "10" "20" 'accurate)
    (ffmpeg-transient-set-codec cmd 'video "libx264")
    (should-error (ffmpeg-transient-set-trim cmd "10" "20" 'fast) :type 'user-error)))

(ert-deftest ffmpeg-transient-tasks-warnings-skip-unmapped-types ()
  "A codec for a stream type that the output does not map gets no warning."
  (cl-letf (((symbol-function 'ffmpeg-transient-caps-encoder-codec)
             (lambda (n) (cdr (assoc n '(("libx264" . "h264") ("aac" . "aac")))))))
    (let* ((media (ffmpeg-transient-tasks-test--media))
           (cmd (ffmpeg-transient-task-new 'convert media)))
      (ffmpeg-transient-set-codec cmd 'video "libx264")
      (let ((new (ffmpeg-transient-task-switch cmd media 'audio)))
        ;; The audio task keeps the video codec, but maps only audio.
        (should (equal (ffmpeg-transient-opt-get
                        (ffmpeg-transient-output-opts (ffmpeg-transient-tasks-test--out new))
                        "c:v")
                       "libx264"))
        (should (null (ffmpeg-transient-cmd-warnings new)))))))

;;;; Task switch

(ert-deftest ffmpeg-transient-tasks-switch-keeps-settings ()
  (let* ((media (ffmpeg-transient-tasks-test--media))
         (cmd (ffmpeg-transient-task-new 'trim media)))
    (ffmpeg-transient-set-trim cmd "10" "20" 'accurate)
    (ffmpeg-transient-set-scale cmd "-2" "720")
    (let* ((new (ffmpeg-transient-task-switch cmd media 'audio))
           (out (ffmpeg-transient-tasks-test--out new)))
      (should (eq (ffmpeg-transient-cmd-task new) 'audio))
      (should (equal (ffmpeg-transient-input-opts (ffmpeg-transient-tasks-test--in new))
                     '(("ss" . "10") ("to" . "20"))))
      (should (equal (ffmpeg-transient-output-vfilters out)
                     '(("scale" ("w" . "-2") ("h" . "720")))))
      ;; The output name and the streams were task defaults.
      (should (equal (ffmpeg-transient-output-file out) "{base}-audio.m4a"))
      (should (equal (ffmpeg-transient-output-maps out) '("0:a:0")))
      (should (equal (ffmpeg-transient-opt-get (ffmpeg-transient-output-opts out) "c:a") "copy")))
    ;; The original command does not change.
    (should (eq (ffmpeg-transient-cmd-task cmd) 'trim))
    (should (equal (ffmpeg-transient-output-file (ffmpeg-transient-tasks-test--out cmd))
                   "{base}-trim.{ext}"))))

(ert-deftest ffmpeg-transient-tasks-switch-removes-old-defaults ()
  (let* ((media (ffmpeg-transient-tasks-test--media))
         (new (ffmpeg-transient-task-switch (ffmpeg-transient-task-new 'audio media) media 'convert))
         (out (ffmpeg-transient-tasks-test--out new)))
    (should (equal (ffmpeg-transient-output-file out) "{base}-convert.{ext}"))
    (should (null (ffmpeg-transient-output-maps out)))
    (should (null (ffmpeg-transient-output-opts out)))))

(ert-deftest ffmpeg-transient-tasks-switch-keeps-user-values ()
  (let* ((media (ffmpeg-transient-tasks-test--media))
         (cmd (ffmpeg-transient-task-new 'audio media)))
    (ffmpeg-transient-set-output-pattern cmd "{base}-clip.m4a")
    (ffmpeg-transient-set-streams cmd '("0:a:1"))
    (ffmpeg-transient-set-codec cmd 'audio "aac")
    (let ((out (ffmpeg-transient-tasks-test--out
                (ffmpeg-transient-task-switch cmd media 'convert))))
      (should (equal (ffmpeg-transient-output-file out) "{base}-clip.m4a"))
      (should (equal (ffmpeg-transient-output-maps out) '("0:a:1")))
      (should (equal (ffmpeg-transient-opt-get (ffmpeg-transient-output-opts out) "c:a") "aac")))))

(ert-deftest ffmpeg-transient-tasks-switch-needs-stream ()
  (let ((m (make-ffmpeg-transient-media
            :file "/v/a.mkv"
            :streams (list (make-ffmpeg-transient-stream :type 'video :type-index 0)))))
    (should-error (ffmpeg-transient-task-switch (ffmpeg-transient-task-new 'trim m) m 'audio)
                  :type 'user-error)))

(ert-deftest ffmpeg-transient-tasks-timestamp-ranges ()
  (dolist (bad '("1:75" "90:00" "1:02:75" "0:61:00" "1:60"))
    (should-not (ffmpeg-transient-timestamp-valid-p bad)))
  (dolist (ok '("59:59" "100:59:59" "0:00:00.5" "1:30"))
    (should (ffmpeg-transient-timestamp-valid-p ok))))

(provide 'ffmpeg-transient-tasks-test)
;;; ffmpeg-transient-tasks-test.el ends here
