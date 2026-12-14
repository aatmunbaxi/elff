;;; elff-store-test.el --- Tests for presets and history  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check how presets and history entries are stored.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-store)
(require 'elff-apply)
(require 'elff-complete)
(require (quote elff-test-helper))

(defun elff-store-test--cmd ()
  "Return a sample command for the tests."
  (elff-cmd-from-plist
   '(:inputs ((:file "/v/a.mkv")) :outputs ((:file "{base}-720p.mp4" :opts (("crf" . "23")))))))

(ert-deftest elff-store-preset-round-trip ()
  (let* ((p (elff-preset-from-cmd "phone" "Small file" (elff-store-test--cmd)))
         (c (elff-preset-to-cmd p)))
    (should (equal (elff-preset-name p) "phone"))
    (should (null (elff-input-file (car (elff-cmd-inputs c)))))
    (should (equal (elff-output-file (car (elff-cmd-outputs c))) "{base}-720p.mp4"))))

(ert-deftest elff-store-preset-keeps-outside-inputs ()
  "A preset drops the main input file but keeps each outside input."
  (let* ((cmd (elff-cmd-from-plist
               '(:inputs ((:file "/n/a.mkv" :opts (("ss" . "10")))
                          (:file "{base}.commentary.m4a" :kind media
                           :opts (("itsoffset" . "0.5")))
                          (:file "/n/chapters.txt" :kind metadata))
                 :outputs ((:file "{base}-out.mkv")))))
         (c (elff-preset-to-cmd (elff-preset-from-cmd "dub" nil cmd)))
         (ins (elff-cmd-inputs c)))
    (should (= (length ins) 3))
    (should (null (elff-input-file (nth 0 ins))))
    (should (eq (elff-input-kind (nth 0 ins)) 'main))
    (should (equal (elff-input-opts (nth 0 ins)) '(("ss" . "10"))))
    (should (equal (elff-input-file (nth 1 ins)) "{base}.commentary.m4a"))
    (should (eq (elff-input-kind (nth 1 ins)) 'media))
    (should (equal (elff-input-opts (nth 1 ins)) '(("itsoffset" . "0.5"))))
    (should (equal (elff-input-file (nth 2 ins)) "/n/chapters.txt"))
    (should (eq (elff-input-kind (nth 2 ins)) 'metadata))
    ;; Applied to a new file, the pattern gives that file its own input.
    (should (equal (elff-input-file (nth 1 (elff-cmd-inputs (elff-apply c "/m/b.mkv"))))
                   "/m/b.commentary.m4a"))))

(ert-deftest elff-store-file-io ()
  (let* ((dir (make-temp-file "fft" t))
         (file (expand-file-name "sub/presets.eld" dir))
         (p (elff-preset-from-cmd "phone" nil (elff-store-test--cmd))))
    (should (null (elff-presets-read-file file)))
    (elff-presets-save p file)
    (elff-presets-save p file)
    (should (equal (elff-presets-read-file file) (list p)))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-prefix-p ";;; elff presets." (buffer-string))))
    (with-temp-file file (insert "(oops"))
    (should-error (elff-presets-read-file file) :type 'user-error)
    (delete-directory dir t)))

(ert-deftest elff-store-merge-collision ()
  (let* ((p (elff-preset-from-cmd "phone" nil (elff-store-test--cmd)))
         (elff-presets (list p)))
    (cl-letf (((symbol-function 'elff-presets-read-file) (lambda (&rest _) (list p))))
      (should (equal (mapcar #'car (elff-presets-all)) '("phone" "phone [file]"))))))

(ert-deftest elff-store-config-entry-readable ()
  (let ((p (elff-preset-from-cmd "phone" "d" (elff-store-test--cmd))))
    (should (equal (car (read-from-string (elff-preset-config-entry p))) p))))

(ert-deftest elff-store-history ()
  (let ((elff-history nil) (elff-history-length 2))
    (dotimes (i 3) (elff-history-add (list :time (float i) :shell "ffmpeg -version")))
    (should (= (length elff-history) 2))
    (should (= (plist-get (car elff-history) :time) 2.0))
    (should (equal (car (read-from-string (prin1-to-string elff-history))) elff-history))))

(ert-deftest elff-store-read-history ()
  (let ((elff-history
         (list (list :time 0.0 :shell "ffmpeg -version")
               (list :time 0.0 :cmd (elff-cmd-to-plist (elff-store-test--cmd)))))
        seen md)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_p coll &rest _)
                 (setq seen (all-completions "" coll)
                       md (cdr (funcall coll "" nil 'metadata)))
                 "ffmpeg -version")))
      (should (equal (elff-read-history) (car elff-history)))
      (should (eq (alist-get 'category md) 'ffmpeg-history))
      (should (equal (cadr seen) "ffmpeg -i /v/a.mkv -map '0:v:0?' -map '0:a:0?' -map '0:s:0?' -crf 23 '{base}-720p.mp4'")))))

;;;; Built-in presets and the old preset file

(require 'elff-render)
(require 'elff-apply)

(defun elff-store-test--media (&optional fixture)
  "Return the media from FIXTURE, or from the multi-stream fixture."
  (elff-probe-parse (elff-test-read-fixture (or fixture "probe-multi.json"))
                    "/d/m.mkv"))

(defun elff-store-test--maps (argv)
  "Return the values that follow \"-map\" in ARGV."
  (cl-loop for (a b) on argv when (equal a "-map") collect b))

(ert-deftest elff-store-old-preset-renders-same ()
  (let* ((presets (with-temp-buffer
                    (insert-file-contents (elff-test-fixture "preset-old.eld"))
                    (read (current-buffer))))
         (cmd (elff-preset-to-cmd (car presets)))
         (argv (elff-render (elff-apply cmd "/d/a.flac" 1))))
    (should (equal (member "-i" argv)
                   '("-i" "/d/a.flac" "-map" "0:v?" "-map" "0:a:0"
                     "-c:a" "libopus" "/d/a.opus")))))

(ert-deftest elff-store-old-preset-with-media-keeps-maps ()
  (let* ((media (elff-store-test--media))
         (cmd (elff-preset-to-cmd
               (car (with-temp-buffer
                      (insert-file-contents (elff-test-fixture "preset-old.eld"))
                      (read (current-buffer))))))
         (argv (cl-letf (((symbol-function 'elff-caps-muxer)
                          (lambda (_name)
                            (elff-caps-parse-muxer-help
                             (elff-test-read-fixture "muxer-opus.txt")))))
                 (elff-render (elff-apply cmd "/d/a.flac" 1 (list media))))))
    ;; The opus muxer has no default video encoder.  The output drops the video.
    (should (equal (elff-store-test--maps argv) '("0:a:0")))
    (should (equal (cl-loop for (a b) on argv when (equal a "-c:a") collect b)
                   '("libopus")))))

(ert-deftest elff-store-extract-audio-preset ()
  (let* ((cmd (elff-preset-extract-audio (elff-store-test--media)))
         (out (car (elff-cmd-outputs cmd)))
         (argv (elff-render (elff-apply cmd "/d/m.mkv" 1 (list (elff-store-test--media))))))
    (should (equal (elff-output-file out) "{base}-audio.m4a"))
    (should (equal (elff-store-test--maps argv) '("0:a:0")))
    (should (equal (cl-loop for (a b) on argv when (equal a "-c:a") collect b)
                   '("copy")))
    (should (equal (car (last argv)) "/d/m-audio.m4a"))))

(ert-deftest elff-store-extract-subtitles-preset ()
  (let* ((cmd (elff-preset-extract-subtitles (elff-store-test--media)))
         (out (car (elff-cmd-outputs cmd)))
         (argv (elff-render (elff-apply cmd "/d/m.mkv" 1 (list (elff-store-test--media))))))
    (should (equal (elff-output-file out) "{base}-subtitles.srt"))
    (should (equal (elff-store-test--maps argv) '("0:s:0")))
    (should (equal (cl-loop for (a b) on argv when (equal a "-c:s") collect b)
                   '("srt")))
    (should (equal (elff-opt-get (elff-output-opts out) "c:s") "srt")))
  (let ((out (car (elff-cmd-outputs
                   (elff-preset-extract-subtitles
                    (elff-store-test--media "probe-pgs.json"))))))
    (should (equal (elff-output-file out) "{base}-subtitles.sup"))
    (should (equal (elff-output-opts out) '(("c:s" . "copy"))))))

(ert-deftest elff-store-extract-preset-no-stream ()
  (let ((m (make-elff-media
            :file "/v/a.mkv"
            :streams (list (make-elff-stream :type 'video :type-index 0 :input 0)))))
    (should-error (elff-preset-extract-audio m) :type 'user-error)
    (should-error (elff-preset-extract-subtitles m) :type 'user-error)))

(ert-deftest elff-store-preset-has-no-task ()
  (let ((p (elff-preset-from-cmd "x" nil (make-elff-cmd))))
    (should-not (plist-member (cdr p) :task))))

(provide 'elff-store-test)
;;; elff-store-test.el ends here
