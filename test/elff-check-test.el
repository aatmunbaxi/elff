;;; elff-check-test.el --- Tests for the dry-run check  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the dry-run check.  Some tests run the real ffmpeg
;; program on a file that ffmpeg makes in a temporary directory.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-check)
(require 'elff-graph)
(require 'elff-apply)
(require 'elff-tasks)
(require 'elff-render)

(ert-deftest elff-check-message ()
  (should (equal (elff-check-message
                  "[fc#-1 @ 0x5abd6b5f2280] Error applying option 'foo' to filter 'crop': Option not found\nError opening output file -.\nError opening output files: Option not found\n" 8)
                 "ffmpeg: Error applying option 'foo' to filter 'crop': Option not found"))
  (should (equal (elff-check-message "" 234) "ffmpeg: exit 234"))
  (should (equal (elff-check-message
                  "Error binding filtergraph inputs/outputs: Invalid argument\n" 234)
                 "ffmpeg: exit 234")))

(ert-deftest elff-check-line ()
  (should (equal (elff-check-line nil) "Filter check: OK."))
  (let ((elff-filter-check-timeout 5))
    (should (equal (elff-check-line 'timeout)
                   "Filter check: no result in 5 seconds.")))
  (should (equal (elff-check-line "ffmpeg: bad")
                 "Filter check failed. ffmpeg: bad")))

(ert-deftest elff-check-argv-shape ()
  (let* ((media (make-elff-media
                 :file "/v/a.mkv"
                 :streams (list (make-elff-stream
                                 :type 'video :type-index 0 :input 0 :codec "h264"))))
         (cmd (elff-cmd-new media)))
    (elff-set-trim cmd "1" "2" 'accurate)
    (elff-set-codec cmd 'video "libx264")
    (setf (elff-output-vfilters (car (elff-cmd-outputs cmd)))
          '(("hflip")))
    (let* ((applied (elff-apply cmd "/v/a.mkv"))
           (before (elff-render applied))
           (argv (elff-check-argv applied)))
      (should (member "-c:v" before))
      (should (equal (cl-subseq argv 1 7)
                     '("-hide_banner" "-nostdin" "-v" "error" "-ss" "1")))
      (should (member "-ss" argv))
      (should (equal (cadr (member "-vf" argv)) "hflip"))
      (should (equal (cadr (member "-t" argv)) "0.1"))
      (should (equal (cadr (member "-f" argv)) "null"))
      (should (equal (car (last argv)) "-"))
      (should-not (member "-c:v" argv))
      (should-not (member "-progress" argv))
      (should-not (member "-n" argv))
      (should (equal (elff-render applied) before)))))

(ert-deftest elff-check-argv-entries ()
  ;; The check keeps maps, chains, tags, and dispositions.  It removes the
  ;; options of the entries.
  (let ((cmd (elff-cmd-from-plist
              '(:inputs ((:file "/v/a.mkv"))
                :outputs ((:file "/o.mkv" :opts (("c:a" . "aac"))
                           :streams ((:source "0:a:0" :opts (("c" . "libopus")))
                                     (:source "0:a:1" :filters (("volume" ("volume" . "2")))
                                      :tags (("language" . "jpn"))
                                      :disposition (default)))))))))
    (should (equal (member "-map" (elff-check-argv cmd))
                   '("-map" "0:a:0" "-map" "0:a:1"
                     "-t" "0.1" "-f" "null" "-c:s" "copy" "-c:d" "copy"
                     "-filter:a:1" "volume=volume=2"
                     "-metadata:s:a:1" "language=jpn"
                     "-disposition:a:1" "default" "-disposition:a:0" "0"
                     "-")))))

(defun elff-check-test--make (dir name audio)
  "Make a short test file NAME in DIR with ffmpeg.
If AUDIO is non-nil, the file has an audio stream.  Return the path."
  (let ((file (expand-file-name name dir)))
    (apply #'call-process "ffmpeg" nil nil nil
           "-v" "error" "-f" "lavfi" "-i" "testsrc=d=1:s=320x240:r=10"
           (append (when audio '("-f" "lavfi" "-i" "sine=d=1"))
                   (list "-c:v" "mpeg4" file)))
    file))

(defun elff-check-test--cmd (file)
  "Return a convert command that is applied to FILE."
  (let ((media (elff-probe file)))
    (elff-apply (elff-cmd-new media)
                file 1 (list media))))

(ert-deftest elff-check-real ()
  (skip-unless (executable-find "ffmpeg"))
  (skip-unless (executable-find "ffprobe"))
  (let* ((dir (make-temp-file "fftcheck" t))
         (elff-check--last nil)
         (av (elff-check-test--make dir "av.mkv" t))
         (v (elff-check-test--make dir "v.mkv" nil)))
    (unwind-protect
        (progn
          (let ((cmd (elff-check-test--cmd av)))
            (setf (elff-output-vfilters
                   (car (elff-cmd-outputs cmd)))
                  '(("crop" ("w" . "100") ("h" . "100"))))
            (should-not (elff-check cmd))
            (setf (elff-output-vfilters
                   (car (elff-cmd-outputs cmd)))
                  '(("crop" ("w" . "100") ("foo" . "3"))))
            (should (string-match-p "Option not found"
                                    (elff-check cmd))))
          ;; A graph that reads an audio stream that the file lacks.
          (let ((cmd (elff-check-test--cmd v)))
            (setf (elff-cmd-graph cmd)
                  (list (make-elff-chain
                         :in '("0:a:0") :out '("a1")
                         :filters '(("volume" ("volume" . "2"))))))
            (elff-test-set-sources cmd '("[a1]"))
            (should (string-match-p "matches no streams"
                                    (elff-check cmd))))
          ;; A drawtext step with special characters in its values.
          (skip-unless (elff-caps-filter "drawtext"))
          (let ((cmd (elff-check-test--cmd av)))
            (setq cmd (elff-graph-add
                       cmd (list (elff-probe av)) "drawtext"
                       '(("text" . "a:b, c's [x];")
                         ("enable" . "between(t,1,2)"))
                       '("0:v:0")))
            (should-not (elff-check cmd))))
      (delete-directory dir t))))

(ert-deftest elff-check-subtitles ()
  (skip-unless (executable-find "ffmpeg"))
  (skip-unless (executable-find "ffprobe"))
  (let* ((dir (make-temp-file "fftcheck" t))
         (elff-check--last nil)
         (srt (expand-file-name "s.srt" dir))
         (file (expand-file-name "s.mkv" dir)))
    (unwind-protect
        (progn
          (with-temp-file srt
            (insert "1\n00:00:00,000 --> 00:00:00,500\nhi\n"))
          (call-process "ffmpeg" nil nil nil "-v" "error" "-f" "lavfi" "-i"
                        "testsrc=d=1:s=320x240:r=10" "-i" srt "-map" "0"
                        "-map" "1" "-c:v" "mpeg4" "-c:s" "srt" file)
          (dolist (maps (quote (("0:v:0" "0:s:0") ("0"))))
            (let ((cmd (elff-check-test--cmd file)))
              (elff-test-set-sources cmd maps)
              (setf (elff-output-vfilters
                     (car (elff-cmd-outputs cmd)))
                    (quote (("crop" ("w" . "100") ("h" . "100")))))
              (setq elff-check--last nil)
              (should-not (elff-check cmd)))))
      (delete-directory dir t))))

(ert-deftest elff-check-missing-program ()
  (let ((elff-check--last nil))
    (cl-letf (((symbol-function (quote elff-check-argv))
               (lambda (_cmd) (list "/nonexistent/ffmpeg-xyz" "-i" "a"))))
      (let ((result (elff-check nil)))
        (should (stringp result))
        (should (string-prefix-p "ffmpeg: " result))))
    (should-not (cl-some (lambda (b)
                           (string-prefix-p " *elff-check"
                                            (buffer-name b)))
                         (buffer-list)))))

(ert-deftest elff-check-timeout ()
  (let ((elff-filter-check-timeout 0.3)
        (elff-check--last nil)
        (start (float-time)))
    (cl-letf (((symbol-function 'elff-check-argv)
               (lambda (_cmd) (list "sh" "-c" "sleep 10"))))
      (should (eq (elff-check nil) 'timeout)))
    (should (< (- (float-time) start) 2))
    (should-not (cl-some (lambda (p)
                           (and (process-live-p p)
                                (string-prefix-p "elff-check"
                                                 (process-name p))))
                         (process-list)))))

(ert-deftest elff-check-timeout-memo ()
  "A timeout result is memoized until the memo is cleared."
  (let ((elff-filter-check-timeout 0.3)
        (elff-check--last nil)
        (runs 0)
        (make-process (symbol-function 'make-process)))
    (cl-letf (((symbol-function 'elff-check-argv)
               (lambda (_cmd) (list "sh" "-c" "sleep 10")))
              ((symbol-function 'make-process)
               (lambda (&rest args) (cl-incf runs) (apply make-process args))))
      (should (eq (elff-check nil) 'timeout))
      (let ((start (float-time)))
        (should (eq (elff-check nil) 'timeout))
        (should (< (- (float-time) start) 0.1)))
      (should (= runs 1))
      (setq elff-check--last nil)
      (should (eq (elff-check nil) 'timeout))
      (should (= runs 2)))))

(provide 'elff-check-test)
;;; elff-check-test.el ends here
