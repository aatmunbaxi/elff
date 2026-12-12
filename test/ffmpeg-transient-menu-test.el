;;; ffmpeg-transient-menu-test.el --- Tests for the menu  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the session, the header, the menu fields, and the
;; actions.  They do not open a transient menu.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ffmpeg-transient-test-helper)
(require 'ffmpeg-transient-menu)

(defmacro ffmpeg-transient-menu-test--stubbed (captured &rest body)
  "Run BODY with probe and run functions stubbed.
Push the arguments of each run into the variable CAPTURED."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'ffmpeg-transient-probe)
              (lambda (f) (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-movie.json") f)))
             ((symbol-function 'ffmpeg-transient-run) (lambda (argv &rest pl) (push (cons argv pl) ,captured) nil))
             ((symbol-function 'ffmpeg-transient-run-queue) (lambda (items &rest _) (push items ,captured) nil)))
     ,@body))

(ert-deftest ffmpeg-transient-menu-run-single ()
  (let (cap (ffmpeg-transient-history nil))
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'convert '("/nonexistent/dir/a.mkv"))))
        (ffmpeg-transient--run-session s)
        (should (equal (car (last (caar cap))) "/nonexistent/dir/a-convert.mkv"))
        (should (= (length ffmpeg-transient-history) 1))))))

(ert-deftest ffmpeg-transient-menu-overwrite-prompt ()
  (let* ((dir (make-temp-file "fft" t)) (in (expand-file-name "a.mkv" dir)) cap
         (ffmpeg-transient-history nil))
    (write-region "" nil (expand-file-name "a-convert.mkv" dir))
    (ffmpeg-transient-menu-test--stubbed cap
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
        (ffmpeg-transient--run-session (ffmpeg-transient-session-new 'convert (list in)))
        (should (member "-y" (caar cap)))
        (should-not (member "-n" (caar cap))))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (should-error (ffmpeg-transient--run-session (ffmpeg-transient-session-new 'convert (list in)))
                      :type 'user-error)))
    (delete-directory dir t)))

(ert-deftest ffmpeg-transient-menu-batch-skips-missing ()
  (let (cap (ffmpeg-transient-history nil))
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'subtitles '("/n/a.mkv" "/n/b.mkv"))))
        (cl-letf (((symbol-function 'ffmpeg-transient-probe)
                   (lambda (f) (if (equal f "/n/b.mkv")
                                   (make-ffmpeg-transient-media :file f :streams nil)
                                 (ffmpeg-transient-probe-parse (ffmpeg-transient-test-read-fixture "probe-movie.json") f)))))
          (ffmpeg-transient--run-session s))
        (let ((items (car cap)))
          (should (plist-get (nth 0 items) :argv))
          (should (plist-get (nth 1 items) :skip)))))))

(ert-deftest ffmpeg-transient-menu-edit-refuses-batch ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (should-error (ffmpeg-transient--edit-session (ffmpeg-transient-session-new 'convert '("/n/a.mkv" "/n/b.mkv")))
                    :type 'user-error))))

(ert-deftest ffmpeg-transient-menu-edit-buffer ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (ffmpeg-transient--edit-session (ffmpeg-transient-session-new 'convert '("/n/a.mkv")))
      (with-current-buffer "*ffmpeg-transient edit*"
        (should (derived-mode-p 'ffmpeg-transient-edit-mode))
        (should (string-match-p "-i /n/a.mkv" (buffer-string)))
        (kill-buffer)))))

(ert-deftest ffmpeg-transient-menu-header ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((h (ffmpeg-transient--header (ffmpeg-transient-session-new 'convert '("/n/a.mkv")))))
        (should (string-match-p "h264 1280x720" h))
        (should (string-match-p "-progress pipe:1" h))))))

(ert-deftest ffmpeg-transient-menu-field-methods ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let* ((s (ffmpeg-transient-session-new 'convert '("/n/a.mkv")))
             (obj (ffmpeg-transient-field
                   :getter (lambda (s) (ffmpeg-transient-output-file
                                        (car (ffmpeg-transient-cmd-outputs (ffmpeg-transient-session-cmd s)))))
                   :setter (lambda (s v) (ffmpeg-transient-set-output-pattern (ffmpeg-transient-session-cmd s) v))
                   :read-fn (lambda (_s) "{base}-new.mp4"))))
        (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
          (transient-infix-set obj (funcall (oref obj read-fn) s))
          (should (string-match-p "{base}-new.mp4" (transient-format-value obj)))
          (should (string-match-p "a-new.mp4" (ffmpeg-transient--header s))))))))

(ert-deftest ffmpeg-transient-menu-field-errors-keep-menu ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let* ((s (ffmpeg-transient-session-new 'convert '("/n/a.mkv")))
             (obj (ffmpeg-transient-field
                   :getter #'ignore
                   :setter (lambda (_s _v) (user-error "Refused"))
                   :read-fn (lambda (_s) (user-error "Bad value")))))
        (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
          (should (eq (ffmpeg-transient--field-read obj) 'ffmpeg-transient--unchanged))
          (should-not (condition-case nil
                          (progn (transient-infix-set obj "x") nil)
                        (user-error t)))
          (should-not (condition-case nil
                          (progn (transient-infix-set obj 'ffmpeg-transient--unchanged) nil)
                        (error t))))))))

(ert-deftest ffmpeg-transient-menu-read-encoder-option ()
  (cl-letf (((symbol-function 'ffmpeg-transient-caps-encoder-options)
             (lambda (_) (ffmpeg-transient-caps-parse-encoder-help
                          (ffmpeg-transient-test-read-fixture "encoder-libx264.txt"))))
            ((symbol-function 'completing-read)
             (lambda (_p coll &rest _)
               (should (equal (funcall (alist-get 'annotation-function (cdr (funcall coll "" nil 'metadata)))
                                       "preset")
                              (concat "  " (propertize "Type: string. Default: medium."
                                                       'face 'completions-annotations))))
               "preset")))
    (should (equal (ffmpeg-transient-read-encoder-option "libx264") "preset"))))

;;;; Sections, entry points, dispatch

(ert-deftest ffmpeg-transient-menu-section-visibility ()
  (let ((s (make-ffmpeg-transient-session :task 'trim)))
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
      (should (ffmpeg-transient--section-visible-p 'trim))
      (should-not (ffmpeg-transient--section-visible-p 'scale))
      (setf (ffmpeg-transient-session-show-all s) t)
      (should (ffmpeg-transient--section-visible-p 'scale))
      (setf (ffmpeg-transient-session-task s) 'convert (ffmpeg-transient-session-show-all s) nil)
      (should (ffmpeg-transient--section-visible-p 'audio)))))

(ert-deftest ffmpeg-transient-menu-section-order ()
  (let ((s (make-ffmpeg-transient-session :task 'trim))
        (specs (list [transient-column (:description "Convert") nil]
                     [transient-column (:description "Scale") nil]
                     [transient-column (:description "Trim") nil]
                     [transient-column (:description "Audio") nil]
                     [transient-column (:description "Subtitles") nil])))
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
      (should (equal (mapcar (lambda (spec) (plist-get (aref spec 1) :description))
                             (ffmpeg-transient--order-sections specs))
                     '("Trim" "Convert" "Scale" "Audio" "Subtitles"))))))

(ert-deftest ffmpeg-transient-menu-context-files-dired ()
  (let* ((dir (make-temp-file "fft" t))
         (a (expand-file-name "a.mkv" dir)) (b (expand-file-name "b.mkv" dir)))
    (write-region "" nil a) (write-region "" nil b)
    (with-current-buffer (dired-noselect dir)
      (dired-goto-file a) (dired-mark 1) (dired-goto-file b) (dired-mark 1)
      (should (equal (ffmpeg-transient--context-files) (list a b)))
      (kill-buffer))
    (delete-directory dir t)))

(ert-deftest ffmpeg-transient-menu-context-files-prompt ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) "/v/a.mkv")))
      (should (equal (ffmpeg-transient--context-files) '("/v/a.mkv"))))))

(ert-deftest ffmpeg-transient-menu-open-history-entry ()
  (let (opened ran)
    (cl-letf (((symbol-function 'ffmpeg-transient-menu-open)
               (lambda (task files &optional cmd) (setq opened (list task files cmd))))
              ((symbol-function 'ffmpeg-transient-run-shell)
               (lambda (s &rest _) (setq ran s)))
              ((symbol-function 'y-or-n-p) (lambda (_) t)))
      (ffmpeg-transient--open-history-entry
       (list :time 0.0 :cmd '(:task trim :inputs ((:file "/v/a.mkv")) :outputs ((:file "/v/a-trim.mkv")))))
      (should (equal (nth 0 opened) 'trim))
      (should (equal (nth 1 opened) '("/v/a.mkv")))
      (should (ffmpeg-transient-cmd-p (nth 2 opened)))
      (ffmpeg-transient--open-history-entry (list :time 0.0 :shell "ffmpeg -version"))
      (should (equal ran "ffmpeg -version")))))

(ert-deftest ffmpeg-transient-menu-preset-task ()
  (should (eq (ffmpeg-transient--preset-task
               (ffmpeg-transient-preset-from-cmd "x" nil (make-ffmpeg-transient-cmd :task 'audio)))
              'audio))
  (should (eq (ffmpeg-transient--preset-task
               (ffmpeg-transient-preset-from-cmd "x" nil (make-ffmpeg-transient-cmd :task nil)))
              'convert)))

(ert-deftest ffmpeg-transient-menu-subtitle-format-extension ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'subtitles '("/n/a.mkv"))))
        (ffmpeg-transient--set-subtitle-format s "ass")
        (should (equal (ffmpeg-transient-output-file (ffmpeg-transient--output s)) "{base}-subtitles.ass"))
        (should (equal (ffmpeg-transient--output-opt s "c:s") "ass"))
        (ffmpeg-transient--set-subtitle-format s "webvtt")
        (should (equal (ffmpeg-transient-output-file (ffmpeg-transient--output s)) "{base}-subtitles.vtt"))))))

(ert-deftest ffmpeg-transient-menu-type-streams-keep-video ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'convert '("/n/a.mkv"))))
        (ffmpeg-transient--set-type-streams s 'audio '("0:a:0"))
        (should (equal (ffmpeg-transient-output-maps (ffmpeg-transient--output s)) '("0:v?" "0:a:0")))
        (ffmpeg-transient--set-type-streams s 'subtitle '("0:s:1"))
        (should (equal (ffmpeg-transient-output-maps (ffmpeg-transient--output s)) '("0:v?" "0:a:0" "0:s:1")))
        (ffmpeg-transient--set-type-streams s 'audio nil)
        (should (equal (ffmpeg-transient-output-maps (ffmpeg-transient--output s)) '("0:v?" "0:s:1")))))))

;;;; Task switch

(ert-deftest ffmpeg-transient-menu-open-task-switches-session ()
  (let (cap opened)
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'trim '("/n/a.mkv" "/n/b.mkv"))))
        (ffmpeg-transient-set-trim (ffmpeg-transient-session-cmd s) "10" "20" 'accurate)
        (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
                  ((symbol-function 'transient-setup)
                   (lambda (name _ _ &rest pl) (setq opened (cons name (plist-get pl :scope))))))
          (ffmpeg-transient--open-task 'audio))
        (should (eq (car opened) 'ffmpeg-transient-menu))
        (let ((new (cdr opened)))
          (should (eq (ffmpeg-transient-session-task new) 'audio))
          (should (equal (ffmpeg-transient-session-files new) '("/n/a.mkv" "/n/b.mkv")))
          (should (equal (ffmpeg-transient-input-opts (ffmpeg-transient--input new))
                         '(("ss" . "10") ("to" . "20")))))))))

(ert-deftest ffmpeg-transient-menu-open-task-error-reopens-old-menu ()
  (let ((s (make-ffmpeg-transient-session
            :task 'trim :files '("/v/a.mkv")
            :media (make-ffmpeg-transient-media
                    :file "/v/a.mkv"
                    :streams (list (make-ffmpeg-transient-stream :type 'video :type-index 0)))))
        opened)
    (setf (ffmpeg-transient-session-cmd s)
          (ffmpeg-transient-task-new 'trim (ffmpeg-transient-session-media s)))
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq opened (cons name (plist-get pl :scope))))))
      (ffmpeg-transient--open-task 'audio))
    (should (eq (car opened) 'ffmpeg-transient-menu))
    (should (eq (cdr opened) s))))

(ert-deftest ffmpeg-transient-menu-open-task-without-session ()
  (let (opened)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) nil))
              ((symbol-function 'ffmpeg-transient--context-files) (lambda () '("/v/a.mkv")))
              ((symbol-function 'ffmpeg-transient-menu-open)
               (lambda (task files &optional _) (setq opened (list task files)))))
      (ffmpeg-transient--open-task 'scale))
    (should (equal opened '(scale ("/v/a.mkv"))))))

(ert-deftest ffmpeg-transient-menu-dispatch-menus-exit-stack ()
  "The suffixes that open a menu must not return to the old menu."
  (require 'ffmpeg-transient)
  (dolist (key '("c" "s" "t" "a" "u" "p" "h"))
    (should (eq (plist-get (cdr (transient-get-suffix 'ffmpeg-transient key)) :transient)
                'transient--do-exit))))

;;;; Preview

(ert-deftest ffmpeg-transient-menu-preview-args ()
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (let ((s (ffmpeg-transient-session-new 'trim '("/n/a.mkv" "/n/b.mkv"))))
        (should (equal (ffmpeg-transient--preview-args s "/usr/bin/mpv")
                       '("/usr/bin/mpv" "--" "/n/a.mkv")))
        (ffmpeg-transient-set-trim (ffmpeg-transient-session-cmd s) "1:30" "100" 'accurate)
        (should (equal (ffmpeg-transient--preview-args s "/usr/bin/mpv")
                       '("/usr/bin/mpv" "--start=90" "--end=100" "--" "/n/a.mkv")))
        (should (equal (ffmpeg-transient--preview-args s "/usr/bin/vlc")
                       '("/usr/bin/vlc" "/n/a.mkv")))))))

(ert-deftest ffmpeg-transient-menu-preview-missing-program ()
  (let ((ffmpeg-transient-preview-program "no-such-player-ffmpeg-transient")
        (s (make-ffmpeg-transient-session :files '("/v/a.mkv"))))
    (should-error (ffmpeg-transient-preview s) :type 'user-error)))

;;;; Review fixes

(ert-deftest ffmpeg-transient-menu-encoder-muxer-by-task ()
  "The audio and subtitle tasks must not limit the encoders to the old muxer."
  (let (cap)
    (ffmpeg-transient-menu-test--stubbed cap
      (should (null (ffmpeg-transient--encoder-muxer
                     (ffmpeg-transient-session-new 'subtitles '("/n/a.mkv")))))
      (should (null (ffmpeg-transient--encoder-muxer
                     (ffmpeg-transient-session-new 'audio '("/n/a.mkv")))))
      (should (equal (ffmpeg-transient--encoder-muxer
                      (ffmpeg-transient-session-new 'convert '("/n/a.mkv")))
                     "matroska")))))

(ert-deftest ffmpeg-transient-menu-audio-codec-field-offers-all ()
  (let (cap seen)
    (ffmpeg-transient-menu-test--stubbed cap
      (cl-letf (((symbol-function 'ffmpeg-transient-read-encoder)
                 (lambda (_type &optional muxer) (setq seen (list muxer)) "aac")))
        (funcall (plist-get (ffmpeg-transient--codec-field 'audio) :read-fn)
                 (ffmpeg-transient-session-new 'audio '("/n/a.mkv")))
        (should (equal seen '(nil)))))))

(ert-deftest ffmpeg-transient-menu-run-error-reopens-menu ()
  (let ((s (make-ffmpeg-transient-session :task 'convert :files '("/v/a.mkv")))
        opened)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'ffmpeg-transient--run-session)
               (lambda (_) (user-error "The output is the same as an input")))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq opened (cons name (plist-get pl :scope))))))
      (ffmpeg-transient--do-run))
    (should (eq (car opened) 'ffmpeg-transient-menu))
    (should (eq (cdr opened) s))))

(ert-deftest ffmpeg-transient-menu-run-success-closes-menu ()
  (let ((s (make-ffmpeg-transient-session :task 'convert :files '("/v/a.mkv")))
        opened ran)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'ffmpeg-transient--run-session) (lambda (_) (setq ran t)))
              ((symbol-function 'transient-setup) (lambda (&rest _) (setq opened t))))
      (ffmpeg-transient--do-run))
    (should ran)
    (should-not opened)))

(ert-deftest ffmpeg-transient-menu-edit-batch-error-reopens-menu ()
  (let ((s (make-ffmpeg-transient-session :task 'convert :files '("/v/a.mkv" "/v/b.mkv")))
        opened)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'transient-setup) (lambda (&rest _) (setq opened t))))
      (ffmpeg-transient--do-edit))
    (should opened)))

(ert-deftest ffmpeg-transient-menu-run-missing-program ()
  (let ((ffmpeg-transient-ffmpeg-program "no-such-ffmpeg-transient")
        (s (make-ffmpeg-transient-session :files '("/v/a.mkv"))))
    (let ((err (should-error (ffmpeg-transient--run-session s) :type 'user-error)))
      (should (string-match-p "ffmpeg-transient-ffmpeg-program" (cadr err))))))

(ert-deftest ffmpeg-transient-menu-run-duration-trim ()
  (let ((cmd (make-ffmpeg-transient-cmd
              :inputs (list (make-ffmpeg-transient-input :file "/v/a.mkv"))))
        (in nil))
    (setq in (car (ffmpeg-transient-cmd-inputs cmd)))
    (should (= (ffmpeg-transient--run-duration cmd 100.0) 100.0))
    (setf (ffmpeg-transient-input-opts in) '(("ss" . "10") ("to" . "20")))
    (should (= (ffmpeg-transient--run-duration cmd 100.0) 10.0))
    (setf (ffmpeg-transient-input-opts in) '(("ss" . "1:30")))
    (should (= (ffmpeg-transient--run-duration cmd 100.0) 10.0))
    (setf (ffmpeg-transient-input-opts in) '(("to" . "20")))
    (should (= (ffmpeg-transient--run-duration cmd nil) 20.0))
    (setf (ffmpeg-transient-input-opts in) '(("ss" . "10")))
    (should (null (ffmpeg-transient--run-duration cmd nil)))
    (setf (ffmpeg-transient-input-opts in) '(("to" . "500")))
    (should (= (ffmpeg-transient--run-duration cmd 100.0) 100.0))))

(ert-deftest ffmpeg-transient-autoloads-defined ()
  (require 'ffmpeg-transient)
  (dolist (f '(ffmpeg-transient ffmpeg-transient-convert ffmpeg-transient-scale ffmpeg-transient-trim
               ffmpeg-transient-extract-audio ffmpeg-transient-extract-subtitles))
    (should (commandp f))))

(provide 'ffmpeg-transient-menu-test)
;;; ffmpeg-transient-menu-test.el ends here
