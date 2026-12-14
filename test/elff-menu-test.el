;;; elff-menu-test.el --- Tests for the menu  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests check the session, the header, the menu fields, and the
;; actions.  They do not open a transient menu.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elff-test-helper)
(require 'elff-menu)

(defmacro elff-menu-test--stubbed (captured &rest body)
  "Run BODY with probe and run functions stubbed.
Push the arguments of each run into the variable CAPTURED."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'elff-probe)
              (lambda (f) (elff-probe-parse (elff-test-read-fixture "probe-movie.json") f)))
             ((symbol-function 'elff-run) (lambda (argv &rest pl) (push (cons argv pl) ,captured) nil))
             ((symbol-function 'elff-run-queue) (lambda (items &rest _) (push items ,captured) nil)))
     ,@body))

(ert-deftest elff-menu-run-single ()
  (let (cap (elff-history nil))
    (elff-menu-test--stubbed cap
      (let ((s (elff-session-new '("/nonexistent/dir/a.mkv"))))
        (elff--run-session s)
        (should (equal (car (last (caar cap))) "/nonexistent/dir/a-convert.mkv"))
        (should (= (length elff-history) 1))))))

(ert-deftest elff-menu-overwrite-prompt ()
  (let* ((dir (make-temp-file "fft" t)) (in (expand-file-name "a.mkv" dir)) cap
         (elff-history nil))
    (write-region "" nil (expand-file-name "a-convert.mkv" dir))
    (elff-menu-test--stubbed cap
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
        (elff--run-session (elff-session-new (list in)))
        (should (member "-y" (caar cap)))
        (should-not (member "-n" (caar cap))))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (should-error (elff--run-session (elff-session-new (list in)))
                      :type 'user-error)))
    (delete-directory dir t)))

(ert-deftest elff-menu-batch-skips-missing ()
  (let (cap (elff-history nil))
    (elff-menu-test--stubbed cap
      (let ((s (elff-session-new '("/n/a.mkv" "/n/b.mkv")
                                (elff-preset-extract-subtitles
                                 (elff-menu-test--media)))))
        (cl-letf (((symbol-function 'elff-probe)
                   (lambda (f) (if (equal f "/n/b.mkv")
                                   (make-elff-media :file f :streams nil)
                                 (elff-probe-parse (elff-test-read-fixture "probe-movie.json") f)))))
          (elff--run-session s))
        (let ((items (car cap)))
          (should (plist-get (nth 0 items) :argv))
          (should (plist-get (nth 1 items) :skip)))))))

(ert-deftest elff-menu-display-command-wraps ()
  (let ((argv (append '("ffmpeg") (make-list 30 "-hide_banner") '("out.mp4"))))
    (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 41)))
      (let ((elff-wrap-command t))
        (let ((text (elff--display-command argv)))
          (should (string-match-p "\\\\\n" text))
          (dolist (line (split-string text "\n"))
            (should (<= (length line) 40)))
          (should (equal (split-string-shell-command
                          (replace-regexp-in-string " \\\\\n *" " " text))
                         argv))))
      (let ((elff-wrap-command nil))
        (should (equal (elff--display-command argv)
                       (elff-render-display argv)))))))

(ert-deftest elff-menu-edit-refuses-batch ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (should-error (elff--edit-session (elff-session-new '("/n/a.mkv" "/n/b.mkv")))
                    :type 'user-error))))

(ert-deftest elff-menu-edit-buffer ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (elff--edit-session (elff-session-new '("/n/a.mkv")))
      (with-current-buffer "*elff edit*"
        (should (derived-mode-p 'elff-edit-mode))
        (should (string-match-p "-i /n/a.mkv" (buffer-string)))
        (kill-buffer)))))

(ert-deftest elff-menu-header ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (let ((h (elff--header (elff-session-new '("/n/a.mkv")))))
        (should (string-match-p "h264 1280x720" h))
        (should (string-match-p "-progress pipe:1" h))))))

(ert-deftest elff-menu-field-methods ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (let* ((s (elff-session-new '("/n/a.mkv")))
             (obj (elff-field
                   :getter (lambda (s) (elff-output-file
                                        (car (elff-cmd-outputs (elff-session-cmd s)))))
                   :setter (lambda (s v) (elff-set-output-pattern (elff-session-cmd s) v))
                   :read-fn (lambda (_s) "{base}-new.mp4"))))
        (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
          (transient-infix-set obj (funcall (oref obj read-fn) s))
          (should (string-match-p "{base}-new.mp4" (transient-format-value obj)))
          (should (string-match-p "a-new.mp4" (elff--header s))))))))

(ert-deftest elff-menu-field-errors-keep-menu ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (let* ((s (elff-session-new '("/n/a.mkv")))
             (obj (elff-field
                   :getter #'ignore
                   :setter (lambda (_s _v) (user-error "Refused"))
                   :read-fn (lambda (_s) (user-error "Bad value")))))
        (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s)))
          (should (eq (elff--field-read obj) 'elff--unchanged))
          (should-not (condition-case nil
                          (progn (transient-infix-set obj "x") nil)
                        (user-error t)))
          (should-not (condition-case nil
                          (progn (transient-infix-set obj 'elff--unchanged) nil)
                        (error t))))))))

(ert-deftest elff-menu-read-encoder-option ()
  (cl-letf (((symbol-function 'elff-caps-encoder-options)
             (lambda (_) (elff-caps-parse-encoder-help
                          (elff-test-read-fixture "encoder-libx264.txt"))))
            ((symbol-function 'completing-read)
             (lambda (_p coll &rest _)
               (should (equal (funcall (alist-get 'annotation-function (cdr (funcall coll "" nil 'metadata)))
                                       "preset")
                              (concat "  " (propertize "Type: string. Default: medium."
                                                       'face 'completions-annotations))))
               "preset")))
    (should (equal (elff-read-encoder-option "libx264") "preset"))))

;;;; Entry points, dispatch

(defun elff-menu-test--media (&optional fixture)
  "Return the media from FIXTURE, or from the movie fixture."
  (elff-probe-parse (elff-test-read-fixture (or fixture "probe-movie.json")) "/v/m.mkv"))

(ert-deftest elff-menu-context-files-dired ()
  (let* ((dir (make-temp-file "fft" t))
         (a (expand-file-name "a.mkv" dir)) (b (expand-file-name "b.mkv" dir)))
    (write-region "" nil a) (write-region "" nil b)
    (with-current-buffer (dired-noselect dir)
      (dired-goto-file a) (dired-mark 1) (dired-goto-file b) (dired-mark 1)
      (should (equal (elff--context-files) (list a b)))
      (kill-buffer))
    (delete-directory dir t)))

(ert-deftest elff-menu-context-files-prompt ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) "/v/a.mkv")))
      (should (equal (elff--context-files) '("/v/a.mkv"))))))

(ert-deftest elff-menu-open-history-entry ()
  (let (opened ran)
    (cl-letf (((symbol-function 'elff-menu-open)
               (lambda (files &optional cmd) (setq opened (list files cmd))))
              ((symbol-function 'elff-run-shell)
               (lambda (s &rest _) (setq ran s)))
              ((symbol-function 'y-or-n-p) (lambda (_) t)))
      (elff--open-history-entry
       (list :time 0.0 :cmd '(:task trim :inputs ((:file "/v/a.mkv")) :outputs ((:file "/v/a-trim.mkv")))))
      (should (equal (nth 0 opened) '("/v/a.mkv")))
      (should (elff-cmd-p (nth 1 opened)))
      (elff--open-history-entry (list :time 0.0 :shell "ffmpeg -version"))
      (should (equal ran "ffmpeg -version")))))

;;;; Preview

(ert-deftest elff-menu-preview-args ()
  (let (cap)
    (elff-menu-test--stubbed cap
      (let ((s (elff-session-new '("/n/a.mkv" "/n/b.mkv"))))
        (should (equal (elff--preview-args s "/usr/bin/mpv")
                       '("/usr/bin/mpv" "--" "/n/a.mkv")))
        (elff-set-trim (elff-session-cmd s) "1:30" "100" 'accurate)
        (should (equal (elff--preview-args s "/usr/bin/mpv")
                       '("/usr/bin/mpv" "--start=90" "--end=100" "--" "/n/a.mkv")))
        (should (equal (elff--preview-args s "/usr/bin/vlc")
                       '("/usr/bin/vlc" "/n/a.mkv")))))))

(ert-deftest elff-menu-session-preview-resolves ()
  "The preview has the streams of the media list of the session."
  (let (cap)
    (elff-menu-test--stubbed cap
      (let ((maps (lambda (cmd)
                    (let ((argv (elff-render (elff-session-preview
                                              (elff-session-new '("/n/a.mkv") cmd))
                                             "ffmpeg")))
                      (cl-loop for (a b) on argv when (equal a "-map") collect b)))))
        (should (equal (funcall maps nil) '("0:v:0" "0:a:0" "0:s:0" "0:s:1")))
        ;; An extract command keeps only its stream.
        (should (equal (funcall maps (elff-preset-extract-audio (elff-menu-test--media))) '("0:a:0")))))))

(ert-deftest elff-menu-preview-missing-program ()
  (let ((elff-preview-program "no-such-player-elff")
        (s (make-elff-session :files '("/v/a.mkv"))))
    (should-error (elff-preview s) :type 'user-error)))

;;;; Review fixes

(ert-deftest elff-menu-run-error-reopens-menu ()
  (let ((s (make-elff-session :files '("/v/a.mkv")))
        opened)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'elff--run-session)
               (lambda (_) (user-error "The output is the same as an input")))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq opened (cons name (plist-get pl :scope))))))
      (elff--do-run))
    (should (eq (car opened) 'elff))
    (should (eq (cdr opened) s))))

(ert-deftest elff-menu-run-success-closes-menu ()
  (let ((s (make-elff-session :files '("/v/a.mkv")))
        opened ran)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'elff--run-session) (lambda (_) (setq ran t)))
              ((symbol-function 'transient-setup) (lambda (&rest _) (setq opened t))))
      (elff--do-run))
    (should ran)
    (should-not opened)))

(ert-deftest elff-menu-edit-batch-error-reopens-menu ()
  (let ((s (make-elff-session :files '("/v/a.mkv" "/v/b.mkv")))
        opened)
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) s))
              ((symbol-function 'transient-setup) (lambda (&rest _) (setq opened t))))
      (elff--do-edit))
    (should opened)))

(ert-deftest elff-menu-run-missing-program ()
  (let ((elff-ffmpeg-program "no-such-elff")
        (s (make-elff-session :files '("/v/a.mkv"))))
    (let ((err (should-error (elff--run-session s) :type 'user-error)))
      (should (string-match-p "elff-ffmpeg-program" (cadr err))))))

(ert-deftest elff-menu-run-duration-trim ()
  (let ((cmd (make-elff-cmd
              :inputs (list (make-elff-input :file "/v/a.mkv"))))
        (in nil))
    (setq in (car (elff-cmd-inputs cmd)))
    (should (= (elff--run-duration cmd 100.0) 100.0))
    (setf (elff-input-opts in) '(("ss" . "10") ("to" . "20")))
    (should (= (elff--run-duration cmd 100.0) 10.0))
    (setf (elff-input-opts in) '(("ss" . "1:30")))
    (should (= (elff--run-duration cmd 100.0) 10.0))
    (setf (elff-input-opts in) '(("to" . "20")))
    (should (= (elff--run-duration cmd nil) 20.0))
    (setf (elff-input-opts in) '(("ss" . "10")))
    (should (null (elff--run-duration cmd nil)))
    (setf (elff-input-opts in) '(("to" . "500")))
    (should (= (elff--run-duration cmd 100.0) 100.0))))

(ert-deftest elff-autoloads-defined ()
  (require 'elff)
  (dolist (f '(elff elff-convert
               elff-extract-audio elff-extract-subtitles))
    (should (commandp f))))


(ert-deftest elff-menu-header-stream-count-needs-graph ()
  (let (cap)
    (elff-test-with-caps
      (elff-menu-test--stubbed cap
        (let* ((elff-filter-check nil)
               (s (elff-session-new '("/n/a.mkv"))))
          ;; Two entries for the one audio stream of the movie.
          (elff-entry-duplicate (elff-session-cmd s) 1)
          (should-not (string-match-p "audio streams" (elff--header s)))
          (elff-graph-add (elff-session-cmd s)
                          (elff-session-media s)
                          "hflip" nil '("0:v:0"))
          (should-not (string-match-p "streams\\." (elff--header s)))
          ;; The user keeps the source row that the graph dropped.
          (elff-entry-set (elff-session-cmd s) 0 :drop nil)
          (should (string-match-p "2 video streams" (elff--header s))))))))

;;;; Main menu

(defun elff-menu-test--layout-walk (layout fn)
  "Call FN on each element of the transient LAYOUT, groups and suffixes."
  (cond ((vectorp layout)
         (funcall fn layout)
         (elff-menu-test--layout-walk (aref layout 2) fn))
        ((and (listp layout) (symbolp (car layout)) layout)
         (funcall fn layout))
        ((listp layout)
         (mapc (lambda (c) (elff-menu-test--layout-walk c fn)) layout))))

(defun elff-menu-test--layout-info ()
  "Return a list (COMMANDS DESCRIPTIONS) for the layout of the prefix `elff'."
  (let (commands descriptions)
    (elff-menu-test--layout-walk
     (get 'elff 'transient--layout)
     (lambda (e)
       (if (vectorp e)
           (push (plist-get (aref e 1) :description) descriptions)
         (push (plist-get (cdr e) :command) commands))))
    (list commands descriptions)))

(ert-deftest elff-menu-layout ()
  (require 'elff)
  (let ((info (elff-menu-test--layout-info)))
    (dolist (cmd '(elff-graph-menu elff-apply-preset elff-open-history
                   elff--do-run elff--do-save elff-copy-preset-for-config
                   elff-inputs-menu elff-metadata-menu))
      (should (memq cmd (car info))))
    (dolist (cmd '(elff-video-filters elff-audio-filters))
      (should-not (memq cmd (car info))))
    (dolist (name '("Scale" "Audio" "Subtitles" "Convert"))
      (should-not (member name (cadr info))))
    (dolist (name '("Streams" "Output" "Trim" "Filters" "Saved" "Actions"))
      (should (member name (cadr info))))))

(ert-deftest elff-menu-layout-keys ()
  (require 'elff)
  (dolist (spec '(("G" . elff-graph-menu) ("I" . elff-inputs-menu)
                  ("M" . elff-metadata-menu) ("p" . elff-apply-preset)
                  ("S" . elff--do-save) ("h" . elff-open-history)
                  ("y" . elff-copy-preset-for-config)
                  ("RET" . elff--do-run)))
    (should (eq (plist-get (cdr (transient-get-suffix 'elff (car spec)))
                           :command)
                (cdr spec)))))

(ert-deftest elff-menu-session-has-no-task ()
  (should-not (memq 'task (mapcar #'car (cl-struct-slot-info 'elff-session)))))

(ert-deftest elff-menu-extract-audio-opens-main-menu ()
  (require 'elff)
  (let (setup)
    (cl-letf (((symbol-function 'elff-probe)
               (lambda (f &rest _)
                 (elff-probe-parse (elff-test-read-fixture "probe-multi.json") f)))
              ((symbol-function 'elff--context-files) (lambda () '("/n/m.mkv")))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq setup (cons name (plist-get pl :scope))))))
      (elff-extract-audio)
      (should (eq (car setup) 'elff))
      (let ((argv (elff-render (elff-session-preview (cdr setup)) "ffmpeg")))
        (should (equal (cl-loop for (a b) on argv when (equal a "-map") collect b)
                       '("0:a:0")))))))

(ert-deftest elff-menu-extract-subtitles-opens-main-menu ()
  (require 'elff)
  (let (setup)
    (cl-letf (((symbol-function 'elff-probe)
               (lambda (f &rest _)
                 (elff-probe-parse (elff-test-read-fixture "probe-multi.json") f)))
              ((symbol-function 'elff--context-files) (lambda () '("/n/m.mkv")))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq setup (cons name (plist-get pl :scope))))))
      (elff-extract-subtitles)
      (should (eq (car setup) 'elff))
      (let ((argv (elff-render (elff-session-preview (cdr setup)) "ffmpeg")))
        (should (equal (cl-loop for (a b) on argv when (equal a "-map") collect b)
                       '("0:s:0")))))))

(ert-deftest elff-menu-extract-without-stream ()
  (require 'elff)
  (cl-letf (((symbol-function 'elff-probe)
             (lambda (f &rest _)
               (make-elff-media
                :file f
                :streams (list (make-elff-stream :type 'video :type-index 0
                                                 :input 0)))))
            ((symbol-function 'elff--context-files) (lambda () '("/n/m.mkv"))))
    (should-error (elff-extract-audio) :type 'user-error)
    (should-error (elff-extract-subtitles) :type 'user-error)))

(ert-deftest elff-menu-convert-alias ()
  (require 'elff)
  (should (eq (indirect-function 'elff-convert) (indirect-function 'elff))))

(ert-deftest elff-menu-no-obsolete-aliases ()
  (require 'elff)
  (should-not (fboundp 'elff-scale))
  (should-not (fboundp 'elff-trim)))

(ert-deftest elff-menu-open-uses-main-prefix ()
  (let (setup)
    (cl-letf (((symbol-function 'elff-probe)
               (lambda (f &rest _) (elff-probe-parse (elff-test-read-fixture "probe-movie.json") f)))
              ((symbol-function 'transient-setup)
               (lambda (name _ _ &rest pl) (setq setup (cons name (plist-get pl :scope))))))
      (elff-menu-open '("/n/a.mkv"))
      (should (eq (car setup) 'elff))
      (should (equal (elff-session-files (cdr setup)) '("/n/a.mkv")))
      (should (= (length (elff-session-media (cdr setup))) 1)))))

(ert-deftest elff-menu-session-muxer ()
  (cl-letf (((symbol-function 'elff-probe)
             (lambda (f &rest _) (elff-probe-parse (elff-test-read-fixture "probe-movie.json") f))))
    (should (equal (elff--session-muxer (elff-session-new '("/n/a.mkv")))
                   "matroska"))))

(ert-deftest elff-menu-has-filters-entry-filters ()
  "A command with only filters of one stream counts as a command with filters."
  (let ((cmd (elff-cmd-new (elff-probe-parse
                            (elff-test-read-fixture "probe-multi.json") "/m.mkv"))))
    (should-not (elff--has-filters-p cmd))
    (elff-entry-set cmd 0 :filters '(("hflip")))
    (should (elff--has-filters-p cmd))))

(provide 'elff-menu-test)
;;; elff-menu-test.el ends here
