;;; ffmpeg-transient-run.el --- Run ffmpeg commands  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file runs ffmpeg commands as asynchronous processes.  Each run
;; has a buffer.  The buffer shows the command at the top and the
;; messages from ffmpeg below it.  The header line shows the progress.
;;
;; ffmpeg writes progress data to standard output when the command has
;; the options "-progress pipe:1".  This file reads that data.  It
;; writes standard error into the run buffer.
;;
;; A generated command runs with no shell.  A command that the user
;; edits runs through the shell exactly as the user typed it.
;;
;; The queue runs a batch of commands one at a time.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ffmpeg-transient-render)

;;;; Progress

(defun ffmpeg-transient-progress-parse (string)
  "Return an alist of the key=value lines in STRING.
Each key and value is a string."
  (let (result)
    (dolist (line (split-string string "\n" t))
      (when (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" line)
        (push (cons (string-trim (match-string 1 line))
                    (string-trim (match-string 2 line)))
              result)))
    (nreverse result)))

(defun ffmpeg-transient-progress-percent (alist duration)
  "Return the percent done from the progress ALIST, or nil.
DURATION is the length of the input in seconds.  Return nil if
DURATION is nil or not more than zero, or if ALIST has no time value."
  (let ((us (or (cdr (assoc "out_time_us" alist))
                (cdr (assoc "out_time_ms" alist)))))
    (when (and duration (> duration 0) us
               (string-match-p "\\`[0-9]+\\'" us))
      (min 100 (round (* 100 (/ (string-to-number us) 1e6 duration)))))))

;;;; Run buffer

(defvar-local ffmpeg-transient--process nil
  "The process of the run in this buffer.")

(defun ffmpeg-transient-run-kill ()
  "Stop the ffmpeg process of this run buffer."
  (interactive)
  (if (process-live-p ffmpeg-transient--process)
      (kill-process ffmpeg-transient--process)
    (message "This run is not active")))

(defvar-keymap ffmpeg-transient-run-mode-map
  :doc "The keymap for `ffmpeg-transient-run-mode'."
  "k" #'ffmpeg-transient-run-kill)

(define-derived-mode ffmpeg-transient-run-mode special-mode "ffmpeg-run"
  "The major mode for the buffer of one ffmpeg run.")

(defun ffmpeg-transient--insert (buffer text)
  "Insert TEXT at the end of BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert text))))))

(defun ffmpeg-transient--run-buffer (label text)
  "Return a new run buffer for LABEL that shows the command TEXT."
  (let ((buffer (get-buffer-create (format "*ffmpeg: %s*" label))))
    (with-current-buffer buffer
      (ffmpeg-transient-run-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\n\n"))
      (setq header-line-format (format "ffmpeg: %s" label)))
    buffer))

;;;; Processes

(cl-defun ffmpeg-transient--start (command text progress
                                           &key label duration on-finish on-progress)
  "Start the process COMMAND and return it.
COMMAND is a list of strings.  TEXT is the command text for the run
buffer.  If PROGRESS is non-nil, read progress data from standard
output.  If not, insert standard output into the run buffer.  LABEL
names the run.  DURATION is the input length in seconds, or nil.
ON-FINISH is a function that takes the exit code.  ON-PROGRESS is a
function that takes the percent done."
  (let* ((label (or label "run"))
         (buffer (ffmpeg-transient--run-buffer label text))
         (partial "")
         (stderr (make-pipe-process
                  :name (format "ffmpeg-stderr: %s" label)
                  :buffer nil
                  :noquery t
                  :filter (lambda (_p text) (ffmpeg-transient--insert buffer text))
                  :sentinel #'ignore))
         (stdout-filter
          (lambda (_p text)
            (if (not progress)
                (ffmpeg-transient--insert buffer text)
              (setq partial (concat partial text))
              (while (string-match "progress=[a-z]+\n" partial)
                (let* ((block (substring partial 0 (match-end 0)))
                       (percent (ffmpeg-transient-progress-percent
                                 (ffmpeg-transient-progress-parse block)
                                 duration)))
                  (setq partial (substring partial (match-end 0)))
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (setq header-line-format
                            (if percent
                                (format "ffmpeg: %s  %d%%" label percent)
                              (format "ffmpeg: %s  running" label)))
                      (force-mode-line-update)))
                  (when on-progress (funcall on-progress percent)))))))
         (sentinel
          (lambda (proc _event)
            (when (and (memq (process-status proc) '(exit signal))
                       (not (process-get proc 'ffmpeg-transient-finished)))
              (process-put proc 'ffmpeg-transient-finished t)
              ;; Read the last data from standard error before the end.
              (while (accept-process-output stderr 0.05))
              (delete-process stderr)
              (let ((code (process-exit-status proc)))
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (setq header-line-format
                          (format "ffmpeg: %s  %s" label
                                  (if (eql code 0) "finished"
                                    (format "failed (exit %d)" code))))))
                (if (eql code 0)
                    (message "ffmpeg finished: %s" label)
                  (display-buffer buffer)
                  (message "ffmpeg failed: %s. See the buffer %s"
                           label (buffer-name buffer)))
                (when on-finish (funcall on-finish code))))))
         (proc (condition-case err
                   (make-process
                    :name (format "ffmpeg: %s" label)
                    :buffer nil
                    :command command
                    :connection-type 'pipe
                    :noquery t
                    :stderr stderr
                    :filter stdout-filter
                    :sentinel sentinel)
                 (error
                  (delete-process stderr)
                  (signal (car err) (cdr err))))))
    (with-current-buffer buffer
      (setq ffmpeg-transient--process proc))
    proc))

(defun ffmpeg-transient-run (argv &rest plist)
  "Run the ffmpeg argument list ARGV and return the process.
PLIST can have the keys :label, :duration, :on-finish, and
:on-progress.  The value of :on-finish is a function that takes the
exit code."
  (apply #'ffmpeg-transient--start argv
         (ffmpeg-transient-render-display argv) t plist))

(defun ffmpeg-transient-run-shell (string &rest plist)
  "Run STRING in a POSIX shell exactly as typed and return the process.
The shell is sh, not the user shell.  The menu writes commands with
POSIX quoting.  PLIST has the same keys as in
`ffmpeg-transient-run'.  The run shows progress only if STRING has
the options \"-progress pipe:1\"."
  (apply #'ffmpeg-transient--start
         (list (or (executable-find "sh") "/bin/sh") "-c" string)
         string
         (string-search "-progress pipe:1" string)
         (plist-put (copy-sequence plist) :duration nil)))

;;;; Queue

(defun ffmpeg-transient--queue-redraw (items statuses)
  "Show ITEMS and their STATUSES in the queue buffer."
  (with-current-buffer (get-buffer-create "*ffmpeg queue*")
    (unless (derived-mode-p 'special-mode) (special-mode))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (cl-loop for item in items
               for status across statuses
               do (insert (format "%s: %s\n" (plist-get item :label) status))))))

(defun ffmpeg-transient-run-queue (items &optional on-done)
  "Run ITEMS one at a time.
Each item is a plist (:label S :argv LIST :duration N), or a plist
\(:label S :skip REASON) for an item that does not run.  The buffer
\"*ffmpeg queue*\" shows the status of each item.  When all items stop,
call ON-DONE with the list of final statuses.  Each status is the
symbol `done', `failed', or `skipped'."
  (let* ((n (length items))
         (statuses (make-vector n "pending"))
         (results (make-vector n nil)))
    (cl-labels
        ((redraw () (ffmpeg-transient--queue-redraw items statuses))
         (next (i)
           (if (>= i n)
               (progn (redraw)
                      (when on-done (funcall on-done (append results nil))))
             (let ((item (nth i items)))
               (if (plist-get item :skip)
                   (progn
                     (aset statuses i (format "skipped: %s" (plist-get item :skip)))
                     (aset results i 'skipped)
                     (next (1+ i)))
                 (aset statuses i "running")
                 (redraw)
                 (ffmpeg-transient-run
                  (plist-get item :argv)
                  :label (plist-get item :label)
                  :duration (plist-get item :duration)
                  :on-progress (lambda (percent)
                                 (when percent
                                   (aset statuses i (format "running %d%%" percent))
                                   (redraw)))
                  :on-finish (lambda (code)
                               (aset statuses i (if (eql code 0) "done"
                                                  (format "failed (exit %d)" code)))
                               (aset results i (if (eql code 0) 'done 'failed))
                               (next (1+ i)))))))))
      (next 0))))

(provide 'ffmpeg-transient-run)
;;; ffmpeg-transient-run.el ends here
