;;; elff-check.el --- Dry-run check of filters  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file runs ffmpeg on the real input file with no output.  The run
;; shows errors in the filter options before the user runs the command.
;; The check keeps the input options, the stream entries, the filters,
;; the filter graph, the stream tags, and the dispositions of the
;; command.  It removes the output options and the options of each
;; stream.  It writes 0.1 seconds to the null muxer.
;;
;; The check runs only if `elff-filter-check' is non-nil.
;; The user option `elff-filter-check-timeout' sets the
;; maximum time of a check.  The file keeps the last result.  If the
;; arguments do not change, the check does not run again.  The key c
;; in a filter menu runs the check again.

;;; Code:

(require 'cl-lib)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-render)

(defvar elff-check--last nil
  "The last check as the cons cell (ARGV . RESULT).")

(defconst elff-check--ignored
  (concat "\\`Error opening output files?\\|\\`Error binding filtergraph"
          "\\|Nothing was written\\|Terminating thread")
  "The regexp for the lines of ffmpeg that the check message skips.")

(defun elff-check-argv (cmd)
  "Return the argument list of the dry run for the command CMD.
CMD must be applied to an input file.  CMD does not change."
  (let ((copy (elff-cmd-copy cmd)))
    (setf (elff-cmd-global copy)
          (list (list "hide_banner") (list "nostdin") (cons "v" "error")))
    (dolist (out (elff-cmd-outputs copy))
      (setf (elff-output-opts out)
            (list (cons "t" "0.1") (cons "f" "null")
                  (cons "c:s" "copy") (cons "c:d" "copy"))
            (elff-output-streams out)
            (mapcar (lambda (e) (plist-put e :opts nil)) (elff-output-streams out))
            (elff-output-extra out) nil
            (elff-output-file out) "-"))
    ;; The renderer protects a relative name that starts with a dash.
    ;; The null muxer needs the plain name.
    (mapcar (lambda (arg) (if (equal arg "./-") "-" arg))
            (elff-render copy))))

(defun elff-check-message (stderr exit)
  "Return the message for the ffmpeg output STDERR and the code EXIT.
Skip the lines that give no information.  Use the first line that
remains.  If no line remains, use the exit code."
  (let* ((lines (cl-remove-if
                 (lambda (l)
                   (or (string-empty-p l)
                       (string-match-p elff-check--ignored l)))
                 (split-string stderr "\n")))
         (line (car lines)))
    (concat "ffmpeg: "
            (if line
                (replace-regexp-in-string "\\`\\[[^]]* @ 0x[0-9a-f]+\\] " "" line)
              (format "exit %s" exit)))))

(defun elff-check--run (argv)
  "Run ARGV and return nil, a message string, or the symbol `timeout'.
If Emacs cannot start the program, return a message string."
  (let ((buffer (generate-new-buffer " *elff-check*"))
        (proc nil))
    (unwind-protect
        (condition-case err
            (let ((deadline (+ (float-time) elff-filter-check-timeout)))
              (setq proc (make-process :name "elff-check"
                                       :buffer buffer
                                       :command argv
                                       :connection-type 'pipe
                                       :noquery t
                                       :sentinel #'ignore))
              (while (and (process-live-p proc) (< (float-time) deadline))
                (accept-process-output proc 0.05))
              (if (process-live-p proc)
                  'timeout
                (accept-process-output proc 0.05)
                (let ((exit (process-exit-status proc)))
                  (unless (eql exit 0)
                    (elff-check-message
                     (with-current-buffer buffer (buffer-string)) exit)))))
          (file-error (concat "ffmpeg: " (error-message-string err))))
      (when (process-live-p proc)
        (delete-process proc))
      (kill-buffer buffer))))

(defun elff-check (cmd)
  "Run the dry-run check for the command CMD.
Return nil if ffmpeg accepts CMD.  Return a message string if ffmpeg
gives an error.  Return the symbol `timeout' if ffmpeg gives no result
in `elff-filter-check-timeout' seconds.  If the arguments
are the same as in the last check, return the last result.  This
includes the result `timeout'.  To run the check again, set
`elff-check--last' to nil."
  (let ((argv (elff-check-argv cmd)))
    (if (and elff-check--last
             (equal (car elff-check--last) argv))
        (cdr elff-check--last)
      (let ((result (elff-check--run argv)))
        (setq elff-check--last (cons argv result))
        result))))

(defun elff-check-line (result)
  "Return the status line for RESULT from `elff-check'."
  (cond ((null result) "Filter check: OK.")
        ((eq result 'timeout)
         (format "Filter check: no result in %s seconds."
                 elff-filter-check-timeout))
        (t (concat "Filter check failed. " result))))

(provide 'elff-check)
;;; elff-check.el ends here
