;;; elff-batch.el --- Report of the files of a batch  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A batch has one command template for all files.  The stream table
;; shows the streams of the first file.  This file compares every file
;; of the batch with the table.  The report lists the files that differ
;; and tells how.  The header of the main menu shows how many files
;; differ.  The key L opens the buffer "*elff batch*" with the report.
;;
;; The report probes each file.  The session keeps the result until the
;; command or the files change.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'elff-model)
(require 'elff-probe)
(require 'elff-streams)
(require 'elff-tasks)
(require 'elff-apply)
(require 'elff-menu)

;;;; Probe cache

(defun elff-batch--probe (session path input)
  "Return the media of PATH for the input number INPUT of SESSION.
The session keeps the media with the key PATH, INPUT, and the time of
PATH.  Thus a changed command does not probe a file again.  A changed
file does."
  (let* ((table (or (elff-session-probes session)
                    (setf (elff-session-probes session)
                          (make-hash-table :test #'equal))))
         (key (list path input
                    (file-attribute-modification-time (file-attributes path)))))
    (or (gethash key table)
        (puthash key (if input (elff-probe path input) (elff-probe path))
                 table))))

(defun elff-batch--probe-inputs (session cmd file)
  "Return the media list of CMD for the input FILE, as SESSION keeps it.
This is like `elff-probe-inputs', but the session caches each probe."
  (cons (elff-batch--probe session file nil)
        (cl-loop for in in (cdr (elff-cmd-inputs cmd))
                 for n from 1
                 collect (let ((path (elff-expand-name (elff-input-file in) file)))
                           (unless (file-exists-p path)
                             (user-error "The file %s does not exist" path))
                           (elff-batch--probe session path n)))))

;;;; Notes of one file

(defun elff-batch--language (stream)
  "Return the language of STREAM, or \"und\" if it has none."
  (or (elff-stream-language stream) "und"))

(defun elff-batch--language-notes (table media-list session-media)
  "Return the language notes for the entries of TABLE and MEDIA-LIST.
TABLE is the list of the entries that the stream table shows.
SESSION-MEDIA is the media list of the table.  MEDIA-LIST is the media
list of one file.  A note tells that the stream of an entry has another
language in the file."
  (let (notes)
    (dolist (entry table)
      (let ((shown (elff--entry-stream entry session-media))
            (found (elff--entry-stream entry media-list)))
        (when (and shown found (not (plist-get entry :drop))
                   (not (equal (elff-batch--language shown)
                               (elff-batch--language found))))
          (push (format "%s is %s, not %s"
                        (string-remove-prefix
                         "0:" (string-remove-suffix "?" (plist-get entry :source)))
                        (elff-batch--language found)
                        (elff-batch--language shown))
                notes))))
    (nreverse notes)))

(defun elff-batch--count-notes (table out media)
  "Return the notes about streams that the table does not show.
TABLE is the list of the entries of the stream table.  OUT is the
output.  MEDIA is the media of the file.  A type in the drop-others
list of OUT gives no note."
  (let (notes)
    (dolist (type '(video audio subtitle data attachment))
      (unless (memq type (elff-output-drop-others out))
        (let ((have (cl-count type (elff-media-streams media)
                              :key #'elff-stream-type))
              (shown (cl-count-if
                      (lambda (e) (and (eql (elff-entry-input e) 0)
                                       (eq (elff-entry-type e) type)))
                      table)))
          (when (> have shown)
            (push (format "has %d %s %s.  The table has %d"
                          have type (if (= have 1) "stream" "streams") shown)
                  notes)))))
    (nreverse notes)))

(defun elff-batch--file-notes (session file)
  "Return the list of notes for FILE compared with the table of SESSION.
The list is empty if FILE matches the table."
  (let* ((cmd (elff-session-cmd session))
         (out (car (elff-cmd-outputs cmd)))
         (missing (cl-loop
                   for in in (cdr (elff-cmd-inputs cmd))
                   for path = (elff-expand-name (elff-input-file in) file)
                   unless (file-exists-p path)
                   return path)))
    (if missing
        (list (format "%s not found.  This file is skipped"
                      (file-name-nondirectory missing)))
      (condition-case err
          (let* ((media-list (elff-batch--probe-inputs session cmd file))
                 (shown (elff-session-media session))
                 (table (elff-cmd-entries
                         (car (elff-streams-resolve cmd shown))))
                 (resolved (elff-streams-resolve cmd media-list)))
            (append
             (cdr resolved)
             (elff-batch--language-notes table media-list shown)
             (elff-batch--count-notes table out (car media-list))
             (and (elff--kept-entries out)
                  (null (elff--kept-entries
                         (car (elff-cmd-outputs (car resolved)))))
                  (list "has no stream for the output.  This file is skipped"))))
        (user-error (list (error-message-string err)))))))

;;;; Report

(defun elff-batch--key (session)
  "Return the value that tells if the report of SESSION is still valid.
It holds the command, the files, and the times of the files.  It
also holds the outside files of each file, with their times."
  (list (copy-tree (elff-cmd-to-plist (elff-session-cmd session)))
        (copy-sequence (elff-session-files session))
        (mapcar (lambda (f)
                  (file-attribute-modification-time (file-attributes f)))
                (elff-session-files session))
        (cl-loop for file in (elff-session-files session)
                 append (cl-loop for in in (cdr (elff-cmd-inputs
                                                 (elff-session-cmd session)))
                                 for path = (elff-expand-name
                                             (elff-input-file in) file)
                                 collect (cons path
                                               (file-attribute-modification-time
                                                (file-attributes path)))))))

(defun elff-batch-report (session)
  "Return the report of the batch of SESSION.
The value is a list of (FILE . NOTES) for each file with notes.  A note
is a string.  The notes tell which streams are missing and which streams
have another language than in the table.  They tell which types have
more streams than the table.  They tell which outside files are not
found.  The function probes
each file.  It keeps the result in SESSION until the command or the
files change."
  (let ((key (elff-batch--key session))
        (cached (elff-session-report session)))
    (if (and cached (equal (car cached) key))
        (cdr cached)
      (let ((report (cl-loop for file in (elff-session-files session)
                             for notes = (elff-batch--file-notes session file)
                             when notes collect (cons file notes))))
        (setf (elff-session-report session) (cons key report))
        report))))

(defun elff-batch-line (session)
  "Return the batch line of the header for SESSION.
The line has the number of files, the file of the table, and the number
of files that differ from the table."
  (let* ((files (elff-session-files session))
         (differ (condition-case nil
                     (length (elff-batch-report session))
                   (error nil))))
    (format "Batch: %d files.  The table shows %s.%s"
            (length files)
            (file-name-nondirectory (car files))
            (cond ((null differ) "")
                  ((zerop differ) "  All files match the table.")
                  (t (format "  %d %s (L: show)." differ
                             (if (= differ 1) "file differs" "files differ")))))))

;;;; Buffer

(defvar-keymap elff-batch-mode-map
  :doc "The keymap for `elff-batch-mode'."
  :parent special-mode-map)

(define-derived-mode elff-batch-mode special-mode "ffmpeg-batch"
  "The major mode of the buffer with the report of a batch.")

(defun elff-batch-show (session)
  "Show the report of the batch of SESSION in the buffer \"*elff batch*\"."
  (let* ((report (elff-batch-report session))
         (width (apply #'max 0 (mapcar (lambda (r)
                                         (length (file-name-nondirectory (car r))))
                                       report)))
         (buffer (get-buffer-create "*elff batch*")))
    (with-current-buffer buffer
      (elff-batch-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (null report)
            (insert "All files match the table.\n")
          (dolist (entry report)
            (insert (format (format "%%-%ds   %%s\n" width)
                            (file-name-nondirectory (car entry))
                            (string-join (cdr entry) ", ")))))
        (goto-char (point-min)))
      (setq header-line-format
            (format "The table shows %s.  These files differ.  Type q to close."
                    (file-name-nondirectory (car (elff-session-files session))))))
    (pop-to-buffer buffer)))

(transient-define-suffix elff--do-batch-report ()
  "Show the report of the batch."
  :description "Batch report"
  (interactive)
  (elff-batch-show (elff--scope)))

(provide 'elff-batch)
;;; elff-batch.el ends here
