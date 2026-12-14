;;; elff-test-helper.el --- Shared test helpers  -*- lexical-binding: t; -*-

;;; Commentary:

;; This file gives helper functions to the ERT test files.

;;; Code:

(require 'ert)
(require 'elff-streams)

(defconst elff-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory that holds the test files.")

(defun elff-test-fixture (name)
  "Return the absolute path of the fixture file NAME."
  (expand-file-name name (expand-file-name "fixtures" elff-test--dir)))

(defun elff-test-read-fixture (name)
  "Return the contents of the fixture file NAME as a string."
  (with-temp-buffer
    (insert-file-contents (elff-test-fixture name))
    (buffer-string)))

(declare-function elff-caps-parse-filters "elff-caps" (text))
(declare-function elff-caps-parse-filter-help "elff-caps" (text))

(defvar elff-test--filters nil
  "The parsed filters fixture.")

(defun elff-test--filters ()
  "Return the filters from the fixture."
  (or elff-test--filters
      (setq elff-test--filters
            (elff-caps-parse-filters
             (elff-test-read-fixture "filters.txt")))))

(defmacro elff-test-with-caps (&rest body)
  "Run BODY with the caps accessors stubbed by the fixtures.
A filter with no help fixture has no pads and no options."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'elff-caps-filters)
              #'elff-test--filters)
             ((symbol-function 'elff-caps-filter)
              (lambda (name)
                (cl-find name (elff-test--filters)
                         :key (lambda (f) (plist-get f :name)) :test #'equal)))
             ((symbol-function 'elff-caps-filter-help)
              (lambda (name)
                (let ((file (elff-test-fixture
                             (format "filter-%s.txt" name))))
                  (if (file-exists-p file)
                      (elff-caps-parse-filter-help
                       (elff-test-read-fixture
                        (format "filter-%s.txt" name)))
                    (list :inputs nil :outputs nil :options nil)))))
             ((symbol-function 'message) #'ignore))
     ,@body))

(defun elff-test-kept-sources (cmd)
  "Return the sources of the kept entries of CMD, in order."
  (mapcar (lambda (e) (plist-get e :source))
          (cl-remove-if (lambda (e) (plist-get e :drop))
                        (elff-cmd-entries cmd))))

(defun elff-test-set-sources (cmd sources)
  "Set the entries of the first output of CMD to one entry for each of SOURCES.
The output drops every stream that has no entry.  Return CMD."
  (elff--entries-put cmd (mapcar #'elff-entry-new sources))
  (setf (elff-output-drop-others (car (elff-cmd-outputs cmd)))
        '(video audio subtitle data attachment))
  cmd)

(provide 'elff-test-helper)
;;; elff-test-helper.el ends here
