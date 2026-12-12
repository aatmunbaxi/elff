;;; ffmpeg-transient-test-helper.el --- Shared test helpers  -*- lexical-binding: t; -*-

;;; Commentary:

;; This file gives helper functions to the ERT test files.

;;; Code:

(require 'ert)

(defconst ffmpeg-transient-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory that holds the test files.")

(defun ffmpeg-transient-test-fixture (name)
  "Return the absolute path of the fixture file NAME."
  (expand-file-name name (expand-file-name "fixtures" ffmpeg-transient-test--dir)))

(defun ffmpeg-transient-test-read-fixture (name)
  "Return the contents of the fixture file NAME as a string."
  (with-temp-buffer
    (insert-file-contents (ffmpeg-transient-test-fixture name))
    (buffer-string)))

(provide 'ffmpeg-transient-test-helper)
;;; ffmpeg-transient-test-helper.el ends here
