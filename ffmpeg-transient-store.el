;;; ffmpeg-transient-store.el --- Presets and history for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A preset is a command with no input files.  Its output names are
;; patterns.  A preset has this form:
;;
;;   (NAME :description DESCRIPTION . COMMAND-PLIST)
;;
;; Presets come from two places.  You write presets in the user option
;; `ffmpeg-transient-presets'.  The menu saves presets in the file
;; `ffmpeg-transient-presets-file'.  This package reads the file with
;; `read' and does not evaluate it.
;;
;; The history is the list `ffmpeg-transient-history'.  It holds only
;; data that `read' can read again.  Thus savehist can save it.

;;; Code:

(require 'cl-lib)
(require 'pp)
(require 'ffmpeg-transient-custom)
(require 'ffmpeg-transient-model)

;;;; Presets

(defun ffmpeg-transient-preset-from-cmd (name description cmd)
  "Return a preset with NAME and DESCRIPTION for the command CMD.
The preset does not keep the input files of CMD."
  (let ((plist (ffmpeg-transient-cmd-to-plist (ffmpeg-transient-cmd-copy cmd))))
    (setq plist (plist-put
                 plist :inputs
                 (mapcar (lambda (in)
                           (list :opts (plist-get in :opts)
                                 :extra (plist-get in :extra)))
                         (plist-get plist :inputs))))
    (cons name (cons :description (cons description plist)))))

(defun ffmpeg-transient-preset-name (preset)
  "Return the name of PRESET."
  (car preset))

(defun ffmpeg-transient-preset-description (preset)
  "Return the description of PRESET, or nil if it has none."
  (plist-get (cdr preset) :description))

(defun ffmpeg-transient-preset-to-cmd (preset)
  "Return a new command from PRESET.
The command has no input files."
  (ffmpeg-transient-cmd-from-plist (copy-tree (cdr preset))))

(defconst ffmpeg-transient--presets-header
  ";;; ffmpeg-transient presets. ffmpeg-transient writes this file.  -*- mode: lisp-data -*-\n"
  "The first line of the presets file.")

(defun ffmpeg-transient-presets-read-file (&optional file)
  "Return the list of presets in FILE.
FILE is `ffmpeg-transient-presets-file' if nil.  If FILE does not
exist, return nil.  Signal a `user-error' if Emacs cannot read FILE."
  (let ((file (or file ffmpeg-transient-presets-file)))
    (when (file-exists-p file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (let ((data (read (current-buffer))))
              (unless (listp data)
                (error "The file does not hold a list"))
              data))
        (error
         (user-error "The presets file %s has an error: %s"
                     file (error-message-string err)))))))

(defun ffmpeg-transient-presets-write-file (presets &optional file)
  "Write the list PRESETS to FILE.
FILE is `ffmpeg-transient-presets-file' if nil.  Make the directory of
FILE if it does not exist."
  (let ((file (or file ffmpeg-transient-presets-file)))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (with-temp-file file
      (insert ffmpeg-transient--presets-header)
      (let ((print-length nil) (print-level nil))
        (insert (pp-to-string presets))))))

(defun ffmpeg-transient-presets-save (preset &optional file)
  "Save PRESET in FILE.
FILE is `ffmpeg-transient-presets-file' if nil.  If FILE has a preset
with the same name, PRESET replaces it.  If not, PRESET goes at the end."
  (let* ((presets (ffmpeg-transient-presets-read-file file))
         (old (assoc (ffmpeg-transient-preset-name preset) presets)))
    (ffmpeg-transient-presets-write-file
     (if old
         (mapcar (lambda (p) (if (eq p old) preset p)) presets)
       (append presets (list preset)))
     file)))

(defun ffmpeg-transient-presets-all ()
  "Return all presets as a list of (SHOWN-NAME PRESET SOURCE).
SOURCE is `config' for a preset from `ffmpeg-transient-presets', or
`file' for a preset from the presets file.  Presets from the config
come first.  A file preset with the name of a config preset gets the
suffix \" [file]\"."
  (let* ((config (mapcar (lambda (p) (list (car p) p 'config))
                         ffmpeg-transient-presets))
         (names (mapcar #'car config)))
    (append config
            (mapcar (lambda (p)
                      (list (if (member (car p) names)
                                (format "%s [file]" (car p))
                              (car p))
                            p 'file))
                    (ffmpeg-transient-presets-read-file)))))

(defun ffmpeg-transient-preset-config-entry (preset)
  "Return PRESET as text for the list in `ffmpeg-transient-presets'."
  (let ((print-length nil) (print-level nil))
    (pp-to-string preset)))

(declare-function ffmpeg-transient-read-preset "ffmpeg-transient-complete")

(defun ffmpeg-transient-copy-preset-for-config ()
  "Copy a preset to the kill ring as text for your configuration.
Paste the text into the list in your `ffmpeg-transient-presets' form."
  (interactive)
  (require 'ffmpeg-transient-complete)
  (let ((preset (ffmpeg-transient-read-preset)))
    (kill-new (ffmpeg-transient-preset-config-entry preset))
    (message "The preset %s is in the kill ring.  Paste it into your configuration"
             (ffmpeg-transient-preset-name preset))))

;;;; History

(defvar ffmpeg-transient-history nil
  "The list of commands that ran, newest first.
Each entry is a plist (:time TIME :cmd COMMAND-PLIST) for a command
from the menu.  It is (:time TIME :shell STRING) for a command that the
user edited.  TIME is a float from `float-time'.")

(defun ffmpeg-transient-history-add (entry)
  "Add ENTRY to the start of `ffmpeg-transient-history'.
Keep no more than `ffmpeg-transient-history-length' entries."
  (push entry ffmpeg-transient-history)
  (when (> (length ffmpeg-transient-history) ffmpeg-transient-history-length)
    (setq ffmpeg-transient-history
          (take ffmpeg-transient-history-length ffmpeg-transient-history))))

(provide 'ffmpeg-transient-store)
;;; ffmpeg-transient-store.el ends here
