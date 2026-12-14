;;; elff-store.el --- Presets and history for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A preset is a command with no input files.  Its output names are
;; patterns.  A preset has this form:
;;
;;   (NAME :description DESCRIPTION . COMMAND-PLIST)
;;
;; Presets come from two places.  You write presets in the user option
;; `elff-presets'.  The menu saves presets in the file
;; `elff-presets-file'.  This package reads the file with
;; `read' and does not evaluate it.
;;
;; The history is the list `elff-history'.  It holds only
;; data that `read' can read again.  Thus savehist can save it.

;;; Code:

(require 'cl-lib)
(require 'pp)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-streams)
(require 'elff-tasks)
(require 'elff-data)

;;;; Presets

(defun elff-preset-from-cmd (name description cmd)
  "Return a preset with NAME and DESCRIPTION for the command CMD.
The preset does not keep the first input file of CMD.  It keeps the
options of that input.  It keeps each outside input as it is, with its
name pattern and its kind."
  (let* ((plist (elff-cmd-to-plist (elff-cmd-copy cmd)))
         (inputs (plist-get plist :inputs)))
    (setq plist (plist-put
                 plist :inputs
                 (when inputs
                   (cons (list :opts (plist-get (car inputs) :opts)
                               :extra (plist-get (car inputs) :extra))
                         (cdr inputs)))))
    (cons name (cons :description (cons description plist)))))

(defun elff-preset-name (preset)
  "Return the name of PRESET."
  (car preset))

(defun elff-preset-description (preset)
  "Return the description of PRESET, or nil if it has none."
  (plist-get (cdr preset) :description))

(defun elff-preset-to-cmd (preset)
  "Return a new command from PRESET.
The command has no input files.  An old key :task in PRESET has no
effect."
  (elff-cmd-from-plist (copy-tree (cdr preset))))

(defun elff--extract-cmd (media type file opts)
  "Return a command that writes the first stream of TYPE in MEDIA.
The output has the name FILE and the output options OPTS.  The command
drops every other stream of MEDIA.  Signal a `user-error' if MEDIA has
no stream of TYPE."
  (let* ((cmd (elff-cmd-new media))
         (out (car (elff-cmd-outputs cmd)))
         (entries (elff-cmd-entries cmd))
         (first (cl-position type entries :key #'elff-entry-type)))
    (unless first
      (user-error "This file has no %s stream" type))
    (dotimes (i (length entries))
      (elff-entry-set cmd i :drop (if (= i first) nil t)))
    (setf (elff-output-file out) file
          (elff-output-opts out) opts
          (elff-output-drop-others out) (mapcar #'cdr elff--entry-types))
    cmd))

(defun elff-preset-extract-audio (media)
  "Return a command that copies the first audio stream of MEDIA to a file.
The extension of the file depends on the codec of the stream.  Signal a
`user-error' if MEDIA has no audio stream."
  (let* ((s (elff--first-stream media 'audio))
         (ext (or (cdr (assoc (and s (elff-stream-codec s))
                              elff-data-audio-extensions))
                  "mka")))
    (unless s
      (user-error "This file has no audio stream"))
    (elff--extract-cmd media 'audio (format "{base}-audio.%s" ext)
                       (list (cons "c:a" "copy")))))

(defun elff-preset-extract-subtitles (media)
  "Return a command that writes the first subtitle stream of MEDIA to a file.
A text subtitle becomes SubRip.  Another subtitle keeps its format.
Signal a `user-error' if MEDIA has no subtitle stream."
  (let* ((s (or (elff--first-stream media 'subtitle)
                (user-error "This file has no subtitle stream")))
         (ext (cond ((not (elff-stream-bitmap-p s)) "srt")
                    ((equal (elff-stream-codec s) "hdmv_pgs_subtitle") "sup")
                    (t "mks"))))
    (elff--extract-cmd media 'subtitle (format "{base}-subtitles.%s" ext)
                       (list (cons "c:s" (if (equal ext "srt") "srt" "copy"))))))

(defconst elff--presets-header
  ";;; elff presets. elff writes this file.  -*- mode: lisp-data -*-\n"
  "The first line of the presets file.")

(defun elff-presets-read-file (&optional file)
  "Return the list of presets in FILE.
FILE is `elff-presets-file' if nil.  If FILE does not
exist, return nil.  Signal a `user-error' if Emacs cannot read FILE."
  (let ((file (or file elff-presets-file)))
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

(defun elff-presets-write-file (presets &optional file)
  "Write the list PRESETS to FILE.
FILE is `elff-presets-file' if nil.  Make the directory of
FILE if it does not exist."
  (let ((file (or file elff-presets-file)))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (with-temp-file file
      (insert elff--presets-header)
      (let ((print-length nil) (print-level nil))
        (insert (pp-to-string presets))))))

(defun elff-presets-save (preset &optional file)
  "Save PRESET in FILE.
FILE is `elff-presets-file' if nil.  If FILE has a preset
with the same name, PRESET replaces it.  If not, PRESET goes at the end."
  (let* ((presets (elff-presets-read-file file))
         (old (assoc (elff-preset-name preset) presets)))
    (elff-presets-write-file
     (if old
         (mapcar (lambda (p) (if (eq p old) preset p)) presets)
       (append presets (list preset)))
     file)))

(defun elff-presets-all ()
  "Return all presets as a list of (SHOWN-NAME PRESET SOURCE).
SOURCE is `config' for a preset from `elff-presets', or
`file' for a preset from the presets file.  Presets from the config
come first.  A file preset with the name of a config preset gets the
suffix \" [file]\"."
  (let* ((config (mapcar (lambda (p) (list (car p) p 'config))
                         elff-presets))
         (names (mapcar #'car config)))
    (append config
            (mapcar (lambda (p)
                      (list (if (member (car p) names)
                                (format "%s [file]" (car p))
                              (car p))
                            p 'file))
                    (elff-presets-read-file)))))

(defun elff-preset-config-entry (preset)
  "Return PRESET as text for the list in `elff-presets'."
  (let ((print-length nil) (print-level nil))
    (pp-to-string preset)))

(declare-function elff-read-preset "elff-complete")

(defun elff-copy-preset-for-config ()
  "Copy a preset to the kill ring as text for your configuration.
Paste the text into the list in your `elff-presets' form."
  (interactive)
  (require 'elff-complete)
  (let ((preset (elff-read-preset)))
    (kill-new (elff-preset-config-entry preset))
    (message "The preset %s is in the kill ring.  Paste it into your configuration"
             (elff-preset-name preset))))

;;;; History

(defvar elff-history nil
  "The list of commands that ran, newest first.
Each entry is a plist (:time TIME :cmd COMMAND-PLIST) for a command from
the menu.  It is (:time TIME :shell STRING) for a command that the user
edited.  TIME is a float from `float-time'.  An old entry can have a
key :task.  This key has no effect.")

(defun elff-history-add (entry)
  "Add ENTRY to the start of `elff-history'.
Keep no more than `elff-history-length' entries."
  (push entry elff-history)
  (when (> (length elff-history) elff-history-length)
    (setq elff-history
          (take elff-history-length elff-history))))

(provide 'elff-store)
;;; elff-store.el ends here
