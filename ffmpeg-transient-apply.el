;;; ffmpeg-transient-apply.el --- Apply a command to input files  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A command from the menu is a template.  Its output names are
;; patterns.  This file makes one concrete command for each input file.
;; It also finds output names that would write over an input file, or
;; that two input files share.
;;
;; A pattern can use these tokens:
;;
;;   {base}  the input file name without directory and extension
;;   {ext}   the input extension without the dot
;;   {dir}   the input directory without the final slash
;;   {n}     the position of the file in the batch, from 1

;;; Code:

(require 'cl-lib)
(require 'ffmpeg-transient-model)
(require 'ffmpeg-transient-probe)

(define-error 'ffmpeg-transient-missing-stream
  "This file has no stream" 'user-error)

(defconst ffmpeg-transient--protocol-regexp "\\`[a-z][a-z0-9]+:"
  "The regexp for an output that is a protocol, for example \"pipe:1\".")

(defun ffmpeg-transient-expand-name (pattern input-file &optional n)
  "Return the output path for PATTERN and INPUT-FILE.
N is the position of INPUT-FILE in the batch.  The default is 1.  A
relative result is relative to the directory of INPUT-FILE.  If
INPUT-FILE has no extension, the token {ext} gives \"mkv\"."
  (if (string-match-p ffmpeg-transient--protocol-regexp pattern)
      pattern
    (let* ((input (expand-file-name input-file))
           (dir (directory-file-name (file-name-directory input)))
           (values `(("{base}" . ,(file-name-base input))
                     ("{ext}" . ,(or (file-name-extension input) "mkv"))
                     ("{dir}" . ,dir)
                     ("{n}" . ,(number-to-string (or n 1)))))
           (name (replace-regexp-in-string
                  "{\\(base\\|ext\\|dir\\|n\\)}"
                  (lambda (token) (cdr (assoc token values)))
                  pattern t t)))
      (expand-file-name name dir))))

(defun ffmpeg-transient--stream-exists-p (spec media)
  "Return non-nil if MEDIA has the stream that SPEC names.
SPEC has the form 0:T:K.  Other forms always give non-nil."
  (if (string-match "\\`0:\\([vasdt]\\):\\([0-9]+\\)\\'" spec)
      (let ((type (pcase (match-string 1 spec)
                    ("v" 'video) ("a" 'audio) ("s" 'subtitle) ("d" 'data)
                    ("t" 'attachment)))
            (k (string-to-number (match-string 2 spec))))
        (cl-find-if (lambda (s)
                      (and (eq (ffmpeg-transient-stream-type s) type)
                           (= (ffmpeg-transient-stream-type-index s) k)))
                    (ffmpeg-transient-media-streams media)))
    t))

(defun ffmpeg-transient-apply (cmd file &optional n media)
  "Return a copy of CMD for the input FILE.
The copy has FILE as its first input.  Each output pattern becomes a
path.  N is the position of FILE in the batch.  If MEDIA is non-nil,
signal `ffmpeg-transient-missing-stream' when a -map option names a
stream that MEDIA does not have."
  (let ((new (ffmpeg-transient-cmd-copy cmd)))
    (setf (ffmpeg-transient-input-file (car (ffmpeg-transient-cmd-inputs new)))
          file)
    (dolist (out (ffmpeg-transient-cmd-outputs new))
      (when media
        (dolist (spec (ffmpeg-transient-output-maps out))
          (unless (ffmpeg-transient--stream-exists-p spec media)
            (signal 'ffmpeg-transient-missing-stream (list spec)))))
      (setf (ffmpeg-transient-output-file out)
            (ffmpeg-transient-expand-name (ffmpeg-transient-output-file out)
                                          file n)))
    new))

(defun ffmpeg-transient-check-outputs (cmds)
  "Signal a `user-error' if the outputs of CMDS are not safe.
An output is not safe if it is the same file as an input of CMDS.  An
output is also not safe if two commands write it.  Return nil if all
outputs are safe."
  (let ((inputs (mapcar (lambda (in) (file-truename (ffmpeg-transient-input-file in)))
                        (mapcan (lambda (c) (copy-sequence (ffmpeg-transient-cmd-inputs c)))
                                cmds)))
        (seen nil))
    (dolist (cmd cmds)
      (dolist (out (ffmpeg-transient-cmd-outputs cmd))
        (let ((file (ffmpeg-transient-output-file out)))
          (unless (string-match-p ffmpeg-transient--protocol-regexp file)
            (let ((true (file-truename file)))
              (when (member true inputs)
                (user-error "The output %s is the same as an input file" file))
              (when (member true seen)
                (user-error "Two files give the same output %s" file))
              (push true seen))))))
    nil))

(provide 'ffmpeg-transient-apply)
;;; ffmpeg-transient-apply.el ends here
