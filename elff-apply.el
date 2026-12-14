;;; elff-apply.el --- Apply a command to input files  -*- lexical-binding: t; -*-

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
(require 'elff-model)
(require 'elff-streams)
(require 'elff-probe)
(require 'elff-tasks)

(define-error 'elff-missing-stream
  "This file has no stream" 'user-error)

(defconst elff--protocol-regexp "\\`[a-z][a-z0-9]+:"
  "The regexp for an output that is a protocol, for example \"pipe:1\".")

(defun elff-expand-tokens (pattern input-file &optional n)
  "Return PATTERN with its tokens replaced.  The result is not a path.
INPUT-FILE gives the values of the tokens.  N is the position of
INPUT-FILE in the batch.  The default is 1.  If INPUT-FILE has no
extension, the token {ext} gives \"mkv\"."
  (let* ((input (expand-file-name input-file))
         (values `(("{base}" . ,(file-name-base input))
                   ("{ext}" . ,(or (file-name-extension input) "mkv"))
                   ("{dir}" . ,(directory-file-name
                                 (file-name-directory input)))
                   ("{n}" . ,(number-to-string (or n 1))))))
    (replace-regexp-in-string
     "{\\(base\\|ext\\|dir\\|n\\)}"
     (lambda (token) (cdr (assoc token values)))
     pattern t t)))

(defun elff-expand-name (pattern input-file &optional n)
  "Return the output path for PATTERN and INPUT-FILE.
N is the position of INPUT-FILE in the batch.  The default is 1.  A
relative result is relative to the directory of INPUT-FILE.  See
`elff-expand-tokens' for the tokens."
  (if (string-match-p elff--protocol-regexp pattern)
      pattern
    (expand-file-name
     (elff-expand-tokens pattern input-file n)
     (directory-file-name
      (file-name-directory (expand-file-name input-file))))))

(defun elff-probe-inputs (cmd file)
  "Return the media list of CMD for the input FILE.
The list has the media of FILE first.  Then it has the media of each
outside input, with its file pattern expanded for FILE.  Signal a
`user-error' if an outside file does not exist."
  (cons (elff-probe file)
        (cl-loop for in in (cdr (elff-cmd-inputs cmd))
                 for n from 1
                 collect (let ((path (elff-expand-name (elff-input-file in) file)))
                           (unless (file-exists-p path)
                             (user-error "The file %s does not exist" path))
                           (elff-probe path n)))))

(defun elff--stream-exists-p (spec media-list)
  "Return non-nil if the files of MEDIA-LIST have the stream SPEC.
SPEC has the form N:T:K.  MEDIA-LIST has one media structure for each
input.  Other forms of SPEC and an input with no media give non-nil."
  (if (string-match "\\`\\([0-9]+\\):\\([vasdt]\\):\\([0-9]+\\)\\'" spec)
      (let ((media (nth (string-to-number (match-string 1 spec)) media-list))
            (type (pcase (match-string 2 spec)
                    ("v" 'video) ("a" 'audio) ("s" 'subtitle) ("d" 'data)
                    ("t" 'attachment)))
            (k (string-to-number (match-string 3 spec))))
        (or (not media)
            (cl-find-if (lambda (s)
                          (and (eq (elff-stream-type s) type)
                               (= (elff-stream-type-index s) k)))
                        (elff-media-streams media))))
    t))

(defun elff-apply (cmd file &optional n media-list)
  "Return a copy of CMD for the input FILE.
The copy has FILE as its first input.  Each output pattern becomes a
path.  N is the position of FILE in the batch.

MEDIA-LIST is a list of media structures.  It has one for each input,
in input order.  With a MEDIA-LIST, the function
`elff-streams-resolve' gives the stream entries of the copy.  Then
`elff-fit-entries' drops the streams that the container cannot hold.  A
missing stream of an entry is not an error.  Signal
`elff-missing-stream' if an input of the filter graph names a stream
that the files do not have."
  (let ((new (elff-cmd-copy cmd)))
    (setf (elff-input-file (car (elff-cmd-inputs new)))
          file)
    (when media-list
      (dolist (step (elff-cmd-graph new))
        (dolist (spec (elff-chain-in step))
          (unless (elff--stream-exists-p spec media-list)
            (signal 'elff-missing-stream (list spec)))))
      (setq new (elff-fit-entries (car (elff-streams-resolve new media-list))
                                media-list)))
    (let ((trim (cl-remove-if-not
                 (lambda (o) (member (car o) '("ss" "to")))
                 (elff-input-opts (car (elff-cmd-inputs new)))))
          (n 0))
      (dolist (in (elff-cmd-inputs new))
        (when (> n 0)
          (setf (elff-input-file in) (elff-expand-name (elff-input-file in) file))
          (when (eq (elff-input-kind in) 'media)
            (dolist (o trim)
              (setf (elff-input-opts in)
                    (elff-opt-set (elff-input-opts in) (car o) (cdr o))))))
        (cl-incf n)))
    (dolist (out (elff-cmd-outputs new))
      (setf (elff-output-tags out)
            (mapcar (lambda (tag)
                      (cons (car tag) (elff-expand-tokens (cdr tag) file n)))
                    (elff-output-tags out)))
      (setf (elff-output-file out)
            (elff-expand-name (elff-output-file out) file n)))
    new))

(defun elff-check-outputs (cmds)
  "Signal a `user-error' if the outputs of CMDS are not safe.
An output is not safe if it is the same file as an input of CMDS.  An
output is also not safe if two commands write it.  Return nil if all
outputs are safe."
  (let ((inputs (mapcar (lambda (in) (file-truename (elff-input-file in)))
                        (mapcan (lambda (c) (copy-sequence (elff-cmd-inputs c)))
                                cmds)))
        (seen nil))
    (dolist (cmd cmds)
      (dolist (out (elff-cmd-outputs cmd))
        (let ((file (elff-output-file out)))
          (unless (string-match-p elff--protocol-regexp file)
            (let ((true (file-truename file)))
              (when (member true inputs)
                (user-error "The output %s is the same as an input file" file))
              (when (member true seen)
                (user-error "Two files give the same output %s" file))
              (push true seen))))))
    nil))

(provide 'elff-apply)
;;; elff-apply.el ends here
