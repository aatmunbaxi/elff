;;; ffmpeg-transient-model.el --- Command model for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file defines the data that holds one ffmpeg command.  A command
;; has global options, inputs, an optional filter graph, and outputs.
;;
;; Options are an ordered alist of (NAME . VALUE).  A nil VALUE means a
;; flag with no value.  A filter is the list (NAME . ARGS).  ARGS is an
;; ordered alist of (KEY . VALUE).  A nil KEY means a positional value.
;;
;; The plist form is the form that presets and history store.

;;; Code:

(require 'cl-lib)

;;;; Structures

(cl-defstruct (ffmpeg-transient-cmd (:copier nil))
  "One ffmpeg command."
  task global inputs graph outputs)

(cl-defstruct (ffmpeg-transient-input (:copier nil))
  "One input file and the options that apply to it."
  file opts extra)

(cl-defstruct (ffmpeg-transient-output (:copier nil))
  "One output file and the options that apply to it."
  file maps opts vfilters afilters extra)

(cl-defstruct (ffmpeg-transient-chain (:copier nil))
  "One chain of filters in a filter graph."
  in out filters)

;;;; Option alists

(defun ffmpeg-transient-opt-get (opts name)
  "Return the value of the option NAME in OPTS.
Return nil if OPTS has no option NAME or if the option is a flag."
  (cdr (assoc name opts)))

(defun ffmpeg-transient-opt-has-p (opts name)
  "Return non-nil if OPTS has the option NAME."
  (and (assoc name opts) t))

(defun ffmpeg-transient-opt-set (opts name &optional value)
  "Return a copy of OPTS with the option NAME set to VALUE.
If OPTS has NAME, the option keeps its position.  If not, the option
goes at the end.  A nil VALUE makes the option a flag."
  (if (assoc name opts)
      (mapcar (lambda (o) (if (equal (car o) name) (cons name value) o)) opts)
    (append opts (list (cons name value)))))

(defun ffmpeg-transient-opt-del (opts name)
  "Return a copy of OPTS without the option NAME."
  (cl-remove name opts :key #'car :test #'equal))

;;;; Plist conversion

(defun ffmpeg-transient--input-to-plist (input)
  "Return the plist form of INPUT."
  (list :file (ffmpeg-transient-input-file input)
        :opts (ffmpeg-transient-input-opts input)
        :extra (ffmpeg-transient-input-extra input)))

(defun ffmpeg-transient--output-to-plist (output)
  "Return the plist form of OUTPUT."
  (list :file (ffmpeg-transient-output-file output)
        :maps (ffmpeg-transient-output-maps output)
        :opts (ffmpeg-transient-output-opts output)
        :vfilters (ffmpeg-transient-output-vfilters output)
        :afilters (ffmpeg-transient-output-afilters output)
        :extra (ffmpeg-transient-output-extra output)))

(defun ffmpeg-transient--chain-to-plist (chain)
  "Return the plist form of CHAIN."
  (list :in (ffmpeg-transient-chain-in chain)
        :out (ffmpeg-transient-chain-out chain)
        :filters (ffmpeg-transient-chain-filters chain)))

(defun ffmpeg-transient-cmd-to-plist (cmd)
  "Return the plist form of the command CMD."
  (list :task (ffmpeg-transient-cmd-task cmd)
        :global (ffmpeg-transient-cmd-global cmd)
        :inputs (mapcar #'ffmpeg-transient--input-to-plist
                        (ffmpeg-transient-cmd-inputs cmd))
        :graph (mapcar #'ffmpeg-transient--chain-to-plist
                       (ffmpeg-transient-cmd-graph cmd))
        :outputs (mapcar #'ffmpeg-transient--output-to-plist
                         (ffmpeg-transient-cmd-outputs cmd))))

(defun ffmpeg-transient-cmd-from-plist (plist)
  "Return a new command from the plist form PLIST.
A key that PLIST does not have gives the value nil."
  (make-ffmpeg-transient-cmd
   :task (plist-get plist :task)
   :global (plist-get plist :global)
   :inputs (mapcar (lambda (p)
                     (make-ffmpeg-transient-input
                      :file (plist-get p :file)
                      :opts (plist-get p :opts)
                      :extra (plist-get p :extra)))
                   (plist-get plist :inputs))
   :graph (mapcar (lambda (p)
                    (make-ffmpeg-transient-chain
                     :in (plist-get p :in)
                     :out (plist-get p :out)
                     :filters (plist-get p :filters)))
                  (plist-get plist :graph))
   :outputs (mapcar (lambda (p)
                      (make-ffmpeg-transient-output
                       :file (plist-get p :file)
                       :maps (plist-get p :maps)
                       :opts (plist-get p :opts)
                       :vfilters (plist-get p :vfilters)
                       :afilters (plist-get p :afilters)
                       :extra (plist-get p :extra)))
                    (plist-get plist :outputs))))

(defun ffmpeg-transient-cmd-copy (cmd)
  "Return a deep copy of the command CMD."
  (ffmpeg-transient-cmd-from-plist
   (copy-tree (ffmpeg-transient-cmd-to-plist cmd))))

(provide 'ffmpeg-transient-model)
;;; ffmpeg-transient-model.el ends here
