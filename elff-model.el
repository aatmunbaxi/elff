;;; elff-model.el --- Command model for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file defines the data that holds one ffmpeg command.  A command
;; has global options, inputs, an optional filter graph, and outputs.
;;
;; Options are an ordered alist of (NAME . VALUE).  A nil VALUE means a
;; flag with no value.  A filter is the list (NAME . ARGS).  ARGS is an
;; ordered alist of (KEY . VALUE).  A nil KEY means a positional value.
;;
;; The streams of an output are a list of entries.  The file
;; elff-streams.el describes an entry and gives the functions for it.
;;
;; The plist form is the form that presets and history store.

;;; Code:

(require 'cl-lib)

;;;; Structures

(cl-defstruct (elff-cmd (:copier nil))
  "One ffmpeg command."
  global inputs graph outputs)

(cl-defstruct (elff-input (:copier nil))
  "One input file and the options that apply to it.
KIND is `main', `media', `image', or `metadata'."
  file kind opts extra)

(cl-defstruct (elff-output (:copier nil))
  "One output file and the options that apply to it.
STREAMS is the list of stream entries.  DROP-OTHERS is a list of stream
types.  The output drops each stream of these types that has no entry.
TAGS is an alist of file metadata.  If STRIP is non-nil, the output
does not keep the metadata of the input.  CHAPTERS is `keep' or `drop'.
A nil CHAPTERS means `keep'."
  file streams drop-others opts vfilters afilters tags strip chapters extra)

(cl-defstruct (elff-chain (:copier nil))
  "One chain of filters in a filter graph."
  in out filters)

;;;; Option alists

(defun elff-opt-get (opts name)
  "Return the value of the option NAME in OPTS.
Return nil if OPTS has no option NAME or if the option is a flag."
  (cdr (assoc name opts)))

(defun elff-opt-has-p (opts name)
  "Return non-nil if OPTS has the option NAME."
  (and (assoc name opts) t))

(defun elff-opt-set (opts name &optional value)
  "Return a copy of OPTS with the option NAME set to VALUE.
If OPTS has NAME, the option keeps its position.  If not, the option
goes at the end.  A nil VALUE makes the option a flag."
  (if (assoc name opts)
      (mapcar (lambda (o) (if (equal (car o) name) (cons name value) o)) opts)
    (append opts (list (cons name value)))))

(defun elff-opt-del (opts name)
  "Return a copy of OPTS without the option NAME."
  (cl-remove name opts :key #'car :test #'equal))

;;;; Plist conversion

(defun elff--input-to-plist (input)
  "Return the plist form of INPUT."
  (list :file (elff-input-file input)
        :kind (elff-input-kind input)
        :opts (elff-input-opts input)
        :extra (elff-input-extra input)))

(defun elff--output-to-plist (output)
  "Return the plist form of OUTPUT."
  (list :file (elff-output-file output)
        :streams (elff-output-streams output)
        :drop-others (elff-output-drop-others output)
        :opts (elff-output-opts output)
        :vfilters (elff-output-vfilters output)
        :afilters (elff-output-afilters output)
        :tags (elff-output-tags output)
        :strip (elff-output-strip output)
        :chapters (elff-output-chapters output)
        :extra (elff-output-extra output)))

(defun elff--chain-to-plist (chain)
  "Return the plist form of CHAIN."
  (list :in (elff-chain-in chain)
        :out (elff-chain-out chain)
        :filters (elff-chain-filters chain)))

(defun elff-cmd-to-plist (cmd)
  "Return the plist form of the command CMD."
  (list :global (elff-cmd-global cmd)
        :inputs (mapcar #'elff--input-to-plist
                        (elff-cmd-inputs cmd))
        :graph (mapcar #'elff--chain-to-plist
                       (elff-cmd-graph cmd))
        :outputs (mapcar #'elff--output-to-plist
                         (elff-cmd-outputs cmd))))

(defun elff--plist-streams (plist)
  "Return the stream entries for the output plist PLIST.
If PLIST has the key :streams, return its value.  If not, an old key
:maps gives one entry for each map.  If PLIST has no key :streams and
no maps, return entries for the first video, audio, and subtitle
streams of input 0.  This is the choice that ffmpeg makes.  These
entries have a \"?\".  Thus a file with no such stream does not fail."
  (if (plist-member plist :streams)
      (plist-get plist :streams)
    (mapcar (lambda (source)
              (list :source source :drop nil :opts nil :filters nil
                    :tags nil :disposition nil))
            (or (plist-get plist :maps)
                '("0:v:0?" "0:a:0?" "0:s:0?")))))

(defun elff-cmd-from-plist (plist)
  "Return a new command from the plist form PLIST.
A key that PLIST does not have gives the value nil.  These keys are
different.  An input with no :kind has the kind `main' if it is the
first input, and `media' if not.  For the streams of an output, see
`elff--plist-streams'.  An output with the old key :maps and no key
:streams drops the streams that have no entry.  An old output with no
maps counts as an output with the maps of the first video, audio, and
subtitle streams.  The old key :task has no
effect."
  (make-elff-cmd
   :global (plist-get plist :global)
   :inputs (cl-loop for p in (plist-get plist :inputs)
                    for i from 0
                    collect (make-elff-input
                             :file (plist-get p :file)
                             :kind (or (plist-get p :kind)
                                       (if (= i 0) 'main 'media))
                             :opts (plist-get p :opts)
                             :extra (plist-get p :extra)))
   :graph (mapcar (lambda (p)
                    (make-elff-chain
                     :in (plist-get p :in)
                     :out (plist-get p :out)
                     :filters (plist-get p :filters)))
                  (plist-get plist :graph))
   :outputs (mapcar (lambda (p)
                      (make-elff-output
                       :file (plist-get p :file)
                       :streams (elff--plist-streams p)
                       :drop-others (if (not (plist-member p :streams))
                                        (list 'video 'audio 'subtitle 'data
                                              'attachment)
                                      (plist-get p :drop-others))
                       :opts (plist-get p :opts)
                       :vfilters (plist-get p :vfilters)
                       :afilters (plist-get p :afilters)
                       :tags (plist-get p :tags)
                       :strip (plist-get p :strip)
                       :chapters (plist-get p :chapters)
                       :extra (plist-get p :extra)))
                    (plist-get plist :outputs))))

(defun elff-cmd-copy (cmd)
  "Return a deep copy of the command CMD."
  (elff-cmd-from-plist
   (copy-tree (elff-cmd-to-plist cmd))))

(provide 'elff-model)
;;; elff-model.el ends here
