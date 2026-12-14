;;; elff-graph.el --- Filter graph model for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file holds the filter graph (-filter_complex) of a command.
;; The functions are pure.  They do not show a menu.  The graph menu in
;; elff-filter-menu.el uses them.
;;
;; The graph is a list of steps.  One step is one
;; `elff-chain' with exactly one filter.  The IN slot of a
;; step is a list of pad labels.  A label is a stream specifier of an
;; input file, for example "0:v:0" or "1:a:0", or the label of a
;; filter output, for example "v1".  The OUT slot is the list of new labels.  A new
;; label is "v" or "a" and a number.  The letter gives the stream type.
;;
;; A pad is a plist with the keys :label, :type, :source, :text, and
;; :used.  An input pad comes from a video or audio stream of an input
;; file.  Many steps can use an input pad.  A filter pad comes from the
;; output of a step.  One step only can use a filter pad.
;;
;; Each filter pad L that no step uses goes to the output file as the
;; stream entry "[L]".  The entry takes the place of the entry of its
;; source stream.  See `elff-graph-sync-entries'.
;;
;; A setter changes the command and returns it.  If the change is not
;; possible, the setter signals a `user-error' and does not change the
;; command.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'elff-model)
(require 'elff-probe)
(require 'elff-streams)
(require 'elff-caps)
(require 'elff-tasks)
(require 'elff-apply)

(defconst elff-graph--internal-filters
  '("buffer" "abuffer" "buffersink" "abuffersink")
  "The internal filters of ffmpeg.  The graph does not offer them.")

;;;; Pads

(defun elff-graph--outputs (graph)
  "Return the labels of all filter outputs in GRAPH, in graph order."
  (mapcan (lambda (step) (copy-sequence (elff-chain-out step)))
          graph))

(defun elff-graph--inputs (graph)
  "Return the labels of all step inputs in GRAPH."
  (mapcan (lambda (step) (copy-sequence (elff-chain-in step)))
          graph))

(defun elff-graph--unused (graph)
  "Return the labels of the filter outputs in GRAPH that no step uses."
  (let ((used (elff-graph--inputs graph)))
    (cl-remove-if (lambda (label) (member label used))
                  (elff-graph--outputs graph))))

(defun elff-graph--stream-text (stream)
  "Return the short text for the input pad of STREAM.
For example, the text is \"h264 1280x720\" or \"aac stereo eng\"."
  (let ((video (eq (elff-stream-type stream) 'video))
        (lang (elff-stream-language stream)))
    (string-join
     (delq nil
           (list (elff-stream-codec stream)
                 (when (and video (elff-stream-width stream))
                   (format "%sx%s" (elff-stream-width stream)
                           (elff-stream-height stream)))
                 (unless video (elff-stream-channel-layout stream))
                 (unless (or video (null lang) (equal lang "und")) lang)))
     " ")))

(defun elff-graph--input-pads (media-list)
  "Return the input pads for the video and audio streams of MEDIA-LIST.
MEDIA-LIST has one media structure for each input."
  (cl-loop for s in (mapcan (lambda (m) (copy-sequence (elff-media-streams m)))
                            (remq nil media-list))
           when (memq (elff-stream-type s) '(video audio))
           collect (list :label (elff-stream-spec s)
                         :type (elff-stream-type s)
                         :source 'input
                         :text (elff-graph--stream-text s)
                         :used nil)))

(defun elff-graph-pads (cmd media-list)
  "Return all pads of the graph of CMD on the input files MEDIA-LIST.
MEDIA-LIST has one media structure for each input.  The input pads come
first, in input order.  The filter pads follow in graph order.  The
:text of a filter pad is \"from NAME\", where NAME is the filter."
  (let* ((graph (elff-cmd-graph cmd))
         (used (elff-graph--inputs graph)))
    (append
     (elff-graph--input-pads media-list)
     (cl-loop for step in graph
              for name = (car (car (elff-chain-filters step)))
              append (mapcar (lambda (label)
                               (list :label label
                                     :type (elff--label-type label)
                                     :source 'filter
                                     :text (format "from %s" name)
                                     :used (and (member label used) t)))
                             (elff-chain-out step))))))

(defun elff-graph-open-pads (cmd media-list)
  "Return the pads of the graph of CMD that a new step can use.
These are the input pads of MEDIA-LIST and the unused filter pads."
  (cl-remove-if (lambda (pad) (plist-get pad :used))
                (elff-graph-pads cmd media-list)))

;;;; Filter types

(defun elff-graph--filter (filter)
  "Return the plist of FILTER.
FILTER is a filter plist or the name of a filter."
  (if (stringp filter) (elff-caps-filter filter) filter))

(defun elff-graph-dynamic-type (filter)
  "Return the stream type of the dynamic pads of FILTER.
FILTER is a filter plist or the name of a filter.  The dynamic pads get
the type of the fixed side.  If the fixed side has no pads, or pads of
two types, return nil."
  (let* ((f (elff-graph--filter filter))
         (side (if (eq (plist-get f :in) 'dynamic)
                   (plist-get f :out)
                 (plist-get f :in))))
    (when (and (consp side) (cl-every (lambda (type) (eq type (car side))) side))
      (car side))))

(defun elff-graph-count-option (name side)
  "Return the option of the filter NAME that sets the number of pads.
SIDE is `in' or `out'.  For `in', the option is \"inputs\" or
\"nb_inputs\".  For `out', the option is \"outputs\".  Return nil if the
filter does not have the option."
  (let ((options (mapcar (lambda (o) (plist-get o :name))
                         (plist-get (elff-caps-filter-help name)
                                    :options))))
    (cl-find-if (lambda (opt) (member opt options))
                (if (eq side 'in) '("inputs" "nb_inputs") '("outputs")))))

(defun elff-graph--excluded-p (filter)
  "Return non-nil if the graph does not offer FILTER.
The graph does not offer the internal filters, sinks, filters with
dynamic pads on both sides, and filters with dynamic pads of no type.
It also does not offer filters with dynamic outputs and no option
\"outputs\".  The outputs of these filters can have two types."
  (let ((in (plist-get filter :in))
        (out (plist-get filter :out)))
    (or (member (plist-get filter :name) elff-graph--internal-filters)
        (null out)
        (and (eq in 'dynamic) (eq out 'dynamic))
        (and (or (eq in 'dynamic) (eq out 'dynamic))
             (null (elff-graph-dynamic-type filter)))
        (and (eq out 'dynamic)
             (null (elff-graph-count-option (plist-get filter :name) 'out))))))

(defun elff-graph-candidates (cmd media-list)
  "Return the names of the filters that can go into the graph of CMD.
MEDIA-LIST has one media structure for each input.  The inputs of a
filter must come from the open pads, counted by type.  An input pad
gives any number of pads.  A filter pad gives one pad.  A filter with
dynamic inputs needs one open pad of its dynamic type.  A source is
always a candidate."
  (let* ((open (elff-graph-open-pads cmd media-list))
         (counts
          (mapcar (lambda (type)
                    (let ((pads (cl-remove type open :test-not #'eq
                                           :key (lambda (p) (plist-get p :type)))))
                      (cons type
                            (if (cl-find 'input pads :key (lambda (p) (plist-get p :source)))
                                most-positive-fixnum
                              (length pads)))))
                  '(video audio))))
    (cl-loop for f in (elff-caps-filters)
             for in = (plist-get f :in)
             unless (elff-graph--excluded-p f)
             when (cond ((null in) t)
                        ((eq in 'dynamic)
                         (> (alist-get (elff-graph-dynamic-type f) counts 0) 0))
                        (t (cl-every (lambda (type)
                                       (<= (cl-count type in) (alist-get type counts 0)))
                                     in)))
             collect (plist-get f :name))))

;;;; Steps

(defun elff-graph--new-labels (graph types)
  "Return one new label for each type in TYPES.
The number of a new label is one more than the highest number of a
label of that letter in GRAPH."
  (let ((labels (elff-graph--outputs graph))
        result)
    (dolist (type types)
      (let* ((letter (if (eq type 'video) "v" "a"))
             (re (concat "\\`" letter "\\([0-9]+\\)\\'"))
             (n (apply #'max 0 (mapcar (lambda (l)
                                         (if (string-match re l)
                                             (string-to-number (match-string 1 l))
                                           0))
                                       labels)))
             (label (format "%s%d" letter (1+ n))))
        (push label labels)
        (push label result)))
    (nreverse result)))

(defun elff-graph--count-args (filter args n-in n-out)
  "Return ARGS with the count options of FILTER.
FILTER is a filter plist.  N-IN and N-OUT are the numbers of input and
output pads.  A dynamic side writes its number into its count option,
if the filter has this option."
  (let ((name (plist-get filter :name)))
    (dolist (side (list (cons 'in n-in) (cons 'out n-out)))
      (when (eq (plist-get filter (if (eq (car side) 'in) :in :out)) 'dynamic)
        (let ((opt (elff-graph-count-option name (car side))))
          (when opt
            (setq args (elff-opt-set args opt
                                                 (number-to-string (cdr side))))))))
    args))

(defun elff-graph--commit (cmd new)
  "Copy all slots of the command NEW into CMD and return CMD."
  (setf (elff-cmd-global cmd) (elff-cmd-global new)
        (elff-cmd-inputs cmd) (elff-cmd-inputs new)
        (elff-cmd-graph cmd) (elff-cmd-graph new)
        (elff-cmd-outputs cmd) (elff-cmd-outputs new))
  cmd)

(defun elff-graph--check-in-labels (graph media-list in-labels)
  "Signal a `user-error' if a label in IN-LABELS cannot feed a new step.
GRAPH is the graph now.  MEDIA-LIST has one media structure for each
input.  An input label must name a video or audio stream of
MEDIA-LIST.  A filter label must be an unused output of GRAPH, and
IN-LABELS must have it one time only."
  (let ((outs (elff-graph--outputs graph))
        (used (elff-graph--inputs graph))
        seen)
    (dolist (label in-labels)
      (cond ((string-match-p "\\`[0-9]+:" label)
             (unless (and (string-match "\\`\\([0-9]+\\):[va]:[0-9]+\\'" label)
                          (or (null media-list)
                              (and (nth (string-to-number (match-string 1 label))
                                        media-list)
                                   (elff--stream-exists-p label media-list))))
               (user-error "The input files have no video or audio stream %s" label)))
            ((not (member label outs))
             (user-error "The graph has no pad %s" label))
            ((or (member label used) (member label seen))
             (user-error "The pad %s goes to a filter now.  A filter pad can go to one filter only"
                         label)))
      (push label seen))))

(defun elff-graph--check-in-types (filter in-labels)
  "Signal a `user-error' if the types of IN-LABELS do not fit FILTER."
  (let ((name (plist-get filter :name))
        (in (plist-get filter :in))
        (types (mapcar #'elff--label-type in-labels)))
    (if (eq in 'dynamic)
        (let ((type (elff-graph-dynamic-type filter)))
          (unless in-labels
            (user-error "The filter %s needs 1 or more inputs" name))
          (dolist (got types)
            (unless (eq got type)
              (user-error "All inputs of the filter %s must be %s" name type))))
      (unless (= (length types) (length in))
        (user-error "The filter %s needs %d inputs, not %d" name (length in) (length types)))
      (cl-loop for want in in
               for got in types
               for i from 1
               unless (eq want got)
               do (user-error "Input %d of the filter %s must be %s, not %s"
                              i name want got)))))

(defun elff-graph-add (cmd media-list name args in-labels &optional out-count)
  "Add a step with the filter NAME to the graph of CMD and return CMD.
MEDIA-LIST has one media structure for each input.  ARGS is the alist
of filter options.  IN-LABELS is the list of the pad labels that feed
the filter.  If the outputs of the filter are dynamic, OUT-COUNT is
their number.  The count of each dynamic side goes into its count
option in ARGS.  If CMD copies
the streams of an output type of the filter, CMD loses the copy option.
Then the entries change with `elff-graph-sync-entries'.  Signal a
`user-error' if the pads do not fit the filter, or if a pad is in use."
  (let* ((filter (or (elff-caps-filter name)
                     (user-error "The ffmpeg program has no filter %s" name)))
         (graph (elff-cmd-graph cmd))
         (out (plist-get filter :out)))
    (when (elff-graph--excluded-p filter)
      (user-error "The filter graph cannot use the filter %s" name))
    (elff-graph--check-in-labels graph media-list in-labels)
    (elff-graph--check-in-types filter in-labels)
    (when (and (eq out 'dynamic) (not (and (natnump out-count) (> out-count 0))))
      (user-error "Give the number of outputs of the filter %s" name))
    (let* ((out-types (if (eq out 'dynamic)
                          (make-list out-count (elff-graph-dynamic-type filter))
                        out))
           (step (make-elff-chain
                  :in (copy-sequence in-labels)
                  :out (elff-graph--new-labels graph out-types)
                  :filters (list (cons name (elff-graph--count-args
                                             filter args (length in-labels)
                                             (length out-types))))))
           (new (elff-cmd-copy cmd)))
      (setf (elff-cmd-graph new)
            (append (elff-cmd-graph new) (list step)))
      (elff--update-output
       new
       (lambda (o)
         (dolist (type (delete-dups (copy-sequence out-types)) o)
           (setq o (elff--drop-copy o type)))))
      (elff-graph-sync-entries new media-list)
      (elff-graph--commit cmd new))))

(defun elff-graph--step (cmd index)
  "Return the step INDEX of the graph of CMD.
INDEX starts at 0.  The message shows the step number from 1.  Signal
a `user-error' if the graph has no such step."
  (or (and (natnump index) (nth index (elff-cmd-graph cmd)))
      (user-error "The filter graph has no filter %s"
                  (if (natnump index) (1+ index) index))))

(defun elff-graph-set-args (cmd index args)
  "Set the options of the step INDEX of the graph of CMD to ARGS.
INDEX starts at 0.  The count options of the dynamic sides keep the
numbers of pads of the step.  Return CMD."
  (let* ((step (elff-graph--step cmd index))
         (name (car (car (elff-chain-filters step))))
         (filter (elff-caps-filter name))
         (new (elff-cmd-copy cmd)))
    (setf (elff-chain-filters (nth index (elff-cmd-graph new)))
          (list (cons name (elff-graph--count-args
                            filter (copy-tree args)
                            (length (elff-chain-in step))
                            (length (elff-chain-out step))))))
    (elff-graph--commit cmd new)))

(defun elff-graph-remove (cmd index &optional media-list)
  "Remove the step INDEX from the graph of CMD and return CMD.
INDEX starts at 0.  Then the entries change with
`elff-graph-sync-entries' and MEDIA-LIST.  Signal a `user-error' if a
later step uses an output of the step."
  (let* ((graph (elff-cmd-graph cmd))
         (step (elff-graph--step cmd index))
         (new (elff-cmd-copy cmd)))
    (cl-loop for later in (nthcdr (1+ index) graph)
             for n from (+ index 2)
             do (dolist (label (elff-chain-out step))
                  (when (member label (elff-chain-in later))
                    (user-error "The output %s of this filter goes to filter %d.  Remove that filter first"
                                label n))))
    (setf (elff-cmd-graph new)
          (append (cl-subseq (elff-cmd-graph new) 0 index)
                  (nthcdr (1+ index) (elff-cmd-graph new))))
    (elff-graph-sync-entries new media-list)
    (elff-graph--commit cmd new)))

;;;; Entries

(defun elff-graph--pad-label (entry)
  "Return the pad label of ENTRY, or nil if ENTRY is not a graph pad.
For example, the entry \"[v1]\" gives \"v1\"."
  (let ((source (plist-get entry :source)))
    (when (string-match "\\`\\[\\(.*\\)\\]\\'" source)
      (match-string 1 source))))

(defun elff-graph--first-source (graph label)
  "Return the first input stream of GRAPH that the pad LABEL comes from.
The value is a stream specifier, for example \"0:a:0\".  The search
follows the inputs of each step in their order.  Return nil if LABEL
comes only from filters with no inputs."
  (if (string-match-p "\\`[0-9]+:" label)
      label
    (let ((step (cl-find-if (lambda (s) (member label (elff-chain-out s)))
                            graph)))
      (and step
           (cl-some (lambda (in) (elff-graph--first-source graph in))
                    (elff-chain-in step))))))

(defun elff-graph--replaced (graph label)
  "Return the input stream that the pad LABEL of GRAPH replaces, or nil.
This is the first source stream of LABEL if it has the type of LABEL.
A pad of a different type does not replace its source stream."
  (let ((spec (elff-graph--first-source graph label)))
    (and spec (eq (elff--label-type spec) (elff--label-type label))
         spec)))

(defun elff-graph--stream-index (entries spec)
  "Return the index of the first entry in ENTRIES for the stream SPEC.
An entry \"0:a:0?\" is an entry for \"0:a:0\" too.  Return nil if no
entry has SPEC."
  (cl-position-if (lambda (e) (equal (string-remove-suffix "?" (plist-get e :source))
                                     spec))
                  entries))

(defun elff-graph--image-entry-p (cmd entry)
  "Return non-nil if ENTRY of CMD is a stream of an image input."
  (let ((n (elff-entry-input entry)))
    (and n (> n 0)
         (let ((in (nth n (elff-cmd-inputs cmd))))
           (and in (eq (elff-input-kind in) 'image))))))

(defun elff-graph--read-p (graph entry)
  "Return non-nil if a step of GRAPH reads the stream of ENTRY."
  (let ((spec (string-remove-suffix "?" (plist-get entry :source))))
    (cl-some (lambda (step) (member spec (elff-chain-in step))) graph)))

(defun elff-graph--sync-image (cmd graph entry)
  "Return ENTRY of CMD with the drop value that the image rules give.
An entry of an image input repeats the image for ever.  Thus the output
drops it if a step of GRAPH reads it.  If no step reads it, the entry
that the graph dropped is a dropped row again.  Other entries do not
change."
  (cond
   ((not (elff-graph--image-entry-p cmd entry)) entry)
   ((elff-graph--read-p graph entry)
    (if (plist-get entry :drop) entry (plist-put entry :drop elff--graph-drop)))
   ((equal (plist-get entry :drop) elff--graph-drop)
    (plist-put entry :drop t))
   (t entry)))

(defun elff-graph-sync-entries (cmd media-list)
  "Make the entries of CMD agree with its graph and return CMD.
Each filter pad L that no step uses goes to the output file as the
entry \"[L]\".  A new entry \"[L]\" goes right after the entry of the
first source stream of L.  If that stream has the type of L and the
output keeps it, its entry gets the drop reason \"Used by the filter
graph.\".  Thus the graph output takes the place of the stream.

The function removes each entry \"[L]\" for a pad that is gone or in
use.  If no pad replaces a stream that has the graph drop
reason, the output keeps the stream again.  An image input is an
exception.  A kept entry of an image input that a step reads gets the
graph drop reason.  If no step reads it, the entry is a dropped row.
Then the container fit runs for MEDIA-LIST.  MEDIA-LIST has one media
structure for each input.  A drop that the user made does not change."
  (let* ((graph (elff-cmd-graph cmd))
         (unused (elff-graph--unused graph))
         (replaced (delq nil (mapcar (lambda (l) (elff-graph--replaced graph l))
                                     unused)))
         (restored nil)
         (entries
          (mapcar (lambda (e)
                    (setq e (elff-graph--sync-image cmd graph e))
                    (if (and (equal (plist-get e :drop) elff--graph-drop)
                             (not (elff-graph--image-entry-p cmd e))
                             (not (member (string-remove-suffix "?" (plist-get e :source))
                                          replaced)))
                        (progn (setq restored t)
                               (plist-put e :drop nil))
                      e))
                  (cl-remove-if (lambda (e)
                                  (let ((label (elff-graph--pad-label e)))
                                    (and label (not (member label unused)))))
                                (copy-tree (elff-cmd-entries cmd))))))
    (dolist (label unused)
      (let ((source (format "[%s]" label)))
        (unless (cl-find source entries :key (lambda (e) (plist-get e :source))
                         :test #'equal)
          (let* ((spec (elff-graph--first-source graph label))
                 (pos (and spec (elff-graph--stream-index entries spec)))
                 (new (list (elff-entry-new source))))
            (if (not pos)
                (setq entries (append entries new))
              (when (and (equal (elff-graph--replaced graph label) spec)
                         (null (plist-get (nth pos entries) :drop)))
                (setf (nth pos entries)
                      (plist-put (nth pos entries) :drop elff--graph-drop)))
              (let ((at (1+ pos)))
                (while (and (nth at entries) (elff-graph--pad-label (nth at entries)))
                  (cl-incf at))
                (setq entries (append (take at entries) new (nthcdr at entries)))))))))
    (elff--entries-put cmd entries)
    (when restored
      (elff-fit-entries cmd media-list))
    cmd))

;;;; Warnings

(defun elff-graph-warnings (cmd media-list)
  "Return a list of warnings for the graph outputs of CMD.
A warning for a type tells that the output keeps a graph output of
that type.  The output also keeps the source stream of that graph
output.  Usually the graph drops this source stream.  The warning
gives the number of kept entries of the type after
`elff-streams-resolve' with MEDIA-LIST.  MEDIA-LIST has one media
structure for each input.  Each type gets one warning at most."
  (let* ((graph (elff-cmd-graph cmd))
         (kept (cl-remove-if
                (lambda (e) (plist-get e :drop))
                (elff-cmd-entries (car (elff-streams-resolve cmd media-list)))))
         (types nil))
    (dolist (e kept)
      (let* ((label (elff-graph--pad-label e))
             (spec (and label (elff-graph--replaced graph label))))
        (when (and spec (elff-graph--stream-index kept spec))
          (cl-pushnew (elff-entry-type e) types))))
    (cl-loop for type in '(video audio)
             when (memq type types)
             collect (format "The output gets %d %s streams."
                             (cl-count type kept :key #'elff-entry-type)
                             type))))

(provide 'elff-graph)
;;; elff-graph.el ends here
