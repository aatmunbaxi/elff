;;; elff-streams.el --- Stream entries of an output  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The streams of an output are a list of entries.  One entry is one
;; output stream.  An entry is a plist with these keys:
;;
;;   :source       the stream: "N:T:K", "N:T:K?", "N:T", "N:T?", or "[L]"
;;   :drop         nil (kept), t (the user dropped it), or a reason string
;;   :opts         an option alist with no stream specifier
;;   :filters      a filter chain for this stream
;;   :tags         a metadata alist
;;   :disposition  a subset of (default forced)
;;
;; In a source, T is one of v, a, s, d, and t.  "[L]" is a pad of the
;; filter graph.  The first letter of L gives the type.
;;
;; The functions in this file are pure.  A setter changes the command
;; and returns it.  If the change is not possible, the setter signals a
;; `user-error' and does not change the command.

;;; Code:

(require 'cl-lib)
(require 'elff-model)
(require 'elff-probe)

;;;; Entries

(defun elff-entry-new (source)
  "Return a new entry for SOURCE with no settings."
  (list :source source :drop nil :opts nil :filters nil
        :tags nil :disposition nil))

(defconst elff--entry-types
  '(("v" . video) ("a" . audio) ("s" . subtitle) ("d" . data)
    ("t" . attachment))
  "The stream type for each letter of a stream specifier.")

(defun elff-entry-type (entry)
  "Return the stream type of ENTRY, or nil if the source has no type.
The type is `video', `audio', `subtitle', `data', or `attachment'."
  (let ((source (plist-get entry :source)))
    (when (or (string-match "\\`[0-9]+:\\([vasdt]\\)\\(?:[:?]\\|\\'\\)" source)
              (string-match "\\`\\[\\([va]\\)" source))
      (cdr (assoc (match-string 1 source) elff--entry-types)))))

(defun elff-entry-input (entry)
  "Return the input number of ENTRY, or nil for a pad of the graph."
  (let ((source (plist-get entry :source)))
    (when (string-match "\\`\\([0-9]+\\):" source)
      (string-to-number (match-string 1 source)))))

(defun elff--stream-entry (stream source)
  "Return a new entry with SOURCE for the input stream STREAM.
The entry of a cover image copies the stream.  Thus the video encoder
of the output does not encode it again.  The entry of an image subtitle
copies the stream too.  No text encoder can encode an image subtitle."
  (let ((entry (elff-entry-new source)))
    (if (or (elff-stream-cover-p stream)
            (and (eq (elff-stream-type stream) 'subtitle)
                 (elff-stream-bitmap-p stream)))
        (plist-put entry :opts (list (cons "c" "copy")))
      entry)))

(defun elff-entries-for-media (media)
  "Return one entry for each stream of MEDIA, in stream order.
The entry of a cover image or an image subtitle copies the stream."
  (mapcar (lambda (s) (elff--stream-entry s (elff-stream-spec s)))
          (elff-media-streams media)))

;;;; Entries of a command

(defun elff-cmd-entries (cmd)
  "Return the entries of the first output of CMD."
  (elff-output-streams (car (elff-cmd-outputs cmd))))

(defun elff--entries-put (cmd entries)
  "Set the entries of the first output of CMD to ENTRIES and return CMD."
  (setf (elff-output-streams (car (elff-cmd-outputs cmd))) entries)
  cmd)

(defun elff--entry-check (cmd index)
  "Signal a `user-error' if CMD has no entry INDEX.
INDEX starts at 0."
  (unless (and (natnump index) (< index (length (elff-cmd-entries cmd))))
    (user-error "The output has no stream %s"
                (if (natnump index) (1+ index) index))))

(defun elff--entries-map (cmd fn)
  "Return copies of the entries of CMD, each changed by FN.
FN takes the index and a copy of the entry.  It returns the new entry."
  (let ((i -1))
    (mapcar (lambda (e) (funcall fn (cl-incf i) (copy-tree e)))
            (elff-cmd-entries cmd))))

(defconst elff--graph-entry-refusal
  "A graph output cannot be copied or dropped.  Remove its filter step instead"
  "The error text for a copy or a drop of a graph output.")

(defun elff--graph-source-p (entry)
  "Return non-nil if ENTRY is a pad of the filter graph."
  (string-prefix-p "[" (plist-get entry :source)))

(defun elff-entry-set (cmd index key value)
  "Set KEY of the entry INDEX of CMD to VALUE and return CMD.
INDEX starts at 0.  KEY is `:opts', `:tags', `:filters', or `:drop'.
For `:opts' and `:tags', VALUE is (NAME . VAL).  A nil VAL removes
NAME.  Signal a `user-error' if CMD has no entry INDEX, or if KEY is
`:drop' and the entry is a graph output."
  (elff--entry-check cmd index)
  (when (and (eq key :drop)
             (elff--graph-source-p (nth index (elff-cmd-entries cmd))))
    (user-error "%s" elff--graph-entry-refusal))
  (unless (memq key '(:opts :tags :filters :drop))
    (error "Unknown entry key %s" key))
  (elff--entries-put
   cmd
   (elff--entries-map
    cmd
    (lambda (i e)
      (if (/= i index)
          e
        (plist-put e key
                   (if (memq key '(:opts :tags))
                       (let ((alist (plist-get e key)))
                         (if (cdr value)
                             (elff-opt-set alist (car value) (cdr value))
                           (elff-opt-del alist (car value))))
                     value)))))))

(defun elff--entry-flag (entry word flag)
  "Return ENTRY with WORD in its disposition if FLAG is non-nil.
If FLAG is nil, the disposition of ENTRY does not have WORD."
  (let ((words (remq word (plist-get entry :disposition))))
    (plist-put entry :disposition
               (if flag
                   (cl-remove-if-not (lambda (w) (or (eq w word) (memq w words)))
                                     '(default forced))
                 words))))

(defun elff-entry-set-default (cmd index flag)
  "Set the default flag of the entry INDEX of CMD to FLAG and return CMD.
If FLAG is non-nil, the other entries of the same type lose their
default flag.  Signal a `user-error' if CMD has no entry INDEX."
  (elff--entry-check cmd index)
  (let ((type (elff-entry-type (nth index (elff-cmd-entries cmd)))))
    (elff--entries-put
     cmd
     (elff--entries-map
      cmd
      (lambda (i e)
        (cond ((= i index) (elff--entry-flag e 'default flag))
              ((and flag (eq (elff-entry-type e) type))
               (elff--entry-flag e 'default nil))
              (t e)))))))

(defun elff-entry-set-forced (cmd index flag)
  "Set the forced flag of the entry INDEX of CMD to FLAG and return CMD.
Signal a `user-error' if CMD has no entry INDEX."
  (elff--entry-check cmd index)
  (elff--entries-put
   cmd
   (elff--entries-map
    cmd (lambda (i e) (if (= i index) (elff--entry-flag e 'forced flag) e)))))

(defun elff-entry-move (cmd from to)
  "Move the entry FROM of CMD to the position TO and return CMD.
FROM and TO start at 0.  Signal a `user-error' if CMD has no entry
FROM or no entry TO."
  (elff--entry-check cmd from)
  (elff--entry-check cmd to)
  (let* ((entries (copy-tree (elff-cmd-entries cmd)))
         (entry (nth from entries))
         (rest (append (take from entries) (nthcdr (1+ from) entries))))
    (elff--entries-put cmd (append (take to rest) (list entry) (nthcdr to rest)))))

(defun elff-entry-duplicate (cmd index)
  "Add a copy of the entry INDEX of CMD right after it and return CMD.
The copy has the source of the entry and no settings.  Signal a
`user-error' if CMD has no entry INDEX or if the entry is a graph output."
  (elff--entry-check cmd index)
  (when (elff--graph-source-p (nth index (elff-cmd-entries cmd)))
    (user-error "%s" elff--graph-entry-refusal))
  (let ((entries (copy-tree (elff-cmd-entries cmd))))
    (elff--entries-put
     cmd
     (append (take (1+ index) entries)
             (list (elff-entry-new (plist-get (nth index entries) :source)))
             (nthcdr (1+ index) entries)))))

(defun elff-entry-output-number (cmd index)
  "Return the output stream specifier of the entry INDEX of CMD.
The value is a string such as \"a:1\".  The number is the count of the
kept entries of the same type before INDEX.  Return nil if the output
drops the entry or if the entry has no type."
  (let* ((entries (elff-cmd-entries cmd))
         (entry (nth index entries))
         (type (and entry (elff-entry-type entry))))
    (when (and type (not (plist-get entry :drop)))
      (format "%s:%d"
              (car (rassq type elff--entry-types))
              (cl-count-if (lambda (e) (and (not (plist-get e :drop))
                                            (eq (elff-entry-type e) type)))
                           (take index entries))))))

;;;; Resolve

(defun elff--entry-of-stream (entry source)
  "Return a copy of ENTRY with the source SOURCE."
  (plist-put (copy-tree entry) :source source))

(defun elff--resolve-entry (entry media-list)
  "Return the concrete entries for ENTRY and the files of MEDIA-LIST.
The value is (ENTRIES . NOTE).  NOTE is a string if a stream that ENTRY
must have is missing, and nil if not.  An optional entry and a dropped
entry give no note.  An entry for an input that has no media in
MEDIA-LIST does not change."
  (let* ((source (plist-get entry :source))
         (base (string-remove-suffix "?" source))
         (note (unless (or (string-suffix-p "?" source) (plist-get entry :drop))
                 (format "%s is missing" base)))
         (media (and (elff-entry-input entry)
                     (nth (elff-entry-input entry) media-list)))
         (type (elff-entry-type entry))
         (streams (and media
                       (cl-remove-if-not
                        (lambda (s) (eq (elff-stream-type s) type))
                        (elff-media-streams media)))))
    (cond
     ((not media) (list (list entry)))
     ((string-match-p "\\`[0-9]+:[vasdt]\\'" base)
      (cons (mapcar (lambda (s)
                      (elff--entry-of-stream
                       entry (format "%s:%d" base (elff-stream-type-index s))))
                    streams)
            (and (not streams) note)))
     ((string-match "\\`[0-9]+:[vasdt]:\\([0-9]+\\)\\'" base)
      (if (nth (string-to-number (match-string 1 base)) streams)
          (list (list (elff--entry-of-stream entry base)))
        (cons nil note)))
     (t (list (list entry))))))

(defun elff--resolve-others (entries output media)
  "Return ENTRIES with an entry for each other stream of MEDIA.
An other stream is a stream with no entry in ENTRIES.  The new entry of
an other stream goes after the last entry of its type.  A new entry of
a cover image copies the stream, as in `elff-entries-for-media'.  The
function skips the types in the drop-others list of the output OUTPUT,
and streams of a type with no letter."
  (dolist (stream (and media (elff-media-streams media)))
    (let ((type (elff-stream-type stream))
          (spec (format "0:%s:%d"
                        (car (rassq (elff-stream-type stream) elff--entry-types))
                        (elff-stream-type-index stream))))
      (unless (or (not (rassq type elff--entry-types))
                  (memq type (elff-output-drop-others output))
                  (cl-find spec entries :key (lambda (e) (plist-get e :source))
                           :test #'equal))
        (let ((pos (cl-position type entries :key #'elff-entry-type
                                :from-end t)))
          (setq entries
                (let ((new (list (elff--stream-entry stream spec))))
                  (if pos
                      (append (take (1+ pos) entries) new (nthcdr (1+ pos) entries))
                    (append entries new))))))))
  entries)

(defun elff-streams-resolve (cmd media-list)
  "Return the entries of CMD resolved for the files of MEDIA-LIST.
MEDIA-LIST has one media structure for each input, in input order.
The value is (NEW . NOTES).  NEW is a copy of CMD with one concrete
entry for each output stream.  NOTES is a list of strings that tell
which streams are missing.  CMD does not change.

An entry for all streams of a type becomes one entry for each stream
of that type.  An optional entry stays only if the stream exists.  An
entry for a stream that does not exist goes away and adds a note.  Each
stream of input 0 with no entry gets an entry, unless its type is in
the drop-others list of the output."
  (let* ((new (elff-cmd-copy cmd))
         (out (car (elff-cmd-outputs new)))
         (notes nil)
         (entries nil))
    (when out
      (dolist (entry (elff-output-streams out))
        (let ((result (elff--resolve-entry entry media-list)))
          (setq entries (append entries (car result)))
          (when (cdr result)
            (push (cdr result) notes))))
      (setf (elff-output-streams out)
            (elff--resolve-others entries out (car media-list))))
    (cons new (nreverse notes))))

;;;; Outside inputs

(defun elff-media-input-kind (media)
  "Return the kind of the input file that MEDIA describes.
The kind is `metadata' if the format is \"ffmetadata\".  It is `image'
if the file has one video stream and no duration.  The format must
be an image format.  Else it is `media'."
  (let ((format (or (elff-media-format media) ""))
        (streams (elff-media-streams media)))
    (cond
     ((equal format "ffmetadata") 'metadata)
     ((and streams (null (cdr streams))
           (eq (elff-stream-type (car streams)) 'video)
           (or (string-suffix-p "_pipe" format) (equal format "image2"))
           (null (elff-media-duration media)))
      'image)
     (t 'media))))

(defun elff-add-input (cmd pattern media)
  "Add an outside input file to CMD and return CMD.
PATTERN is the file name pattern of the input.  MEDIA describes the
file.  The input number is the position of the new input.  The entries
for the streams of MEDIA go after all other entries.  A `metadata'
input has no entries.  The options of an `image' input have loop 1.
The entries of an `image' input start as dropped rows.  Thus the
output does not repeat the image for ever."
  (let* ((kind (elff-media-input-kind media))
         (n (length (elff-cmd-inputs cmd))))
    (setf (elff-cmd-inputs cmd)
          (append (elff-cmd-inputs cmd)
                  (list (make-elff-input
                         :file pattern :kind kind
                         :opts (and (eq kind 'image) (list (cons "loop" "1")))))))
    (unless (eq kind 'metadata)
      (elff--entries-put
       cmd
       (append (elff-cmd-entries cmd)
               (cl-loop for s in (elff-media-streams media)
                        for letter = (car (rassq (elff-stream-type s)
                                                 elff--entry-types))
                        when letter
                        collect (let ((entry (elff--stream-entry
                                              s (format "%d:%s:%d" n letter
                                                        (elff-stream-type-index s)))))
                                 (if (eq kind 'image)
                                     (plist-put entry :drop t)
                                   entry))))))
    cmd))

(defun elff--shift-label (label removed)
  "Return LABEL with its input number lowered if it follows REMOVED.
LABEL is a stream specifier such as \"3:v:0\".  Other labels stay."
  (if (string-match "\\`\\([0-9]+\\):" label)
      (let ((n (string-to-number (match-string 1 label))))
        (if (> n removed)
            (concat (number-to-string (1- n)) (substring label (match-end 1)))
          label))
    label))

(defun elff-remove-input (cmd n)
  "Remove the outside input N from CMD and return CMD.
N is at least 1.  The entries of the input go away.  The sources of the
entries and the labels of the graph for later inputs change to the new
input numbers.  Signal a `user-error' if a step of the filter graph
reads the input."
  (unless (and (natnump n) (>= n 1) (< n (length (elff-cmd-inputs cmd))))
    (user-error "The command has no outside input %s" n))
  (dolist (step (elff-cmd-graph cmd))
    (when (cl-some (lambda (label)
                     (string-prefix-p (format "%d:" n) label))
                   (elff-chain-in step))
      (user-error "The filter graph uses input %d.  Remove those filters first"
                  n)))
  (setf (elff-cmd-inputs cmd) (append (take n (elff-cmd-inputs cmd))
                                      (nthcdr (1+ n) (elff-cmd-inputs cmd))))
  (dolist (step (elff-cmd-graph cmd))
    (setf (elff-chain-in step)
          (mapcar (lambda (l) (elff--shift-label l n)) (elff-chain-in step))))
  (elff--entries-put
   cmd
   (mapcar (lambda (e) (plist-put e :source (elff--shift-label
                                             (plist-get e :source) n)))
           (cl-remove-if (lambda (e) (eql (elff-entry-input e) n))
                         (elff-cmd-entries cmd)))))

(defun elff-set-input-opt (cmd n name value)
  "Set the option NAME of the input N of CMD to VALUE and return CMD.
NAME is \"itsoffset\" or \"sub_charenc\".  A nil VALUE removes the
option.  Signal a `user-error' for another NAME or if CMD has no input N."
  (unless (member name '("itsoffset" "sub_charenc"))
    (user-error "The option %s is not an input option" name))
  (let ((in (nth n (elff-cmd-inputs cmd))))
    (unless in
      (user-error "The command has no input %s" n))
    (setf (elff-input-opts in)
          (if value
              (elff-opt-set (elff-input-opts in) name value)
            (elff-opt-del (elff-input-opts in) name))))
  cmd)

(provide 'elff-streams)
;;; elff-streams.el ends here
