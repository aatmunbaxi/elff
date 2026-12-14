;;; elff-stream-menu.el --- Stream table and stream submenus  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives the stream table of the main menu and the submenu
;; of each row.  The table starts with three default rows: v for all
;; video streams, a for all audio streams, and s for all subtitle
;; streams.  Then each entry of the output has one row.  The row number
;; is the index of the entry plus 1.
;;
;; The keys v, a, s, and 1 to 9 open the submenu of a row.  If the
;; output has more than 9 entries, the key # reads a row number.
;;
;; The scope of the submenu is (SESSION . TARGET).  TARGET is a type
;; symbol for a default row, or the index of an entry, from 0.  A field
;; of the submenu shows the value of the entry.  If the entry has no
;; value, the field shows the value of the default row in the form
;; "(default: VALUE)".

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'elff-model)
(require 'elff-render)
(require 'elff-probe)
(require 'elff-streams)
(require 'elff-tasks)
(require 'elff-graph)
(require 'elff-complete)
(require 'elff-menu)
(require 'elff-filter-menu)

;;;; Table lines

(defconst elff--row-names
  '((video . "all video") (audio . "all audio") (subtitle . "all subs"))
  "The name of the default row of each stream type.")

(defconst elff--encoding-opts '("c" "b" "crf" "preset" "tune" "pix_fmt" "ac" "ar")
  "The option names that have their own field in the stream submenu.")

(defun elff--words (words)
  "Return the strings in WORDS that are not empty, joined with spaces."
  (string-join (cl-remove-if (lambda (w) (or (null w) (string-empty-p w))) words)
               " "))

(defun elff--type-opt-name (type name)
  "Return the name of the output option NAME for the defaults of TYPE.
The options \"c\" and \"b\" get the letter of TYPE, for example
\"b:a\".  Other options keep their name."
  (if (member name '("c" "b"))
      (format "%s:%s" name (car (rassq type elff--entry-types)))
    name))

(defun elff--type-default (out type name)
  "Return the default value of the option NAME for TYPE in the output OUT."
  (elff-opt-get (elff-output-opts out) (elff--type-opt-name type name)))

(defun elff--codec-text (codec crf bitrate)
  "Return the text for the encoder CODEC, the quality CRF, and BITRATE.
Each value can be nil."
  (elff--words (list codec (and crf (concat "crf " crf)) bitrate)))

(defun elff--filters-text (text chain)
  "Return TEXT with the names of the filters in CHAIN after it."
  (if chain
      (format "%s, filters: %s" text (mapconcat #'car chain ", "))
    text))

(defun elff--default-codec-text (out type)
  "Return the encoder, quality, and bitrate text of TYPE in the output OUT.
Return an empty string if TYPE has none of them."
  (elff--codec-text (elff--type-default out type "c")
                    (and (eq type 'video) (elff-opt-get (elff-output-opts out) "crf"))
                    (elff--type-default out type "b")))

(defun elff--default-row-line (session type)
  "Return the line of the default row of TYPE in SESSION.
An example is \" a  all audio   → libopus 128k, filters: loudnorm\".
If TYPE has no encoder, the line shows \"(container default)\"."
  (let ((out (elff--output session)))
    (format " %s  %-11s → %s"
            (car (rassq type elff--entry-types))
            (alist-get type elff--row-names)
            (elff--filters-text
             (elff--codec-text
              (or (elff--type-default out type "c") "(container default)")
              (and (eq type 'video) (elff-opt-get (elff-output-opts out) "crf"))
              (elff--type-default out type "b"))
             (and (memq type '(video audio)) (elff--output-filters out type))))))

(defun elff--entry-settings-text (out entry)
  "Return the settings text of ENTRY in the output OUT.
This is the text after the arrow in the row of ENTRY."
  (let* ((opts (plist-get entry :opts))
         (filters (plist-get entry :filters))
         (type (elff-entry-type entry))
         (drop (plist-get entry :drop))
         (all (format "(%s)" (or (alist-get type elff--row-names) "no defaults"))))
    (cond
     ((eq drop t) "dropped")
     (drop (format "dropped: %s" drop))
     ((or opts filters)
      (elff--filters-text
       (elff--words
        (cons (elff--codec-text (elff-opt-get opts "c") (elff-opt-get opts "crf")
                                (elff-opt-get opts "b"))
              (mapcar (lambda (o)
                        (unless (member (car o) '("c" "crf" "b"))
                          (format "%s=%s" (car o) (cdr o))))
                      opts)))
       filters))
     ((memq type '(attachment data)) "copy")
     ((elff--graph-entry-p entry)
      (elff--words (list (elff--default-codec-text out type) all)))
     (t all))))

(defun elff--entry-about (session entry)
  "Return the text that describes the stream of ENTRY in SESSION.
For an input stream, the text has the language, the format, and the
title.  For a pad of the filter graph, the text names the filter."
  (let ((cmd (elff-session-cmd session))
        (media (elff-session-media session)))
    (if-let* ((label (elff-graph--pad-label entry)))
        (or (plist-get (cl-find label (elff-graph-pads cmd media)
                                :key (lambda (p) (plist-get p :label))
                                :test #'equal)
                       :text)
            "")
      (let ((stream (elff--entry-stream entry media))
            (title (elff--entry-tag session entry "title")))
        (elff--words (list (elff--entry-language session entry)
                           (and stream (elff-stream-summary stream))
                           (and title (format "\"%s\"" title))))))))

(defun elff--entry-line (session index)
  "Return the table line of the entry INDEX of SESSION.
INDEX starts at 0.  The line of a dropped entry has the face `shadow'."
  (let* ((cmd (elff-session-cmd session))
         (entry (nth index (elff-cmd-entries cmd)))
         (line (format "%2d  %-3s  %-5s  %s  → %s"
                       (1+ index)
                       (or (elff-entry-output-number cmd index) "--")
                       (plist-get entry :source)
                       (elff--entry-about session entry)
                       (elff--entry-settings-text (elff--output session) entry))))
    (if (plist-get entry :drop)
        (propertize line 'face 'shadow)
      line)))

(defun elff--stream-table-lines (session)
  "Return the lines of the stream table of SESSION.
The default rows of video, audio, and subtitles come first.  Then each
entry of the output has one line."
  (append (mapcar (lambda (type) (elff--default-row-line session type))
                  '(video audio subtitle))
          (cl-loop for i below (length (elff-cmd-entries (elff-session-cmd session)))
                   collect (elff--entry-line session i))))

;;;; Table in the main menu

(defconst elff--row-keys '("v" "a" "s" "1" "2" "3" "4" "5" "6" "7" "8" "9")
  "The keys of the rows of the stream table, in row order.")

(defun elff--row-target (session key)
  "Return the target of the row with KEY in the stream table of SESSION.
KEY is \"v\", \"a\", \"s\", or a row number as a string.  Signal a
`user-error' if SESSION has no entry with that number."
  (pcase key
    ("v" 'video)
    ("a" 'audio)
    ("s" 'subtitle)
    (_ (let ((index (1- (string-to-number key))))
         (elff--target-entry (elff--output session) index)
         index))))

(defun elff--key-line (line key)
  "Return LINE with the face `transient-key' on KEY at its start."
  (let ((line (copy-sequence line))
        (pos (string-search key line)))
    (put-text-property pos (+ pos (length key)) 'face 'transient-key line)
    line))

(defun elff--stream-table-children (_children)
  "Return the suffixes of the stream table of the main menu.
Each of the first rows is a suffix with a key from `elff--row-keys'.
The other rows are text.  If the table has more rows than keys, the
last suffix reads a row number."
  (let* ((lines (elff--stream-table-lines (elff--scope)))
         (n (length elff--row-keys)))
    (transient-parse-suffixes
     'elff
     (append
      (cl-loop for line in lines
               for i from 0
               collect (if (< i n)
                           (let ((key (nth i elff--row-keys)))
                             (list key (elff--key-line line key)
                                   'elff--do-stream-row
                                   :format "%d"
                                   :transient 'transient--do-recurse))
                         (list :info line :format "%d")))
      (when (> (length lines) n)
        (list (list "#" "Open a stream by number" 'elff--do-stream-number
                    :transient 'transient--do-recurse)))))))

(defun elff--open-row (session key)
  "Open the submenu of the row with KEY in the stream table of SESSION.
Show a `user-error' as a message."
  (condition-case err
      (transient-setup 'elff-stream-menu nil nil
                       :scope (cons session (elff--row-target session key)))
    (user-error (message "%s" (error-message-string err)))))

(defun elff--do-stream-row ()
  "Open the submenu of the row of the key that the user typed."
  (interactive)
  (elff--open-row (elff--scope) (oref (transient-suffix-object) key)))

(defun elff--do-stream-number ()
  "Read a row number and open the submenu of that row."
  (interactive)
  (elff--open-row (elff--scope)
                  (number-to-string (read-number "Stream number: "))))

;;;; Scope of the submenu

(defun elff--stream-scope ()
  "Return the scope (SESSION . TARGET) of the stream submenu."
  (transient-scope 'elff-stream-menu))

(defun elff--scope-cmd (scope)
  "Return the command of the session in SCOPE."
  (elff-session-cmd (car scope)))

(defun elff--scope-type (scope)
  "Return the stream type of the target in SCOPE."
  (elff--target-type (car scope) (cdr scope)))

(defun elff--scope-entry (scope)
  "Return the entry of the target in SCOPE, or nil for a type."
  (let ((target (cdr scope)))
    (and (integerp target)
         (elff--target-entry (elff--output (car scope)) target))))

(defun elff--scope-stream (scope)
  "Return the input stream of the entry in SCOPE, or nil."
  (let ((entry (elff--scope-entry scope)))
    (and entry (elff--entry-stream entry (elff-session-media (car scope))))))

;;;; Predicates for the submenu

(defun elff--stream-entry-p ()
  "Return non-nil if the stream submenu edits one entry."
  (integerp (cdr (elff--stream-scope))))

(defun elff--stream-plain-entry-p ()
  "Return non-nil if the stream submenu edits an entry of an input stream.
The entry of a graph output cannot be dropped or copied."
  (let ((entry (elff--scope-entry (elff--stream-scope))))
    (and (elff--stream-entry-p) entry (not (elff--graph-source-p entry)))))

(defun elff--stream-copyable-p ()
  "Return non-nil if the stream submenu can copy its entry.
The entry must be a plain entry of a video, audio, or subtitle stream."
  (and (elff--stream-plain-entry-p) (elff--stream-encoding-p)))

(defun elff--stream-type-p ()
  "Return non-nil if the stream submenu edits a default row."
  (symbolp (cdr (elff--stream-scope))))

(defun elff--stream-encoding-p ()
  "Return non-nil if the target of the stream submenu has an encoder.
Video, audio, and subtitle streams have an encoder."
  (memq (elff--scope-type (elff--stream-scope)) '(video audio subtitle)))

(defun elff--stream-video-p ()
  "Return non-nil if the target of the stream submenu is video."
  (eq (elff--scope-type (elff--stream-scope)) 'video))

(defun elff--stream-audio-p ()
  "Return non-nil if the target of the stream submenu is audio."
  (eq (elff--scope-type (elff--stream-scope)) 'audio))

(defun elff--stream-bitrate-p ()
  "Return non-nil if the target of the stream submenu has a bitrate field."
  (memq (elff--scope-type (elff--stream-scope)) '(video audio)))

(defun elff--stream-subtitle-entry-p ()
  "Return non-nil if the stream submenu edits a subtitle entry."
  (and (elff--stream-entry-p)
       (eq (elff--scope-type (elff--stream-scope)) 'subtitle)))

(defun elff--stream-filters-p ()
  "Return non-nil if the target of the stream submenu can have filters.
Video and audio targets can have filters.  A stream from the filter
graph and a cover image cannot."
  (let* ((scope (elff--stream-scope))
         (entry (elff--scope-entry scope))
         (stream (elff--scope-stream scope)))
    (and (memq (elff--scope-type scope) '(video audio))
         (not (and entry (elff--graph-entry-p entry)))
         (not (and stream (elff-stream-cover-p stream))))))

(defun elff--stream-size-p ()
  "Return non-nil if the target of the stream submenu has size fields.
The size is a scale filter.  Thus the target must be video and must
be able to have filters."
  (and (elff--stream-video-p) (elff--stream-filters-p)))

;;;; Field class and helpers

(defclass elff-stream-field (elff-field) ()
  "A field of the stream submenu.
Its getter, setter, and reader take the scope (SESSION . TARGET).")

(cl-defmethod elff--field-scope ((_obj elff-stream-field))
  "Return the scope of the stream submenu."
  (elff--stream-scope))

(defmacro elff--define-stream-field (name description &rest slots)
  "Define the stream field NAME with DESCRIPTION and the slot values SLOTS."
  (declare (indent 2))
  `(transient-define-infix ,name ()
     ,(format "Set the %s of the stream or of the stream type."
              (downcase description))
     :class 'elff-stream-field
     :description ,description
     ,@slots))

(defun elff--stream-opt (scope name)
  "Return the text of the option NAME of the target in SCOPE, or nil.
For a type, this is the default value.  For an entry, this is the value
of the entry, or the default value in the form \"(default: VALUE)\"."
  (let* ((target (cdr scope))
         (out (elff--output (car scope)))
         (default (elff--type-default out (elff--scope-type scope) name)))
    (if (symbolp target)
        default
      (or (elff-opt-get (plist-get (elff--scope-entry scope) :opts) name)
          (and default (format "(default: %s)" default))))))

(defun elff--stream-copied-p (scope)
  "Return non-nil if the effective encoder of the target in SCOPE is copy.
Fast trim copies a stream that has no encoder."
  (equal (or (elff-target-codec (elff--scope-cmd scope) (cdr scope))
             (elff-opt-get (elff-output-opts (elff--output (car scope))) "c"))
         "copy"))

(defun elff--stream-check-encoding (scope)
  "Signal a `user-error' if the output copies the target in SCOPE."
  (when (elff--stream-copied-p scope)
    (user-error "This stream is copied.  Select an encoder first")))

(defun elff--stream-encoding-opt (scope name)
  "Return the text of the encoding option NAME in SCOPE.
If the output copies the target, return \"(copy)\"."
  (if (elff--stream-copied-p scope)
      "(copy)"
    (elff--stream-opt scope name)))

(defun elff--stream-encoder (scope)
  "Return the effective encoder of the target in SCOPE.
If the target has no encoder, return the default encoder of the
container.  Signal a `user-error' if the output copies the target, or if
Emacs finds no encoder."
  (elff--stream-check-encoding scope)
  (let ((type (elff--scope-type scope)))
    (or (elff-target-codec (elff--scope-cmd scope) (cdr scope))
        (let ((muxer (elff--session-muxer (car scope))))
          (and muxer (elff-default-encoder muxer type)))
        (user-error "Select a %s encoder first" type))))

(defun elff--stream-set-opt (scope name value)
  "Set the option NAME of the target in SCOPE to VALUE."
  (elff-set-target-opt (elff--scope-cmd scope) (cdr scope) name value))

(defun elff--stream-other-opts (scope)
  "Return the encoder options of the target in SCOPE as one string.
These are the options with no field of their own."
  (let ((opts (if (elff--scope-entry scope)
                  (plist-get (elff--scope-entry scope) :opts)
                (cl-remove-if (lambda (o) (or (string-search ":" (car o))
                                              (equal (car o) "f")))
                              (elff-output-opts (elff--output (car scope)))))))
    (elff--words (mapcar (lambda (o)
                           (unless (member (car o) elff--encoding-opts)
                             (format "%s=%s" (car o) (cdr o))))
                         opts))))

(defun elff--stream-read-number (scope prompt)
  "Read a number with PROMPT for the target in SCOPE.
Signal a `user-error' if the output copies the target."
  (elff--stream-check-encoding scope)
  (elff--read-number prompt))

(defun elff--stream-read-text (scope prompt)
  "Read a text with PROMPT for the target in SCOPE.
Signal a `user-error' if the output copies the target."
  (elff--stream-check-encoding scope)
  (elff--blank-nil (read-string prompt)))

;;;; Encoding fields

(elff--define-stream-field elff--s-codec "Codec"
  :getter (lambda (sc) (elff--stream-opt sc "c"))
  :setter (lambda (sc v)
            (let ((cmd (elff--scope-cmd sc)))
              (elff-set-target-codec cmd (cdr sc) v)
              ;; The automatic drops depend on the encoder.
              (elff-fit-entries cmd (elff-session-media (car sc)))))
  :read-fn (lambda (sc)
             (elff--blank-nil
              (elff-read-encoder (elff--scope-type sc)
                                 (elff--session-muxer (car sc))))))

(elff--define-stream-field elff--s-encoder-option "Encoder option"
  :getter (lambda (sc) (if (elff--stream-copied-p sc)
                           "(copy)"
                         (elff--stream-other-opts sc)))
  :setter (lambda (sc v) (elff--stream-set-opt sc (car v) (cdr v)))
  :read-fn (lambda (sc)
             (let* ((enc (elff--stream-encoder sc))
                    (name (elff-read-encoder-option enc)))
               (cons name (elff--blank-nil
                           (elff-read-option-value enc name))))))

(elff--define-stream-field elff--s-quality "CRF quality"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "crf"))
  :setter (lambda (sc v)
            (elff--stream-set-opt sc "crf" v)
            ;; A quality and a bitrate do not go together.
            (when v (elff--stream-set-opt sc "b" nil)))
  :read-fn (lambda (sc)
             (elff--stream-read-number
              sc "CRF (a lower number gives a better quality, empty to remove): ")))

(elff--define-stream-field elff--s-bitrate "Bitrate"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "b"))
  :setter (lambda (sc v)
            (elff--stream-set-opt sc "b" v)
            (when (and v (eq (elff--scope-type sc) 'video))
              (elff--stream-set-opt sc "crf" nil)))
  :read-fn (lambda (sc)
             (elff--stream-read-text
              sc "Bitrate (for example 2M or 128k, empty to remove): ")))

(elff--define-stream-field elff--s-preset "Encoder preset"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "preset"))
  :setter (lambda (sc v) (elff--stream-set-opt sc "preset" v))
  :read-fn (lambda (sc) (elff--blank-nil
                         (elff-read-option-value
                          (elff--stream-encoder sc) "preset"))))

(elff--define-stream-field elff--s-tune "Encoder tune"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "tune"))
  :setter (lambda (sc v) (elff--stream-set-opt sc "tune" v))
  :read-fn (lambda (sc) (elff--blank-nil
                         (elff-read-option-value
                          (elff--stream-encoder sc) "tune"))))

(elff--define-stream-field elff--s-pix-fmt "Pixel format"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "pix_fmt"))
  :setter (lambda (sc v) (elff--stream-set-opt sc "pix_fmt" v))
  :read-fn (lambda (sc)
             (elff--stream-read-text
              sc "Pixel format (for example yuv420p10le, empty to remove): ")))

(elff--define-stream-field elff--s-channels "Channels"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "ac"))
  :setter (lambda (sc v) (elff--stream-set-opt sc "ac" v))
  :read-fn (lambda (sc)
             (elff--stream-read-number
              sc "Number of channels (for example 2, empty to remove): ")))

(elff--define-stream-field elff--s-sample-rate "Sample rate"
  :getter (lambda (sc) (elff--stream-encoding-opt sc "ar"))
  :setter (lambda (sc v) (elff--stream-set-opt sc "ar" v))
  :read-fn (lambda (sc)
             (elff--stream-read-number
              sc "Sample rate in Hz (for example 48000, empty to remove): ")))

(defun elff--stream-filters-description ()
  "Return the description of the filters suffix of the stream submenu."
  (let ((scope (elff--stream-scope)))
    (cond ((elff--stream-copied-p scope) "Filters (copy)")
          ((elff-target-chain (elff--scope-cmd scope) (cdr scope))
           (format "Filters: %s"
                   (mapconcat #'car (elff-target-chain (elff--scope-cmd scope)
                                                       (cdr scope))
                              ", ")))
          (t "Filters"))))

(transient-define-suffix elff--stream-do-filters ()
  "Open the filter chain menu for the target of the stream submenu."
  :description #'elff--stream-filters-description
  :transient 'transient--do-recurse
  (interactive)
  (let ((scope (elff--stream-scope)))
    (condition-case err
        (progn
          (elff--stream-check-encoding scope)
          (transient-setup (if (eq (elff--scope-type scope) 'video)
                               'elff-video-filters
                             'elff-audio-filters)
                           nil nil :scope (cons (car scope) (cdr scope))))
      (user-error (message "%s" (error-message-string err))))))

;;;; Size fields

(defun elff--stream-scale-arg (scope key)
  "Return the value of KEY in the scale filter of the target in SCOPE."
  (cdr (assoc key (cdr (assoc "scale" (elff-target-chain (elff--scope-cmd scope)
                                                         (cdr scope)))))))

(defun elff--stream-set-scale-arg (scope key value)
  "Set KEY of the scale filter of the target in SCOPE to VALUE.
KEY is \"w\" or \"h\".  If both values become nil, remove the filter."
  (let ((w (if (equal key "w") value (elff--stream-scale-arg scope "w")))
        (h (if (equal key "h") value (elff--stream-scale-arg scope "h"))))
    (elff-set-scale (elff--scope-cmd scope) (cdr scope) w h)))

(defun elff--read-size (prompt)
  "Read a size with PROMPT and return it as a string, or nil if empty.
A size is a whole number.  The value -2 keeps the aspect ratio."
  (let ((value (elff--blank-nil (read-string prompt))))
    (when (and value (not (string-match-p "\\`-?[0-9]+\\'" value)))
      (user-error "The size %s is not valid.  Use a whole number, or -2" value))
    value))

(elff--define-stream-field elff--s-width "Width"
  :getter (lambda (sc) (if (elff--stream-copied-p sc)
                           "(copy)"
                         (elff--stream-scale-arg sc "w")))
  :setter (lambda (sc v) (elff--stream-set-scale-arg sc "w" v))
  :read-fn (lambda (sc)
             (elff--stream-check-encoding sc)
             (elff--read-size "Width in pixels (-2 keeps the aspect ratio): ")))

(elff--define-stream-field elff--s-height "Height"
  :getter (lambda (sc) (if (elff--stream-copied-p sc)
                           "(copy)"
                         (elff--stream-scale-arg sc "h")))
  :setter (lambda (sc v) (elff--stream-set-scale-arg sc "h" v))
  :read-fn (lambda (sc)
             (elff--stream-check-encoding sc)
             (elff--read-size "Height in pixels (-2 keeps the aspect ratio): ")))

(defun elff--stream-quick-scale (height)
  "Scale the target of the stream submenu to HEIGHT.
Keep the aspect ratio.  If HEIGHT is nil, remove the scale filter."
  (let ((scope (elff--stream-scope)))
    (condition-case err
        (progn
          (elff--stream-check-encoding scope)
          (elff-set-scale (elff--scope-cmd scope) (cdr scope)
                          (and height "-2") height))
      (user-error (message "%s" (error-message-string err))))))

(transient-define-suffix elff--stream-do-1080 ()
  "Scale the video to a height of 1080 pixels."
  :description "1080p" :transient t
  (interactive) (elff--stream-quick-scale "1080"))

(transient-define-suffix elff--stream-do-720 ()
  "Scale the video to a height of 720 pixels."
  :description "720p" :transient t
  (interactive) (elff--stream-quick-scale "720"))

(transient-define-suffix elff--stream-do-480 ()
  "Scale the video to a height of 480 pixels."
  :description "480p" :transient t
  (interactive) (elff--stream-quick-scale "480"))

(transient-define-suffix elff--stream-do-2160 ()
  "Scale the video to a height of 2160 pixels."
  :description "2160p" :transient t
  (interactive) (elff--stream-quick-scale "2160"))

(transient-define-suffix elff--stream-do-original ()
  "Remove the scale filter.  The video keeps its original size."
  :description "Original size" :transient t
  (interactive) (elff--stream-quick-scale nil))

;;;; Entry fields

(defun elff--stream-tag (scope key)
  "Return the text of the tag KEY of the entry in SCOPE, or nil.
If the entry has no tag KEY, show the tag of its input stream in the
form \"(default: VALUE)\"."
  (let ((entry (elff--scope-entry scope)))
    (or (cdr (assoc key (plist-get entry :tags)))
        (let ((value (elff--entry-tag (car scope) entry key)))
          (and value (format "(default: %s)" value))))))

(defun elff--stream-flag-p (scope word)
  "Return non-nil if the entry in SCOPE has WORD in its disposition."
  (memq word (plist-get (elff--scope-entry scope) :disposition)))

(elff--define-stream-field elff--s-keep "Keep"
  :getter (lambda (sc)
            (let ((drop (plist-get (elff--scope-entry sc) :drop)))
              (cond ((null drop) "yes")
                    ((eq drop t) "no")
                    (t (format "no: %s" drop)))))
  :setter (lambda (sc v)
            (elff-entry-set (elff--scope-cmd sc) (cdr sc) :drop v))
  :read-fn (lambda (sc) (not (plist-get (elff--scope-entry sc) :drop))))

(elff--define-stream-field elff--s-language "Language"
  :getter (lambda (sc) (elff--stream-tag sc "language"))
  :setter (lambda (sc v)
            (elff-entry-set (elff--scope-cmd sc) (cdr sc) :tags (cons "language" v)))
  :read-fn (lambda (_sc)
             (elff--blank-nil
              (read-string "Language (a code such as eng, empty to remove): "))))

(elff--define-stream-field elff--s-title "Title"
  :getter (lambda (sc) (elff--stream-tag sc "title"))
  :setter (lambda (sc v)
            (elff-entry-set (elff--scope-cmd sc) (cdr sc) :tags (cons "title" v)))
  :read-fn (lambda (_sc)
             (elff--blank-nil (read-string "Title (empty to remove): "))))

(elff--define-stream-field elff--s-default "Default stream"
  :getter (lambda (sc) (and (elff--stream-flag-p sc 'default) "yes"))
  :setter (lambda (sc v)
            (elff-entry-set-default (elff--scope-cmd sc) (cdr sc) v))
  :read-fn (lambda (sc) (not (elff--stream-flag-p sc 'default))))

(elff--define-stream-field elff--s-forced "Forced"
  :getter (lambda (sc) (and (elff--stream-flag-p sc 'forced) "yes"))
  :setter (lambda (sc v)
            (elff-entry-set-forced (elff--scope-cmd sc) (cdr sc) v))
  :read-fn (lambda (sc) (not (elff--stream-flag-p sc 'forced))))

(transient-define-suffix elff--stream-do-duplicate ()
  "Add a copy of the stream right after it."
  :description "Duplicate" :transient t
  (interactive)
  (let ((scope (elff--stream-scope)))
    (elff-entry-duplicate (elff--scope-cmd scope) (cdr scope))
    (message "Stream %d is a copy of stream %d"
             (+ 2 (cdr scope)) (1+ (cdr scope)))))

(transient-define-suffix elff--stream-do-move ()
  "Move the stream to another row of the table."
  :description "Move" :transient t
  (interactive)
  (let* ((scope (elff--stream-scope))
         (count (length (elff-cmd-entries (elff--scope-cmd scope))))
         (pos (read-number (format "New row number (1 to %d): " count))))
    (condition-case err
        (progn
          (elff-entry-move (elff--scope-cmd scope) (cdr scope)
                           (if (integerp pos) (1- pos) -1))
          ;; The submenu follows the entry to its new row.
          (setcdr scope (1- pos)))
      (user-error (message "%s" (error-message-string err))))))

;;;; Type fields

(defun elff--set-keep-others (session type keep)
  "Make the output of SESSION keep the other streams of TYPE if KEEP.
An other stream is a stream of the input with no entry."
  (elff--update-output
   (elff-session-cmd session)
   (lambda (out)
     (let ((types (remq type (elff-output-drop-others out))))
       (setf (elff-output-drop-others out)
             (if keep types (append types (list type)))))
     out)))

(elff--define-stream-field elff--s-keep-others "Keep other streams"
  :getter (lambda (sc)
            (if (memq (cdr sc) (elff-output-drop-others (elff--output (car sc))))
                "no"
              "yes"))
  :setter (lambda (sc v) (elff--set-keep-others (car sc) (cdr sc) v))
  :read-fn (lambda (sc)
             (and (memq (cdr sc) (elff-output-drop-others (elff--output (car sc))))
                  t)))

;;;; Submenu

(defun elff--stream-menu-header (scope)
  "Return the header text of the stream submenu for SCOPE.
For an entry, this is the line of the entry in the stream table.  For a
type, an example is \"All video streams\"."
  (let ((target (cdr scope)))
    (if (symbolp target)
        (format "All %s streams" target)
      (substring-no-properties (elff--entry-line (car scope) target)))))

(defun elff--stream-menu-header-info ()
  "Return the header text of the active stream submenu."
  (elff--stream-menu-header (elff--stream-scope)))

(transient-define-prefix elff-stream-menu (scope)
  "Edit one stream of the output, or the defaults of one stream type.
SCOPE is (SESSION . TARGET).  TARGET is `video', `audio', or `subtitle'
for a default row, or the index of an entry, from 0.  Open this menu
from the stream table of the main menu."
  :refresh-suffixes t
  [:description elff--stream-menu-header-info ""]
  [["Encoding" :if elff--stream-encoding-p
    ("c" elff--s-codec)
    ("o" elff--s-encoder-option)
    ("q" elff--s-quality :if elff--stream-video-p)
    ("b" elff--s-bitrate :if elff--stream-bitrate-p)
    ("p" elff--s-preset :if elff--stream-video-p)
    ("t" elff--s-tune :if elff--stream-video-p)
    ("x" elff--s-pix-fmt :if elff--stream-video-p)
    ("n" elff--s-channels :if elff--stream-audio-p)
    ("r" elff--s-sample-rate :if elff--stream-audio-p)
    ("f" elff--stream-do-filters :if elff--stream-filters-p)]
   ["Size" :if elff--stream-size-p
    ("w" elff--s-width)
    ("h" elff--s-height)
    ("1" elff--stream-do-1080)
    ("7" elff--stream-do-720)
    ("4" elff--stream-do-480)
    ("2" elff--stream-do-2160)
    ("0" elff--stream-do-original)]
   ["Stream" :if elff--stream-entry-p
    ("k" elff--s-keep :if elff--stream-plain-entry-p)
    ("l" elff--s-language)
    ("N" elff--s-title)
    ("d" elff--s-default :if elff--stream-encoding-p)
    ("F" elff--s-forced :if elff--stream-subtitle-entry-p)
    ("u" elff--stream-do-duplicate :if elff--stream-copyable-p)
    ("m" elff--stream-do-move :if elff--stream-encoding-p)]
   ["All streams of the type" :if elff--stream-type-p
    ("K" elff--s-keep-others)]]
  (interactive (list (user-error "Open this menu from the stream table of the main menu")))
  (transient-setup 'elff-stream-menu nil nil :scope scope))

(provide 'elff-stream-menu)
;;; elff-stream-menu.el ends here
