;;; elff-filter-menu.el --- Filter chain menus  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives the filter menus of a main menu.  The stream submenus
;; of the video and audio streams open the menus for the video filter
;; chain and the audio filter chain.  The key G of the main menu opens
;; the menu for the filter graph.
;; Each menu works on the session of the main menu.  The submenu of a
;; stream opens the chain menu for that one stream.
;;
;; The graph menu has two columns at the top.  The "Pads" column shows
;; the input streams, the filter outputs that no filter uses, and the
;; kept input streams.  The "Filters" column shows the steps of the
;; graph and the check result.  The filter chains and the graph can be
;; in one command.  A stream from the graph has no chain.
;;
;; The functions that change a chain or the graph do not use the menu.
;; Thus tests can call them directly.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'elff-custom)
(require 'elff-model)
(require 'elff-render)
(require 'elff-caps)
(require 'elff-tasks)
(require 'elff-complete)
(require 'elff-check)
(require 'elff-graph)
(require 'elff-menu)

;;;; Chain state

;; A chain menu edits the filter chain of one target.  A target is a
;; type symbol (`video' or `audio') for the default chain of the type,
;; or the index of an entry, from 0, for the chain of one stream.

(defun elff--chain (session target)
  "Return the filter chain of TARGET in SESSION.
The chain is a list of (NAME . ARGS)."
  (elff-target-chain (elff-session-cmd session) target))

(defun elff--chain-numbered (session target)
  "Return the filters of TARGET in SESSION as numbered strings.
An example is \"1. crop=w=100:h=100\"."
  (let ((n 0))
    (mapcar (lambda (filter)
              (format "%d. %s" (cl-incf n) (elff-render-filter filter)))
            (elff--chain session target))))

(defun elff--check-text (session)
  "Return the check line for the command of SESSION, or nil.
Return nil if the check is off, or if Emacs cannot apply the command to
the first file.  The check uses the first input file."
  (when elff-filter-check
    (condition-case nil
        (elff-check-line
         (elff-check (elff-session-preview session)))
      (error nil))))

(defun elff--chain-lines (session target)
  "Return the lines that show the chain of TARGET in SESSION.
Each filter has one line.  If `elff-filter-check' is
non-nil and the chain is not empty, the last line is the check line."
  (let ((lines (elff--chain-numbered session target)))
    (if (null lines)
        lines
      (append lines (ensure-list (elff--check-text session))))))

;;;; Pure actions

(defun elff--chain-set (session target filters)
  "Set the chain of TARGET in SESSION to FILTERS.  Return SESSION."
  (elff-set-target-chain (elff-session-cmd session) target filters)
  session)

(defun elff--chain-index (chain index)
  "Signal a `user-error' if INDEX is not a position in the list CHAIN."
  (unless (and (integerp index) (<= 1 index (length chain)))
    (user-error "No filter number %s" index)))

(defun elff--chain-add (session target pos name args)
  "Add the filter NAME with ARGS to the chain of TARGET in SESSION.
POS is the 1-based position of the new filter.  If POS is nil or after
the end, add the filter at the end."
  (let* ((chain (elff--chain session target))
         (pos (if (and pos (<= 1 pos (length chain))) pos (1+ (length chain)))))
    (elff--chain-set
     session target
     (append (seq-take chain (1- pos))
             (list (cons name args))
             (seq-drop chain (1- pos))))))

(defun elff--chain-edit (session target index args)
  "Set the arguments of filter number INDEX to ARGS.
SESSION and TARGET select the chain.  INDEX starts at 1."
  (let ((chain (elff--chain session target)))
    (elff--chain-index chain index)
    (elff--chain-set
     session target
     (let ((n 0))
       (mapcar (lambda (f) (if (= (cl-incf n) index) (cons (car f) args) f))
               chain)))))

(defun elff--chain-delete (session target index)
  "Remove filter number INDEX from the chain of TARGET in SESSION.
INDEX starts at 1."
  (let ((chain (elff--chain session target)))
    (elff--chain-index chain index)
    (elff--chain-set
     session target
     (append (seq-take chain (1- index)) (seq-drop chain index)))))

(defun elff--chain-move (session target from to)
  "Move filter number FROM to position TO in the chain of TARGET.
SESSION holds the chain.  The numbers start at 1."
  (let ((chain (elff--chain session target)))
    (elff--chain-index chain from)
    (elff--chain-index chain to)
    (let* ((filter (nth (1- from) chain))
           (rest (append (seq-take chain (1- from)) (seq-drop chain from))))
      (elff--chain-set
       session target
       (append (seq-take rest (1- to)) (list filter) (seq-drop rest (1- to)))))))

;;;; Menu helpers

(defun elff--chain-scope ()
  "Return the scope of the active filter menu.
The scope is (SESSION . TARGET)."
  (transient-scope '(elff-video-filters elff-audio-filters)))

(defun elff--chain-session ()
  "Return the session of the active filter menu."
  (car (elff--chain-scope)))

(defun elff--chain-target ()
  "Return the target of the active filter menu."
  (cdr (elff--chain-scope)))

(defun elff--chain-type ()
  "Return the stream type of the active filter menu."
  (elff--target-type (elff--chain-session) (elff--chain-target)))

(defun elff--chain-target-name (session target)
  "Return the name of TARGET in SESSION for a menu title.
For a type, the name is \"all video\" or \"all audio\".  For an entry,
an example is \"stream 3 (a:1 jpn)\"."
  (if (symbolp target)
      (format "all %s" target)
    (format "stream %d (%s %s)" (1+ target)
            (or (elff-entry-output-number (elff-session-cmd session) target)
                "--")
            (elff--entry-language
             session (nth target (elff-cmd-entries (elff-session-cmd session)))))))

(defun elff--chain-title ()
  "Return the title of the active filter menu.
An example is \"Audio filters: stream 3 (a:1 jpn)\"."
  (format "%s filters: %s"
          (capitalize (symbol-name (elff--chain-type)))
          (elff--chain-target-name (elff--chain-session) (elff--chain-target))))

(defun elff--chain-header ()
  "Return the header text of the active filter menu."
  (let ((lines (elff--chain-lines (elff--chain-session) (elff--chain-target))))
    (string-join
     (cons (elff--chain-title) (or lines (list "No filters.")))
     "\n")))

(defun elff--read-line-number (lines prompt)
  "Read one of the numbered LINES with PROMPT.
Return the number of the line.  The first line has the number 1.
Signal a `user-error' if LINES is empty."
  (unless lines (user-error "No filters"))
  (1+ (cl-position (completing-read prompt lines nil t) lines :test #'equal)))

(defun elff--chain-read-number (session target prompt)
  "Read the number of a filter of TARGET in SESSION with PROMPT.
Return the number.  Signal a `user-error' if the chain is empty."
  (elff--read-line-number
   (elff--chain-numbered session target) prompt))

(defun elff--filter-plists (names)
  "Return the filter plists for the filter names NAMES."
  (cl-remove-if-not (lambda (f) (member (plist-get f :name) names))
                    (elff-caps-filters)))

(defun elff--chain-candidates (type)
  "Return the filter plists for a chain of TYPE."
  (elff--filter-plists (elff-chain-candidates type)))

(defun elff--check-now (session)
  "Run the check for the command of SESSION and show the result.
Do not use the last result."
  (setq elff-check--last nil)
  (message "%s" (elff-check-line
                 (elff-check
                  (elff-session-preview session)))))

(defmacro elff--chain-action (&rest body)
  "Run BODY with SESSION, TARGET, and TYPE bound for the active filter menu.
Show a `user-error' as a message.  Then the menu stays open."
  (declare (indent 0))
  `(let* ((session (elff--chain-session))
          (target (elff--chain-target))
          (type (elff--target-type session target)))
     (ignore type)
     (condition-case err
         (progn ,@body)
       (user-error (message "%s" (error-message-string err))))))

;;;; Suffixes

(transient-define-suffix elff--chain-do-add ()
  "Add a filter at the end of the chain."
  :description "Add" :transient t
  (interactive)
  (elff--chain-action
    (let ((name (elff-read-filter
                 (elff--chain-candidates type))))
      (elff--chain-add
       session target nil name (elff-read-filter-args name)))))

(transient-define-suffix elff--chain-do-insert ()
  "Add a filter before the filter that the user selects."
  :description "Insert before" :transient t
  (interactive)
  (elff--chain-action
    (let* ((pos (elff--chain-read-number session target "Insert before: "))
           (name (elff-read-filter
                  (elff--chain-candidates type))))
      (elff--chain-add
       session target pos name (elff-read-filter-args name)))))

(transient-define-suffix elff--chain-do-edit ()
  "Change the options of a filter."
  :description "Edit options" :transient t
  (interactive)
  (elff--chain-action
    (let* ((index (elff--chain-read-number session target "Edit: "))
           (filter (nth (1- index) (elff--chain session target))))
      (elff--chain-edit
       session target index
       (elff-read-filter-args (car filter) (cdr filter))))))

(transient-define-suffix elff--chain-do-delete ()
  "Remove a filter."
  :description "Remove" :transient t
  (interactive)
  (elff--chain-action
    (elff--chain-delete
     session target (elff--chain-read-number session target "Remove: "))))

(transient-define-suffix elff--chain-do-move ()
  "Move a filter to another position."
  :description "Move" :transient t
  (interactive)
  (elff--chain-action
    (let* ((from (elff--chain-read-number session target "Move: "))
           (to (elff--chain-read-number session target "Move to: ")))
      (elff--chain-move session target from to))))

(transient-define-suffix elff--chain-do-clear ()
  "Remove all filters of the chain."
  :description "Clear" :transient t
  (interactive)
  (elff--chain-action
    (elff--chain-set session target nil)))

(transient-define-suffix elff--chain-do-check ()
  "Run the check now.  Do not use the last result."
  :description "Check now" :transient t
  (interactive)
  (elff--chain-action
    (elff--check-now session)))

;;;; Prefixes

(defun elff--menu-scope ()
  "Return the session of the main menu.
Signal a `user-error' if the main menu is not open."
  (or (transient-scope 'elff)
      (user-error "Open this menu from the main menu")))

(defmacro elff--define-chain-menu (name type title)
  "Define the prefix NAME for a filter chain of TYPE.
TITLE is the description of the prefix."
  (declare (indent 1))
  `(transient-define-prefix ,name (scope)
     ,(format "Edit a %s filter chain of the main menu.
SCOPE is (SESSION . TARGET).  TARGET is `%s' for the default chain, or
the index of a %s entry, from 0.  Interactively, TARGET is `%s'.
The menu shows the changes in the header of the main menu." type type type type)
     :refresh-suffixes t
     [:description elff--chain-header ""]
     [,title
      ("a" elff--chain-do-add)
      ("i" elff--chain-do-insert)
      ("e" elff--chain-do-edit)
      ("d" elff--chain-do-delete)
      ("m" elff--chain-do-move)
      ("x" elff--chain-do-clear)
      ("c" elff--chain-do-check)]
     (interactive (list (cons (elff--menu-scope) ',type)))
     (transient-setup ',name nil nil :scope scope)))

(elff--define-chain-menu elff-video-filters video
  "Video filters")
(elff--define-chain-menu elff-audio-filters audio
  "Audio filters")

;;;; Graph lines

(defun elff--graph-pad-line (label pad)
  "Return the sidebar line for PAD.  LABEL is the text for the label."
  (string-trim-right
   (format "  %s  %s  %s" label (plist-get pad :type) (plist-get pad :text))))

(defun elff--graph-pad-lines (session)
  "Return the lines of the pad sidebar for SESSION.
The first block lists the input pads.  The second block lists the
filter pads that no step uses.  These pads go to the output file.  The
last line gives the input streams that the output keeps."
  (let* ((cmd (elff-session-cmd session))
         (pads (elff-graph-pads cmd (elff-session-media session)))
         (kept (cl-loop for e in (elff-cmd-entries cmd)
                        when (and (elff-entry-input e) (not (plist-get e :drop)))
                        collect (plist-get e :source))))
    (append
     (list "Inputs (use many times):")
     (or (cl-loop for pad in pads
                  when (eq (plist-get pad :source) 'input)
                  collect (elff--graph-pad-line (plist-get pad :label) pad))
         (list "  (none)"))
     (list "Not used yet (go to the output):")
     (or (cl-loop for pad in pads
                  when (and (eq (plist-get pad :source) 'filter)
                            (not (plist-get pad :used)))
                  collect (elff--graph-pad-line
                           (format "[%s]" (plist-get pad :label)) pad))
         (list "  (none)"))
     (list (format "Also kept from the input: %s"
                   (if kept (string-join kept " ") "(none)"))))))

(defun elff--graph-numbered (session)
  "Return the steps of the graph of SESSION as numbered strings.
An example is \"1. [0:v:0] hflip [v1]\"."
  (let ((n 0))
    (mapcar (lambda (step)
              (string-join
               (delq nil
                     (list (format "%d." (cl-incf n))
                           (when (elff-chain-in step)
                             (mapconcat (lambda (l) (format "[%s]" l))
                                        (elff-chain-in step) ""))
                           (elff-render-filter
                            (car (elff-chain-filters step)))
                           (mapconcat (lambda (l) (format "[%s]" l))
                                      (elff-chain-out step) "")))
               " "))
            (elff-cmd-graph (elff-session-cmd session)))))

(defun elff--graph-step-lines (session)
  "Return the lines that show the graph of SESSION.
Each step has one line.  If `elff-filter-check' is non-nil
and the graph is not empty, the check line follows.  The warnings for
the output streams come last."
  (let ((lines (elff--graph-numbered session)))
    (append (or lines (list "No filters."))
            (when lines (ensure-list (elff--check-text session)))
            (mapcar (lambda (w) (concat "Warning: " w))
                    (elff-graph-warnings
                     (elff-session-cmd session)
                     (elff-session-media session))))))

;;;; Graph actions

(defun elff--graph-read-count (name side)
  "Read the number of pads of SIDE for the filter NAME and return it.
SIDE is `in' or `out'.  The default is the default of the count option
of the filter, or 2.  The number must be 1 or more."
  (let* ((opt (elff-graph-count-option name side))
         (option (and opt (cl-find opt (plist-get (elff-caps-filter-help name)
                                                  :options)
                                   :key (lambda (o) (plist-get o :name))
                                   :test #'equal)))
         (default (or (and option (plist-get option :default)
                           (string-match-p "\\`[0-9]+\\'" (plist-get option :default))
                           (string-to-number (plist-get option :default)))
                      2))
         (prompt (format "Number of %s of %s: "
                         (if (eq side 'in) "inputs" "outputs") name))
         (n (read-number prompt default)))
    (while (not (and (integerp n) (>= n 1)))
      (setq n (read-number (concat "Give 1 or more.  " prompt) default)))
    n))

(defun elff--graph-read-pads (session types)
  "Read one input pad for each stream type in TYPES and return the labels.
SESSION gives the open pads.  A filter pad that the user selects for
this step is not offered again.  If only one pad fits, select it
without a prompt."
  (let ((open (elff-graph-open-pads
               (elff-session-cmd session)
               (elff-session-media session)))
        (n 0)
        labels)
    (dolist (type types (nreverse labels))
      (let ((fit (cl-remove-if-not
                  (lambda (pad)
                    (and (eq (plist-get pad :type) type)
                         (not (and (eq (plist-get pad :source) 'filter)
                                   (member (plist-get pad :label) labels)))))
                  open)))
        (cl-incf n)
        (push (cond ((null fit) (user-error "No open %s pad for input %d" type n))
                    ((null (cdr fit)) (plist-get (car fit) :label))
                    (t (elff-read-pad
                        (format "Input %d (%s): " n type) fit)))
              labels)))))

(defun elff--graph-add-interactive (session)
  "Read a filter, its input pads, and its options.  Add it to SESSION.
Read the numbers of the dynamic pads.  Return SESSION."
  (let* ((cmd (elff-session-cmd session))
         (media (elff-session-media session))
         (name (elff-read-filter
                (elff--filter-plists
                 (elff-graph-candidates cmd media))))
         (filter (elff-caps-filter name))
         (in (plist-get filter :in))
         (in-types (if (eq in 'dynamic)
                       (make-list (elff--graph-read-count name 'in)
                                  (elff-graph-dynamic-type filter))
                     in))
         (labels (elff--graph-read-pads session in-types))
         (out-count (when (eq (plist-get filter :out) 'dynamic)
                      (elff--graph-read-count name 'out)))
         (args (elff-read-filter-args name)))
    (elff-graph-add cmd media name args labels out-count)
    session))

(defun elff--graph-edit (session index args)
  "Set the options of step INDEX of the graph of SESSION to ARGS.
INDEX starts at 1.  Return SESSION."
  (elff-graph-set-args (elff-session-cmd session)
                                   (1- index) args)
  session)

(defun elff--graph-delete (session index)
  "Remove step INDEX from the graph of SESSION.
INDEX starts at 1.  Return SESSION."
  (elff-graph-remove (elff-session-cmd session) (1- index)
                     (elff-session-media session))
  session)

(defun elff--graph-clear (session)
  "Remove all steps from the graph of SESSION and return SESSION."
  (let ((cmd (elff-session-cmd session)))
    (setf (elff-cmd-graph cmd) nil)
    (elff-graph-sync-entries cmd (elff-session-media session)))
  session)

;;;; Graph menu

(defun elff--graph-session ()
  "Return the session of the graph menu."
  (transient-scope 'elff-graph-menu))

(defmacro elff--graph-action (&rest body)
  "Run BODY with SESSION bound to the session of the graph menu.
Show a `user-error' as a message.  Then the menu stays open."
  (declare (indent 0))
  `(let ((session (elff--graph-session)))
     (condition-case err
         (progn ,@body)
       (user-error (message "%s" (error-message-string err))))))

(defun elff--graph-info (lines)
  "Return the information suffixes for LINES in the graph menu."
  (transient-parse-suffixes
   'elff-graph-menu
   (mapcar (lambda (line) (list :info line)) lines)))

(defun elff--graph-pad-children (_children)
  "Return the suffixes of the pad sidebar of the graph menu."
  (elff--graph-info
   (elff--graph-pad-lines (elff--graph-session))))

(defun elff--graph-step-children (_children)
  "Return the suffixes of the step lines of the graph menu."
  (elff--graph-info
   (elff--graph-step-lines (elff--graph-session))))

(defun elff--graph-read-step (session prompt)
  "Read the number of a step of the graph of SESSION with PROMPT."
  (elff--read-line-number
   (elff--graph-numbered session) prompt))

(transient-define-suffix elff--graph-do-add ()
  "Add a filter to the graph."
  :description "Add" :transient t
  (interactive)
  (elff--graph-action
    (elff--graph-add-interactive session)))

(transient-define-suffix elff--graph-do-edit ()
  "Change the options of a filter of the graph."
  :description "Edit options" :transient t
  (interactive)
  (elff--graph-action
    (let* ((index (elff--graph-read-step session "Edit: "))
           (filter (car (elff-chain-filters
                         (nth (1- index) (elff-cmd-graph
                                          (elff-session-cmd session)))))))
      (elff--graph-edit
       session index
       (elff-read-filter-args (car filter) (cdr filter))))))

(transient-define-suffix elff--graph-do-delete ()
  "Remove a filter from the graph."
  :description "Remove" :transient t
  (interactive)
  (elff--graph-action
    (elff--graph-delete
     session (elff--graph-read-step session "Remove: "))))

(transient-define-suffix elff--graph-do-clear ()
  "Remove all filters of the graph."
  :description "Clear" :transient t
  (interactive)
  (elff--graph-action
    (when (y-or-n-p "Remove all filters of the graph? ")
      (elff--graph-clear session))))

(transient-define-suffix elff--graph-do-check ()
  "Run the check now.  Do not use the last result."
  :description "Check now" :transient t
  (interactive)
  (elff--graph-action
    (elff--check-now session)))

(transient-define-prefix elff-graph-menu (session)
  "Edit the filter graph of the main menu.
The left column shows the pads.  The right column shows the filters."
  :refresh-suffixes t
  [["Pads" :class transient-column
    :setup-children elff--graph-pad-children]
   ["Filters" :class transient-column
    :setup-children elff--graph-step-children]]
  [["Filter"
    ("a" elff--graph-do-add)
    ("e" elff--graph-do-edit)
    ("d" elff--graph-do-delete)]
   ["Graph"
    ("x" elff--graph-do-clear)
    ("c" elff--graph-do-check)]]
  (interactive (list (elff--menu-scope)))
  (transient-setup 'elff-graph-menu nil nil :scope session))

(provide 'elff-filter-menu)
;;; elff-filter-menu.el ends here
