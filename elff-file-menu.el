;;; elff-file-menu.el --- Menus for input files and metadata  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file gives the submenus that the keys I and M of the main menu
;; open.  The submenu for input files lists the outside input files of
;; the command.  Each line shows the file for the first file of the
;; batch, the pattern, and the streams of the file.  The submenu adds
;; and removes the files, and sets the delay and the character encoding
;; of a file.  A name pattern with {base} makes each file of a batch
;; find its own outside file.
;;
;; The submenu for metadata edits the tags, the strip flag, and the
;; chapters of the output.
;;
;; The scope of both submenus is the session of the main menu.  The
;; media list of the session has one media for each input.  Thus the
;; submenu for input files probes a new file at once.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'elff-model)
(require 'elff-probe)
(require 'elff-streams)
(require 'elff-tasks)
(require 'elff-apply)
(require 'elff-menu)
(require 'elff-filter-menu)

;;;; Scope and field class

(defun elff--file-menu-scope ()
  "Return the session of the active inputs or metadata menu."
  (transient-scope '(elff-inputs-menu elff-metadata-menu)))

(defclass elff-file-field (elff-field) ()
  "A field of the inputs menu or of the metadata menu.
Its getter, setter, and reader take the session.")

(cl-defmethod elff--field-scope ((_obj elff-file-field))
  "Return the session of the active inputs or metadata menu."
  (elff--file-menu-scope))

(defmacro elff--define-file-field (name description &rest slots)
  "Define the file field NAME with DESCRIPTION and the slot values SLOTS."
  (declare (indent 2))
  `(transient-define-infix ,name ()
			   ,(format "Set the %s of the command." (downcase description))
			   :class 'elff-file-field
			   :description ,description
			   ,@slots))

;;;; Input lines

(defun elff--outside-inputs (session)
  "Return the outside inputs of SESSION as a list of (NUMBER . INPUT)."
  (cl-loop for in in (cdr (elff-cmd-inputs (elff-session-cmd session)))
           for n from 1
           collect (cons n in)))

(defun elff--input-summary (media)
  "Return the text that describes the streams of MEDIA."
  (if (eq (elff-media-input-kind media) 'metadata)
      "metadata file"
    (string-join
     (mapcar (lambda (s)
               (if (elff-stream-cover-p s)
                   "cover art"
                 (format "%s %s" (elff-stream-type s)
                         (or (elff-stream-codec s) "unknown"))))
             (elff-media-streams media))
     ", ")))

(defun elff--input-line (session n in)
  "Return the line of the outside input IN with the number N in SESSION."
  (let* ((cmd (elff-session-cmd session))
         (pattern (elff-input-file in))
         (path (elff-expand-name pattern (car (elff-session-files session))))
         (media (nth n (elff-session-media session)))
         (first-metadata (cl-position 'metadata (elff-cmd-inputs cmd)
                                      :key #'elff-input-kind))
         (delay (elff-opt-get (elff-input-opts in) "itsoffset"))
         (charenc (elff-opt-get (elff-input-opts in) "sub_charenc")))
    (string-join
     (delq nil
	   (list (format "%d  %s" n (file-name-nondirectory path))
		 (and (not (equal pattern path)) (format "(from %s)" pattern))
		 (and media (elff--input-summary media))
		 (and delay (format "delay %s" delay))
		 (and charenc (format "encoding %s" charenc))
		 (and (eq (elff-input-kind in) 'metadata) (/= n first-metadata)
                      "(not used.  The first metadata file is the source)")))
     "  ")))

(defun elff--inputs-lines (session)
  "Return the lines of the outside input files of SESSION."
  (or (cl-loop for (n . in) in (elff--outside-inputs session)
               collect (elff--input-line session n in))
      (list "No outside input files.")))

(defun elff--inputs-children (_children)
  "Return the suffixes with the lines of the outside input files."
  (transient-parse-suffixes
   'elff-inputs-menu
   (mapcar (lambda (line) (list :info line :format "%d"))
           (elff--inputs-lines (elff--file-menu-scope)))))

;;;; Input commands

(defun elff--read-input-number (session prompt)
  "Read the number of an outside input of SESSION with PROMPT.
If there is only one outside input, return 1 without a prompt.  Signal
a `user-error' if there is none."
  (let ((count (length (elff--outside-inputs session))))
    (cond ((zerop count) (user-error "The command has no outside input files"))
          ((= count 1) 1)
          (t (floor (read-number prompt))))))

(defun elff--input-pattern (first file)
  "Return the name pattern for the outside FILE of the batch file FIRST.
If the name of FILE has the base name of FIRST, ask if the pattern
takes {base} in its place.  Only the first match changes."
  (let* ((base (file-name-base first))
         (name (file-name-nondirectory file))
         (pos (and (not (string-empty-p base)) (string-search base name))))
    (if (and pos
             (y-or-n-p (format "Use {base} for \"%s\" in the file name? " base)))
        (concat (file-name-directory file) (substring name 0 pos) "{base}"
                (substring name (+ pos (length base))))
      file)))

(defun elff--inputs-add (session)
  "Read an outside file and add it as an input of SESSION.
Probe the file and add its media to the media list of SESSION."
  (let* ((cmd (elff-session-cmd session))
         (file (expand-file-name (read-file-name "Add input file: " nil nil t)))
         (pattern (elff--input-pattern (car (elff-session-files session)) file))
         (media (elff-probe file (length (elff-cmd-inputs cmd)))))
    (elff-add-input cmd pattern media)
    (setf (elff-session-media session)
          (append (elff-session-media session) (list media)))
    (elff-fit-entries cmd (elff-session-media session))
    (message "Added %s" (file-name-nondirectory file))))

(defun elff--renumber-media (media input)
  "Return a copy of MEDIA with INPUT as the input number of each stream."
  (let ((new (copy-sequence media)))
    (setf (elff-media-streams new)
          (mapcar (lambda (s)
                    (let ((copy (copy-sequence s)))
                      (setf (elff-stream-input copy) input)
                      copy))
                  (elff-media-streams media)))
    new))

(defun elff--inputs-remove (session n)
  "Remove the outside input N of SESSION.
Remove its media from the media list of SESSION.  The media of the later
inputs get their new input numbers."
  (elff-remove-input (elff-session-cmd session) n)
  (setf (elff-session-media session)
        (append (take n (elff-session-media session))
                (cl-loop for media in (nthcdr (1+ n) (elff-session-media session))
                         for i from n
                         collect (elff--renumber-media media i))))
  (elff-fit-entries (elff-session-cmd session) (elff-session-media session)))

(transient-define-suffix elff--inputs-do-add ()
			 "Add an outside input file."
			 :description "Add file" :transient t
			 (interactive)
			 (condition-case err
			     (elff--inputs-add (elff--file-menu-scope))
			   (user-error (message "%s" (error-message-string err)))))

(transient-define-suffix elff--inputs-do-remove ()
			 "Remove an outside input file."
			 :description "Remove file" :transient t
			 (interactive)
			 (condition-case err
			     (let ((session (elff--file-menu-scope)))
			       (elff--inputs-remove
				session (elff--read-input-number session "Remove input number: ")))
			   (user-error (message "%s" (error-message-string err)))))

(defun elff--input-option-text (session name)
  "Return the values of the input option NAME in SESSION as text, or nil.
Each value has the input number, for example \"1: 1.5\"."
  (let ((parts (cl-loop for (n . in) in (elff--outside-inputs session)
                        for value = (elff-opt-get (elff-input-opts in) name)
                        when value collect (format "%d: %s" n value))))
    (and parts (string-join parts ", "))))

(elff--define-file-field elff--i-delay "Delay of a file"
			 :getter (lambda (s) (elff--input-option-text s "itsoffset"))
			 :setter (lambda (s v)
				   (elff-set-input-opt (elff-session-cmd s) (car v) "itsoffset" (cdr v)))
			 :read-fn (lambda (s)
				    (let* ((n (elff--read-input-number s "Delay input number: "))
					   (time (elff--blank-nil
						  (read-string "Delay (90 or 1:30, empty to remove): "))))
				      (when (and time (not (elff-timestamp-valid-p time)))
					(user-error "The value %s is not a time" time))
				      (cons n time))))

(elff--define-file-field elff--i-charenc "Subtitle encoding"
			 :getter (lambda (s) (elff--input-option-text s "sub_charenc"))
			 :setter (lambda (s v)
				   (elff-set-input-opt (elff-session-cmd s) (car v) "sub_charenc" (cdr v)))
			 :read-fn (lambda (s)
				    (let* ((n (elff--read-input-number s "Encoding of input number: "))
					   (media (nth n (elff-session-media s))))
				      (unless (and media
						   (cl-some (lambda (st) (eq (elff-stream-type st) 'subtitle))
							    (elff-media-streams media)))
					(user-error "The input %d has no subtitle stream" n))
				      (cons n (elff--blank-nil
					       (read-string "Character encoding (for example cp1252, empty to remove): "))))))

;;;; Inputs menu

(transient-define-prefix elff-inputs-menu (session)
			 "Edit the outside input files of the command.
SESSION is the session of the main menu."
			 :refresh-suffixes t
			 ["Input files" :class transient-column
			  :setup-children elff--inputs-children]
			 [["Files"
			   ("a" elff--inputs-do-add)
			   ("r" elff--inputs-do-remove)]
			  ["Options"
			   ("d" elff--i-delay)
			   ("c" elff--i-charenc)]]
			 (interactive (list (elff--menu-scope)))
			 (transient-setup 'elff-inputs-menu nil nil :scope session))

;;;; Metadata

(defun elff--parse-tag (text)
  "Return the tag that TEXT describes as (KEY . VALUE).
TEXT has the form KEY=VALUE.  The key ends at the first equal sign.  If
the value is empty, it is nil.  Signal a `user-error' if TEXT has no
equal sign or an empty key."
  (unless (string-match "\\`\\([^=]*\\)=\\(.*\\)\\'" text)
    (user-error "Write the tag as KEY=VALUE"))
  (let ((key (string-trim (match-string 1 text)))
        (value (match-string 2 text)))
    (when (string-empty-p key)
      (user-error "The tag name must not be empty"))
    (cons key (and (not (string-empty-p value)) value))))

(defun elff--set-tag (session key value)
  "Set the tag KEY of the output of SESSION to VALUE.
If VALUE is nil, remove the tag.  Signal a `user-error' if KEY has an
equal sign, because ffmpeg cannot read such a tag."
  (when (string-search "=" key)
    (user-error "The tag name %s must not have an equal sign" key))
  (elff-set-file-tag (elff-session-cmd session) key value))

(defun elff--metadata-input-p (session)
  "Return non-nil if the command of SESSION has a metadata input file."
  (cl-find 'metadata (elff-cmd-inputs (elff-session-cmd session))
           :key #'elff-input-kind))

(defun elff--other-tags-text (session)
  "Return the tags of SESSION other than the title as text, or nil."
  (let ((tags (cl-remove "title" (elff-output-tags (elff--output session))
                         :key #'car :test #'equal)))
    (and tags (mapconcat (lambda (tag) (format "%s=%s" (car tag) (cdr tag)))
                         tags ", "))))

(elff--define-file-field elff--m-title "Title"
			 :getter (lambda (s) (cdr (assoc "title" (elff-output-tags (elff--output s)))))
			 :setter (lambda (s v) (elff--set-tag s "title" v))
			 :read-fn (lambda (_s)
				    (elff--blank-nil
				     (read-string "Title ({base} is the file name, empty to remove): "))))

(elff--define-file-field elff--m-tag "Other tag"
			 :getter #'elff--other-tags-text
			 :setter (lambda (s v) (elff--set-tag s (car v) (cdr v)))
			 :read-fn (lambda (_s)
				    (elff--parse-tag
				     (read-string "Tag as KEY=VALUE (KEY= removes the tag): "))))

(elff--define-file-field elff--m-strip "Strip source metadata"
			 :getter (lambda (s)
				   (cond ((elff--metadata-input-p s) "(the metadata file replaces it)")
					 ((elff-output-strip (elff--output s)) "yes")))
			 :setter (lambda (s v) (elff-set-strip (elff-session-cmd s) v))
			 :read-fn (lambda (s)
				    (when (elff--metadata-input-p s)
				      (user-error "The metadata file replaces the source metadata"))
				    (not (elff-output-strip (elff--output s)))))

(elff--define-file-field elff--m-chapters "Chapters"
			 :getter (lambda (s) (if (eq (elff-output-chapters (elff--output s)) 'drop) "drop" "keep"))
			 :setter (lambda (s v) (elff-set-chapters (elff-session-cmd s) v))
			 :read-fn (lambda (s)
				    (if (eq (elff-output-chapters (elff--output s)) 'drop) 'keep 'drop)))

(transient-define-prefix elff-metadata-menu (session)
			 "Edit the metadata of the output file.
SESSION is the session of the main menu."
			 :refresh-suffixes t
			 [["Tags"
			   ("t" elff--m-title)
			   ("o" elff--m-tag)]
			  ["Source"
			   ("s" elff--m-strip)
			   ("c" elff--m-chapters)]]
			 (interactive (list (elff--menu-scope)))
			 (transient-setup 'elff-metadata-menu nil nil :scope session))

(provide 'elff-file-menu)
;;; elff-file-menu.el ends here
