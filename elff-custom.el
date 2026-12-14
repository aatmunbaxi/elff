;;; elff-custom.el --- User options for elff  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file defines the customization group and the user options.
;; It also gives a helper that finds the ffmpeg and ffprobe programs.

;;; Code:

(defgroup elff nil
  "Build and run ffmpeg commands from transient menus."
  :group 'multimedia
  :prefix "elff-")

(defcustom elff-ffmpeg-program "ffmpeg"
  "The name or path of the ffmpeg program."
  :type 'string)

(defcustom elff-ffprobe-program "ffprobe"
  "The name or path of the ffprobe program."
  :type 'string)

(defcustom elff-preview-program "mpv"
  "The name or path of the program that plays the input file.
The preview command of the menu uses this program.  If the program is
mpv, the preview starts and stops at the trim times."
  :type 'string)

(defcustom elff-presets nil
  "User presets defined in Emacs configuration.
Each element is a preset plist.  The package reads this list.
The package does not write to this list."
  :type '(repeat sexp))

(defcustom elff-presets-file
  (locate-user-emacs-file "elff/presets.eld")
  "The file that holds the presets saved from the `elff' menu."
  :type 'file)

(defcustom elff-history-length 50
  "The maximum number of commands to keep in the history."
  :type 'natnum)

(defcustom elff-filter-check t
  "Non-nil means the menus run the filter check by themselves.
The check runs ffmpeg on the input file with no output.  It shows
errors in the filter options before you run the command."
  :type (quote boolean))

(defcustom elff-wrap-command t
  "Non-nil means a long command shows on more than one line.
The lines break only between arguments.  Each line but the last ends
with a backslash, so a shell still reads the text as one command.  This
applies to the menu header, the copy command, and the edit buffer."
  :type 'boolean)

(defcustom elff-filter-check-timeout 5
  "The number of seconds to wait for the filter check."
  :type (quote number))

(defun elff--program (var)
  "Return the absolute path of the program in the variable VAR.
Signal a `user-error' if Emacs cannot find the program."
  (let ((name (symbol-value var)))
    (or (and (stringp name) (executable-find name))
        (user-error "Emacs cannot find the program %s.  Set the variable %s"
                    name var))))

(provide 'elff-custom)
;;; elff-custom.el ends here
