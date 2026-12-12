;;; ffmpeg-transient-custom.el --- User options for ffmpeg-transient  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file defines the customization group and the user options.
;; It also gives a helper that finds the ffmpeg and ffprobe programs.

;;; Code:

(defgroup ffmpeg-transient nil
  "Build and run ffmpeg commands from transient menus."
  :group 'multimedia
  :prefix "ffmpeg-transient-")

(defcustom ffmpeg-transient-ffmpeg-program "ffmpeg"
  "The name or path of the ffmpeg program."
  :type 'string)

(defcustom ffmpeg-transient-ffprobe-program "ffprobe"
  "The name or path of the ffprobe program."
  :type 'string)

(defcustom ffmpeg-transient-preview-program "mpv"
  "The name or path of the program that plays the input file.
The preview command of the menu uses this program.  If the program is
mpv, the preview starts and stops at the trim times."
  :type 'string)

(defcustom ffmpeg-transient-presets nil
  "The presets that you write in your configuration.
Each element is a preset plist.  The package reads this list.
The package does not write to this list."
  :type '(repeat sexp))

(defcustom ffmpeg-transient-presets-file
  (locate-user-emacs-file "ffmpeg-transient/presets.eld")
  "The file that holds the presets that you save from the menu."
  :type 'file)

(defcustom ffmpeg-transient-history-length 50
  "The maximum number of commands to keep in the history."
  :type 'natnum)

(defun ffmpeg-transient--program (var)
  "Return the absolute path of the program in the variable VAR.
Signal a `user-error' if Emacs cannot find the program."
  (let ((name (symbol-value var)))
    (or (and (stringp name) (executable-find name))
        (user-error "Emacs cannot find the program %s.  Set the variable %s"
                    name var))))

(provide 'ffmpeg-transient-custom)
;;; ffmpeg-transient-custom.el ends here
