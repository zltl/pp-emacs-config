;;; init-custom-vars.el --- User customizable variables -*- lexical-binding: t; -*-

;;; Commentary:
;; User-customizable variables for this Emacs configuration.
;; Every variable defined here is actively wired into the modules that own
;; the corresponding feature. Customize via `M-x customize-group RET ltl RET'.

;;; Code:

(defgroup ltl nil
  "Personal Emacs configuration."
  :group 'emacs
  :prefix "ltl/")

;;; UI Settings

(defcustom ltl/default-font "Source Code Pro"
  "Default font for programming and text editing."
  :type 'string
  :group 'ltl)

(defcustom ltl/font-size 110
  "Default font size (height * 10).
For example, 110 means size 11, 120 means size 12."
  :type 'integer
  :group 'ltl)

(defcustom ltl/chinese-font "Droid Sans Fallback"
  "Font for displaying Chinese characters."
  :type 'string
  :group 'ltl)

(defcustom ltl/theme 'spacemacs-dark
  "Default color theme."
  :type 'symbol
  :group 'ltl
  :options '(spacemacs-dark spacemacs-light modus-vivendi modus-operandi))

;;; Feature Toggles

(defcustom ltl/enable-lsp t
  "Whether to enable LSP (Eglot) for programming languages.
Disabling this can improve performance on slower machines."
  :type 'boolean
  :group 'ltl)

(defcustom ltl/enable-tree-sitter t
  "Whether to enable tree-sitter syntax highlighting.
Requires Emacs 29+ with tree-sitter support."
  :type 'boolean
  :group 'ltl)

(defcustom ltl/enable-dashboard t
  "Whether to show the dashboard on startup."
  :type 'boolean
  :group 'ltl)

(defcustom ltl/enable-reveal nil
  "Whether to enable reveal.js support in Org mode.
Includes org-re-reveal and oer-reveal packages."
  :type 'boolean
  :group 'ltl)

;;; Editing Settings

(defcustom ltl/indent-level 4
  "Default indentation width (`tab-width') for programming modes."
  :type 'integer
  :group 'ltl)

(defcustom ltl/use-tabs nil
  "Whether to use tabs instead of spaces for indentation."
  :type 'boolean
  :group 'ltl)

(defcustom ltl/show-trailing-whitespace t
  "Whether to highlight trailing whitespace in programming modes."
  :type 'boolean
  :group 'ltl)

;;; Org Mode Settings

(defcustom ltl/org-directory "~/org"
  "Directory for Org files."
  :type 'directory
  :group 'ltl)

(defcustom ltl/org-agenda-files '("~/org/agenda.org")
  "List of files to include in Org agenda."
  :type '(repeat file)
  :group 'ltl)

;;; Performance Settings

(defcustom ltl/gc-cons-threshold (* 100 1024 1024)
  "Garbage collection threshold during normal operation (in bytes).
Default is 100MB. Increase if you experience stuttering."
  :type 'integer
  :group 'ltl)

(defcustom ltl/read-process-output-max (* 1024 1024 4)
  "Maximum bytes to read from subprocess in a single chunk.
Default is 4MB. Language-server responses are often in the
800K–3M range; a larger pipe means fewer command-loop wakeups."
  :type 'integer
  :group 'ltl)

;;; Backup Settings

(defcustom ltl/backup-directory (expand-file-name "backups/" user-emacs-directory)
  "Directory for backup files."
  :type 'directory
  :group 'ltl)

(defcustom ltl/backup-by-copying t
  "Whether to backup files by copying instead of renaming.
Safer for symlinks and hardlinks."
  :type 'boolean
  :group 'ltl)

;;; Helper Functions

(defun ltl/apply-custom-settings ()
  "Re-apply live settings from `ltl/' custom variables."
  (interactive)
  (setq gc-cons-threshold ltl/gc-cons-threshold
        read-process-output-max ltl/read-process-output-max
        backup-by-copying ltl/backup-by-copying
        backup-directory-alist `(("." . ,ltl/backup-directory)))
  (when (display-graphic-p)
    (set-face-attribute 'default nil
                        :family ltl/default-font
                        :height ltl/font-size))
  (setq-default indent-tabs-mode ltl/use-tabs
                tab-width ltl/indent-level)
  (message "✓ Applied custom settings from ltl/ variables"))

(defun ltl/reset-custom-settings ()
  "Reset all `ltl/' custom variables to their default values."
  (interactive)
  (when (yes-or-no-p "Reset all ltl/ custom variables to defaults? ")
    (dolist (symbol (apropos-internal "^ltl/"))
      (when (custom-variable-p symbol)
        (custom-reevaluate-setting symbol)))
    (message "✓ Reset all ltl/ custom variables to defaults")
    (ltl/apply-custom-settings)))

(provide 'init-custom-vars)
;;; init-custom-vars.el ends here
