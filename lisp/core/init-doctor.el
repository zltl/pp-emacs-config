;;; init-doctor.el --- Configuration health check -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Diagnostic commands for verifying Emacs configuration health.
;; Interactively renders a read-only `*ltl-doctor*' report (`g' refreshes,
;; `q' closes); in batch mode (`make doctor') writes directly to stdout.
;;
;;; Code:

(declare-function ltl/agent--executable "init-agent-cli")
(declare-function ltl/vterm--module-loaded-p "init-shell")
(declare-function ltl/vterm--missing-build-tools "init-shell")
(declare-function ltl/vterm--install-hint "init-shell")
(declare-function elpaca--queued "elpaca")

(defvar ltl/failed-modules)
(defvar ltl/custom-file)
(defvar ltl/agent-backend)
(defvar ltl/agent-backends)
(defvar elpaca-installer-version)
(defvar elpaca-lock-file)

(defvar ltl/doctor--output-buffer nil
  "Buffer collecting output during an interactive `ltl/doctor' run.")

(defun ltl/doctor--out (fmt &rest args)
  "Emit a formatted diagnostic line to `*ltl-doctor*' or stdout."
  (let ((line (apply #'format fmt args)))
    (if (and ltl/doctor--output-buffer
             (buffer-live-p ltl/doctor--output-buffer))
        (with-current-buffer ltl/doctor--output-buffer
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert line "\n")))
      (princ (concat line "\n")))))

;;;
;;; Executable Programs Check
;;;

(defvar ltl/required-executables
  '(("git" . "Version control system (required)")
    ("rg" . "Ripgrep search tool (recommended for consult-ripgrep)")
    ("fd" . "Modern find alternative (optional)")
    ("node" . "Node.js for some LSP servers (optional)"))
  "List of programs to check for availability.")

(defun ltl/doctor-check-executables ()
  "Check if external programs are installed."
  (let ((missing '())
        (found '()))
    (dolist (exe ltl/required-executables)
      (if (executable-find (car exe))
          (push exe found)
        (push exe missing)))
    (setq found (nreverse found)
          missing (nreverse missing))
    (if missing
        (progn
          (ltl/doctor--out "⚠ Missing programs:")
          (dolist (exe missing)
            (ltl/doctor--out "  - %s: %s" (car exe) (cdr exe))))
      (ltl/doctor--out "✓ All recommended programs found"))
    (when found
      (ltl/doctor--out "✓ Found programs: %s"
                       (mapconcat #'car found ", ")))
    (not (null (executable-find "git")))))

;;;
;;; Startup & Invariant Checks
;;;

(defun ltl/doctor-check-modules ()
  "Check that all configuration modules loaded without error."
  (let ((failed (and (boundp 'ltl/failed-modules) ltl/failed-modules)))
    (if failed
        (progn
          (ltl/doctor--out "✗ Failed modules during startup:")
          (dolist (entry (reverse failed))
            (ltl/doctor--out "  - %s: %s" (car entry) (cdr entry)))
          nil)
      (ltl/doctor--out "✓ All configuration modules loaded cleanly")
      t)))

(defun ltl/doctor-check-invariants ()
  "Check key runtime configuration invariants."
  (let ((ok t))
    (if (and (boundp 'ltl/custom-file)
             (equal custom-file ltl/custom-file))
        (ltl/doctor--out "✓ custom-file isolated to %s" (abbreviate-file-name custom-file))
      (ltl/doctor--out "✗ custom-file is not pointed at ltl/custom-file (%S)" custom-file)
      (setq ok nil))
    (if (eq (car-safe completion-styles) 'orderless)
        (ltl/doctor--out "✓ completion-styles led by orderless: %S" completion-styles)
      (ltl/doctor--out "⚠ orderless is not first in completion-styles: %S" completion-styles)
      (setq ok nil))
    (if (bound-and-true-p delete-selection-mode)
        (ltl/doctor--out "✓ delete-selection-mode enabled")
      (ltl/doctor--out "⚠ delete-selection-mode is off")
      (setq ok nil))
    (if (and (boundp 'elpaca-lock-file) elpaca-lock-file (file-exists-p elpaca-lock-file))
        (ltl/doctor--out "✓ Elpaca lockfile active: %s" (abbreviate-file-name elpaca-lock-file))
      (ltl/doctor--out "ℹ Elpaca lockfile not active (run `make lock' to generate)"))
    ok))

;;;
;;; AI Agent CLI Check
;;;

(defun ltl/doctor-check-agents ()
  "Report installed AI agent CLIs registered in `ltl/agent-backends'."
  (ltl/doctor--out "Checking AI agent CLIs (default: %s)..."
                   (or (and (boundp 'ltl/agent-backend) ltl/agent-backend) "auto"))
  (if (and (boundp 'ltl/agent-backends) (fboundp 'ltl/agent--executable))
      (let ((found 0))
        (dolist (cell ltl/agent-backends)
          (let* ((backend (car cell))
                 (exe (ltl/agent--executable backend)))
            (when exe (setq found (1+ found)))
            (ltl/doctor--out "  %s %-14s %s"
                             (if exe "[ok]" "[--]")
                             backend
                             (or exe "not found"))))
        (when (zerop found)
          (ltl/doctor--out "ℹ No agent CLIs installed on PATH (optional)"))
        t)
    (ltl/doctor--out "ℹ init-agent-cli not loaded")
    t))

;;;
;;; Font Check
;;;

(defvar ltl/required-fonts
  '("Source Code Pro" "Droid Sans Fallback")
  "List of fonts required by this configuration.")

(defun ltl/doctor-check-fonts ()
  "Check if required fonts are installed."
  (if (not (display-graphic-p))
      (progn
        (ltl/doctor--out "ℹ Running in terminal mode, font check skipped")
        t)
    (let ((missing '()))
      (dolist (font ltl/required-fonts)
        (unless (find-font (font-spec :name font))
          (push font missing)))
      (if missing
          (progn
            (ltl/doctor--out "⚠ Missing fonts: %s" (string-join (nreverse missing) ", "))
            (ltl/doctor--out "  Run ./install-fonts.sh or M-x load-file RET install-fonts.el")
            nil)
        (ltl/doctor--out "✓ All required fonts installed")
        t))))

;;;
;;; Language Server Check
;;;

(defvar ltl/language-servers
  '(("gopls" . "Go language server")
    ("clangd" . "C/C++ language server")
    ("rust-analyzer" . "Rust language server")
    ("pylsp" . "Python language server")
    ("pyright" . "Python type checker")
    ("typescript-language-server" . "TypeScript/JavaScript language server"))
  "List of language servers used by this configuration.")

(defun ltl/doctor-check-language-servers ()
  "Check if language servers are installed."
  (ltl/doctor--out "Checking language servers...")
  (let ((missing '())
        (found '()))
    (dolist (lsp ltl/language-servers)
      (if (executable-find (car lsp))
          (push lsp found)
        (push lsp missing)))
    (when found
      (ltl/doctor--out "✓ Found language servers:")
      (dolist (lsp (nreverse found))
        (ltl/doctor--out "  - %s (%s)" (car lsp) (cdr lsp))))
    (when missing
      (ltl/doctor--out "ℹ Missing language servers (install as needed):")
      (dolist (lsp (nreverse missing))
        (ltl/doctor--out "  - %s: %s" (car lsp) (cdr lsp))))
    t))

;;;
;;; Emacs Version Check
;;;

(defun ltl/doctor-check-emacs-version ()
  "Check if Emacs version meets requirements."
  (let ((required-version "29"))
    (if (version< emacs-version required-version)
        (progn
          (ltl/doctor--out "✗ Emacs version too old: %s (required: %s+)"
                           emacs-version required-version)
          nil)
      (ltl/doctor--out "✓ Emacs version: %s" emacs-version)
      (when (>= emacs-major-version 30)
        (ltl/doctor--out "  ℹ Emacs 30+ (built-in which-key, editorconfig, native-comp)"))
      t)))

;;;
;;; Directory Structure Check
;;;

(defun ltl/doctor-check-directories ()
  "Check if required directories exist."
  (let ((dirs '("lisp" "etc" "var" "elpaca")))
    (ltl/doctor--out "Checking directory structure...")
    (dolist (dir dirs)
      (let ((path (expand-file-name dir user-emacs-directory)))
        (if (file-directory-p path)
            (ltl/doctor--out "✓ Directory exists: %s" dir)
          (ltl/doctor--out "⚠ Directory missing: %s (will be created)" dir))))
    t))

;;;
;;; Package Manager Check
;;;

(defun ltl/doctor-check-elpaca ()
  "Check if Elpaca is properly installed."
  (ltl/doctor--out "Checking Elpaca installation...")
  (if (featurep 'elpaca)
      (progn
        (ltl/doctor--out "✓ Elpaca is loaded (installer v%s%s)"
                         (if (boundp 'elpaca-installer-version)
                             elpaca-installer-version
                           "unknown")
                         (if (fboundp 'elpaca--queued)
                             (format ", %d queued packages" (length (elpaca--queued)))
                           ""))
        t)
    (ltl/doctor--out "✗ Elpaca is not loaded")
    nil))

;;;
;;; Tree-sitter Check
;;;

(defun ltl/doctor-check-tree-sitter ()
  "Check if tree-sitter grammars are installed."
  (if (not (fboundp 'treesit-available-p))
      (progn
        (ltl/doctor--out "ℹ Tree-sitter not available in this Emacs build")
        t)
    (if (treesit-available-p)
        (progn
          (ltl/doctor--out "✓ Tree-sitter is available")
          (let ((langs '(go python rust c cpp typescript tsx javascript)))
            (dolist (lang langs)
              (if (treesit-language-available-p lang)
                  (ltl/doctor--out "  ✓ Grammar installed: %s" lang)
                (ltl/doctor--out "  ⚠ Grammar missing: %s" lang))))
          t)
      (ltl/doctor--out "⚠ Tree-sitter not available")
      (ltl/doctor--out "  Run: M-x ltl/setup-install-grammars")
      nil)))

;;;
;;; Vterm / Agent TTY Check
;;;

(defun ltl/doctor-check-vterm ()
  "Check vterm package, native module, and compile-time tools."
  (ltl/doctor--out "Checking vterm (AI agent TTY)...")
  (let* ((pkg (locate-library "vterm"))
         (mod (or (and (fboundp 'ltl/vterm--module-loaded-p)
                       (ltl/vterm--module-loaded-p))
                  (locate-library "vterm-module")))
         (missing (and (fboundp 'ltl/vterm--missing-build-tools)
                       (ltl/vterm--missing-build-tools)))
         (hint (if (fboundp 'ltl/vterm--install-hint)
                   (ltl/vterm--install-hint)
                 "sudo apt install -y build-essential cmake libtool-bin libvterm-dev")))
    (cond
     ((not (and (boundp 'module-file-suffix) module-file-suffix))
      (ltl/doctor--out "✗ This Emacs has no dynamic module support; vterm cannot load")
      nil)
     ((and pkg mod)
      (ltl/doctor--out "✓ vterm ready (%s)" (file-name-nondirectory mod))
      t)
     (pkg
      (ltl/doctor--out "⚠ vterm package is installed, but vterm-module is not compiled")
      (when missing
        (ltl/doctor--out "  Missing build tools: %s" (mapconcat #'identity missing "; ")))
      (ltl/doctor--out "  Run: M-x ltl/vterm-setup (or C-c c V)")
      (ltl/doctor--out "  Manual fallback: %s" hint)
      t)
     (t
      (ltl/doctor--out "⚠ vterm is not installed yet (Elpaca will fetch it)")
      (when missing
        (ltl/doctor--out "  Missing build tools: %s" (mapconcat #'identity missing "; ")))
      (ltl/doctor--out "  Run: M-x ltl/vterm-setup (or C-c c V)")
      (ltl/doctor--out "  Manual fallback: %s" hint)
      t))))

;;;
;;; Main Doctor Command
;;;

(define-derived-mode ltl/doctor-mode special-mode "Doctor"
  "Major mode for `*ltl-doctor*' diagnostic reports."
  (setq-local revert-buffer-function (lambda (&rest _) (ltl/doctor))))

(defun ltl/doctor--run ()
  "Execute all health checks and emit report via `ltl/doctor--out'."
  (let ((results '())
        (start-time (current-time)))
    (ltl/doctor--out "═══════════════════════════════════════════════════")
    (ltl/doctor--out "  Emacs Configuration Health Check")
    (ltl/doctor--out "  %s" (format-time-string "%Y-%m-%d %H:%M:%S"))
    (ltl/doctor--out "═══════════════════════════════════════════════════")
    (ltl/doctor--out "")

    (dolist (spec '(("Emacs Version"    . ltl/doctor-check-emacs-version)
                    ("Startup Modules"  . ltl/doctor-check-modules)
                    ("Invariants"       . ltl/doctor-check-invariants)
                    ("Directories"      . ltl/doctor-check-directories)
                    ("Elpaca"           . ltl/doctor-check-elpaca)
                    ("Executables"      . ltl/doctor-check-executables)
                    ("AI Agent CLIs"    . ltl/doctor-check-agents)
                    ("Fonts"            . ltl/doctor-check-fonts)
                    ("Language Servers" . ltl/doctor-check-language-servers)
                    ("Tree-sitter"      . ltl/doctor-check-tree-sitter)
                    ("Vterm"            . ltl/doctor-check-vterm)))
      (push (cons (car spec) (funcall (cdr spec))) results)
      (ltl/doctor--out ""))

    (ltl/doctor--out "ℹ If Emacs feels sticky while typing, run M-x ltl/profile-cpu (C-c t P)")
    (ltl/doctor--out "  or run `make check' from ~/.emacs.d for batch verification.")
    (ltl/doctor--out "")
    (ltl/doctor--out "═══════════════════════════════════════════════════")
    (ltl/doctor--out "  Summary")
    (ltl/doctor--out "═══════════════════════════════════════════════════")
    (let ((passed 0)
          (failed 0))
      (dolist (result (nreverse results))
        (if (cdr result)
            (progn
              (ltl/doctor--out "  ✓ %s" (car result))
              (setq passed (1+ passed)))
          (ltl/doctor--out "  ✗ %s" (car result))
          (setq failed (1+ failed))))
      (ltl/doctor--out "")
      (ltl/doctor--out "Checks passed: %d/%d" passed (+ passed failed))
      (ltl/doctor--out "Time elapsed: %.2f seconds"
                       (float-time (time-subtract (current-time) start-time)))
      (ltl/doctor--out "═══════════════════════════════════════════════════")
      (if (> failed 0)
          (ltl/doctor--out "⚠ Some checks failed. See details above or README.md.")
        (ltl/doctor--out "✓ All checks passed! Your configuration is healthy."))
      (= failed 0))))

;;;###autoload
(defun ltl/doctor ()
  "Run all configuration health checks.
Interactively displays the report in `*ltl-doctor*' (`g' refreshes, `q' quits).
In batch mode, writes directly to stdout."
  (interactive)
  (if noninteractive
      (let ((ltl/doctor--output-buffer nil))
        (ltl/doctor--run))
    (let ((buf (get-buffer-create "*ltl-doctor*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer))
        (ltl/doctor-mode))
      (let ((ltl/doctor--output-buffer buf)
            (ok nil))
        (setq ok (ltl/doctor--run))
        (with-current-buffer buf
          (goto-char (point-min)))
        (pop-to-buffer buf)
        ok))))

;;;###autoload
(defun ltl/doctor-quick-check ()
  "Perform quick health check and return status."
  (and (ltl/doctor-check-emacs-version)
       (ltl/doctor-check-elpaca)))

(provide 'init-doctor)
;;; init-doctor.el ends here
