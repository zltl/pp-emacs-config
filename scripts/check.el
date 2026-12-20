;;; check.el --- Batch startup, invariant, and byte-compile check -*- lexical-binding: t -*-

;;; Commentary:
;; Run via `make check'. Verifies that the entire configuration loads
;; cleanly, core invariants hold, and every module under `lisp/' compiles.

;;; Code:

(require 'cl-lib)
(require 'bytecomp)

(declare-function elpaca-wait "elpaca")
(defvar ltl/failed-modules)
(defvar ltl/custom-file)
(defvar ltl/agent-backends)
(defvar on-first-file-hook)

(setq after-init-time (current-time))
(run-hooks 'after-init-hook)
(elpaca-wait)
(unless elpaca-after-init-time
  (setq elpaca-after-init-time (current-time))
  (run-hooks 'elpaca-after-init-hook))

(when ltl/failed-modules
  (error "Failed modules during startup: %S" ltl/failed-modules))

;; Core invariants
(cl-assert (string= custom-file ltl/custom-file))
(cl-assert (eq (car completion-styles) 'orderless))
(cl-assert (not (bound-and-true-p vertico-prescient-enable-filtering)))
(cl-assert delete-selection-mode)
(cl-assert (memq 'recentf-mode on-first-file-hook))
(cl-assert (not (boundp 'on-first-file-hook-hook)))
(cl-assert (locate-library "wgrep"))
(cl-assert (locate-library "dape"))
(cl-assert (locate-library "clipetty"))
(cl-assert (bound-and-true-p global-clipetty-mode))
(cl-assert (bound-and-true-p doom-modeline-mode))
(cl-assert (or (not (file-exists-p ltl/elpaca-lock-file))
               (equal elpaca-lock-file ltl/elpaca-lock-file)))
(cl-assert (assq 'agy ltl/agent-backends))

;; Byte-compile every module under lisp/ into a throwaway temp dir.
(let* ((root (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
       (tmp (make-temp-file "emacs-check-" t))
       (byte-compile-dest-file-function
        (lambda (src)
          (expand-file-name (concat (file-name-base src) ".elc") tmp)))
       (files (sort (directory-files-recursively
                     (expand-file-name "lisp" root)
                     (rx ".el" eos))
                    #'string<))
       (failures nil))
  (unwind-protect
      (dolist (f files)
        (unless (byte-compile-file f)
          (push f failures)))
    (delete-directory tmp t))
  (when failures
    (error "Byte-compile failed for: %S" (nreverse failures)))
  (message "✓ Verified startup, invariants, and %d Lisp modules." (length files)))

;;; check.el ends here
