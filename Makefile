EMACS ?= emacs
ROOT  := $(abspath $(dir $(lastword $(MAKEFILE_LIST))))

.PHONY: check lock doctor

## Run full startup smoke test, config invariants, and byte-compile check.
check:
	@$(EMACS) --batch --eval '(setq after-init-time nil)' --load "$(ROOT)/early-init.el" --load "$(ROOT)/init.el" --load "$(ROOT)/scripts/check.el"

## Regenerate elpaca-lock.el from the currently installed Elpaca packages.
lock:
	@$(EMACS) --batch --eval '(setq after-init-time nil)' --load "$(ROOT)/early-init.el" --load "$(ROOT)/init.el" --eval '(progn (run-hooks (quote after-init-hook)) (elpaca-wait) (elpaca-write-lock-file "$(ROOT)/elpaca-lock.el") (message "✓ Wrote %s" "$(ROOT)/elpaca-lock.el"))'

## Run ltl/doctor in batch mode.
doctor:
	@$(EMACS) --batch --eval '(setq after-init-time nil)' --load "$(ROOT)/early-init.el" --load "$(ROOT)/init.el" --eval '(progn (run-hooks (quote after-init-hook)) (elpaca-wait) (ltl/doctor))'
