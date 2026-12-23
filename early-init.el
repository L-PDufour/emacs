;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-
;;; Commentary:
;; Tangled from README.org — do not edit by hand.
;;; Code:

(setq gc-cons-threshold most-positive-fixnum
	  gc-cons-percentage 0.6)

(add-hook 'emacs-startup-hook
		  (lambda ()
			(setq gc-cons-threshold (* 16 1024 1024)
				  gc-cons-percentage 0.1)))

;; Inert on the pwayl build; kept so the config still works if the
;; IGC branch is restored.  `igc-step-interval' was the branch's only
;; knob, and it did not keep the heap bounded in practice.
(when (boundp 'igc-step-interval)
  (setq igc-step-interval 0.1))

(defvar my--file-name-handler-alist
  (default-toplevel-value 'file-name-handler-alist))

(unless noninteractive
  (set-default-toplevel-value
   'file-name-handler-alist
   (if (locate-file-internal "calc-loaddefs.el" load-path)
	   nil
	 (list (rassq 'jka-compr-handler my--file-name-handler-alist))))
  (add-hook 'emacs-startup-hook
			(lambda ()
			  (set-default-toplevel-value
			   'file-name-handler-alist
			   (delete-dups (append file-name-handler-alist
									my--file-name-handler-alist))))
			101))

(unless noninteractive
  ;; Hide the mode line until init installs the real one.
  (put 'mode-line-format 'initial-value
	   (default-toplevel-value 'mode-line-format))
  (setq-default mode-line-format nil)

  (setq-default inhibit-redisplay t
				inhibit-message t)

  (defun my--reset-inhibited-vars ()
	"Restore redisplay, messages, and the mode line after startup."
	(setq-default inhibit-redisplay nil
				  inhibit-message nil)
	(unless (default-toplevel-value 'mode-line-format)
	  (setq-default mode-line-format
					(get 'mode-line-format 'initial-value)))
	(remove-hook 'post-command-hook #'my--reset-inhibited-vars))

  (add-hook 'post-command-hook #'my--reset-inhibited-vars -100)
  (add-hook 'emacs-startup-hook #'my--reset-inhibited-vars 101))

(setq read-process-output-max (* 1024 1024))
(setq process-adaptive-read-buffering nil)

(setq user-emacs-directory (expand-file-name "var/" "~/.emacs.d/"))
(unless (file-directory-p user-emacs-directory)
  (make-directory user-emacs-directory t))

(setq package-enable-at-startup nil)

;; emacs-pwayl reports 31.1.50 (a dev build of the wayland-31 branch), which
;; Elpaca's release table prefix-matches to 31.1 and warns about as a newer
;; dev core.  Pre-bind the same date it would assign so `elpaca.el''s defvar
;; keeps this value and does not emit the warning on every startup.
(defvar elpaca-core-date (list 20260824))

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (get-buffer-create "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

(require 'use-package)
(setq use-package-always-ensure nil)
(elpaca elpaca-use-package
  (elpaca-use-package-mode))

(when (featurep 'native-compile)
  ;; `native-comp-deferred-compilation' is the obsolete alias of
  ;; `native-comp-jit-compilation'; setting only the latter suffices.
  (setq native-comp-jit-compilation t
		native-comp-async-report-warnings-errors 'silent
		native-comp-warning-on-missing-source nil)
  (when (fboundp 'startup-redirect-eln-cache)
	(startup-redirect-eln-cache
	 (expand-file-name "eln-cache/" user-emacs-directory))))

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(horizontal-scroll-bars) default-frame-alist)

(setq menu-bar-mode nil
	  tool-bar-mode nil
	  scroll-bar-mode nil)

;; Never pop GUI dialogs — keep everything in the minibuffer.
(setq use-file-dialog nil
	  use-dialog-box nil)

(setq frame-resize-pixelwise t
	  frame-inhibit-implied-resize t
	  frame-title-format '("%b – Emacs")
	  icon-title-format frame-title-format)

(setq inhibit-startup-screen t
	  inhibit-startup-echo-area-message user-login-name
	  inhibit-startup-buffer-menu t
	  initial-scratch-message nil
	  initial-major-mode 'fundamental-mode)

(setq auto-mode-case-fold nil)
;; `winner-mode' itself is enabled in init.el — enabling it here too
;; loaded winner.el during early-init for no benefit.

(defun toggle-delete-other-windows ()
  "Delete other windows in frame if any, or restore previous window config."
  (interactive)
  (if (and (bound-and-true-p winner-mode)
		   (equal (selected-window) (next-window)))
	  (winner-undo)
	(delete-other-windows)))

(global-set-key (kbd "C-x 1") #'toggle-delete-other-windows)

;; No `idle-update-delay': redisplay stopped consulting it in Emacs 30
;; and master removed the variable entirely.
(setq inhibit-compacting-font-caches t
	  ffap-machine-p-known 'reject)
;; Skip expensive rendering mid-scroll
(setq fast-but-imprecise-scrolling t)
(set-language-environment "UTF-8")
(setq default-input-method nil)

;; From minimal-emacs.d
(setq load-prefer-newer t)           ; never load stale byte-code
(setq ad-redefinition-action 'accept) ; silence advice redefinition noise
;; GUI is `emacs-pwayl' (frame type `pwayl', native Wayland): the event
;; loop and keyboard input live in C (src/pwaylterm.c) and expose no
;; tuning knobs — only `pwayl-initialized' is public, versus PGTK's
;; `pgtk-wait-for-event-timeout' / `pgtk-use-im-context-on-new-connection'.
;; Those PGTK settings were dropped along with the GTK build; keep no
;; guarded copies, since nothing here runs on PGTK any more.

(provide 'early-init)
;;; early-init.el ends here
