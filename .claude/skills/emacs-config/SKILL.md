---
name: emacs-config
description: Ground rules for editing this Emacs configuration — it is a literate Org config on NixOS with the emacs-pwayl (native Wayland/Skia, non-IGC) build under Sway. Load this before changing README.org, init.el, early-init.el, or any use-package block, and before adding, removing or configuring a package.
---

# Editing this Emacs configuration

## The .el files are generated — never edit them

`init.el` and `early-init.el` are tangled from the `#+begin_src emacs-lisp`
blocks in `README.org`. Both carry the header *"Tangled from README.org — do
not edit by hand"*. The next tangle overwrites anything written directly into
them.

- Make every change as a source block in `README.org`.
- Which file a block feeds comes from the `:header-args:emacs-lisp:` property
  of its section — `:tangle early-init.el` on *Early Init*, `:tangle init.el`
  on *Init* and every top-level section after it. The global default on line 4
  is `:tangle no`.
- Only `emacs-lisp` blocks tangle. The `yaml`, `nix` and `authinfo` blocks are
  illustrations.
- Commit the regenerated `.el` files together with the `README.org` change.
  Both are tracked, and **the stale tangle is what actually boots.**

## Verify with `check_config` after every edit

Call the `check_config` tool. It re-tangles `README.org` in a scratch
directory, reports whether the checked-in `.el` files are still in sync, and
byte-compiles the result. Fix whatever it reports before saying you are done.

A change is not finished when the prose reads well. It is finished when
`check_config` comes back in sync and clean.

Warnings about free variables from packages not on the load-path of the
subprocess doing the compile are expected noise — Elpaca installs under
`var/elpaca/`, and the batch compile subprocess does not activate them.

Indent new source blocks with **spaces, not tabs**. Org re-indents tab-indented
blocks differently across versions, which rewrites the whole file and buries
the real change in a whitespace diff.

## Packages come from Elpaca, not Nix

Nix supplies only the Emacs binary and tree-sitter grammars. Third-party
packages are installed and built by Elpaca under `var/elpaca/`.

- Elpaca-managed `use-package` forms use `:ensure t` (or an explicit recipe,
  e.g. `:ensure (:host github :repo "owner/repo")` when the package is not in
  an archive). **Never** add `:straight t`.
- Built-in Emacs libraries and Nix-supplied extras (`mu4e`) keep `:ensure nil`.
- The Elpaca installer is in the *Init → Bootstrap* block, before any
  `use-package` form; `elpaca-use-package-mode` must be active when they are
  expanded.
- `package-enable-at-startup` stays nil in `early-init.el`; `package-archives`
  is left alone for Elpaca's archive metadata.
- For Elpaca-managed packages, startup `:hook`s must target
  `elpaca-after-init-hook`, not `after-init-hook`: Elpaca runs the
  `use-package` blocks inside `after-init-hook`, so an `after-init-hook` added
  there never fires (leaves `vertico-mode` / `tabspaces-mode` off). Built-in
  libraries such as `which-key` keep `after-init-hook`.
- After a package change, run `emacs --batch` once (or start Emacs) so Elpaca
  installs it, then verify startup has no missing-package errors.

## `user-emacs-directory` is not the config root

`early-init.el` repoints it at `~/.emacs.d/var/`, so a bare
`user-emacs-directory` names the *state* directory. For a path inside the
config repository use `my-gptel-config-root` or
`(file-name-directory my/literate-config-file)`.

## Environment quirks that have already burned someone

- **Window system is `pwayl`** (`emacs-pwayl`, native Wayland/Skia), not PGTK
  and not X11; `system-configuration-features` has `PWAYL` and there is no GTK.
  The PGTK knobs (`pgtk-wait-for-event-timeout`,
  `pgtk-use-im-context-on-new-connection`) are unbound here; the only public
  pwayl knob is `pwayl-initialized`.
- **pwayl sets `DISPLAY` to the Wayland socket name** (`wayland-0`), so a
  `DISPLAY` test does not mean X11, and no X tools are installed.
- **Not IGC**: stock collector, so `gc-cons-*` is live. The config ran the
  IGC/MPS branch until that was reverted — the incremental collector did not
  reclaim garbage over multi-day daemon uptimes (~4 GB committed, 4.6 GB RSS).
  `igc-step-interval` is
  the only knob an IGC build would have and it is unbound here — always guard
  with `boundp`. `igc-step-multiplier` and `igc-cons-threshold` do not exist.
  `focus-out-hook` was removed in Emacs 28; use `after-focus-change-function`.
- **Clipboard**: GUI frames use the Wayland clipboard natively. The `xclip`
  shim is tty-only, via `tty-setup-hook`, and guarded by
  `:if (locate-library "xclip")` so a failed or missing Elpaca install cannot
  leave the hook calling a void `xclip-mode`.
- `read-process-output-max` stays at 1 MiB. Larger values defeat themselves
  against the Linux `fs.pipe-max-size` cap — the `F_SETPIPE_SZ` fcntl fails
  silently and leaves the pipe at 64 kB.

## Do not reintroduce what was deliberately removed

Check `git log` before "restoring" anything that looks missing:

- `native-comp-deferred-compilation` (use `native-comp-jit-compilation`)
- `idle-update-delay` (removed in Emacs 30)
- `eglot-events-buffer-size` (obsolete since Eglot 1.16 — use
  `eglot-events-buffer-config`)
- **Evil / Meow** — no modal editing here, by choice
- **Flycheck** — diagnostics are Flymake's, under `C-c e`. Running both
  double-reports every error.

## LLM configuration

`gptel` has exactly one backend: **DeepSeek**. The key is read lazily by
`my-gptel-key` — `~/.authinfo.gpg`, then `DEEPSEEK_API_KEY`, then a prompt.
Never commit a key. Do not add a second backend or a proxy unless asked.

## Vendored code

`site-lisp/templ-ts-mode/` is third-party, not config. It is a gitlink with no
`.gitmodules` entry, so a fresh clone leaves it empty. Leave it alone.
