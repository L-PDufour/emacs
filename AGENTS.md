# AGENTS.md

Emacs configuration for **NixOS + Sway (Wayland) on the `emacs-pwayl`
build** — a native-Wayland/Skia port from the `wayland-31` branch, not
PGTK and not IGC.

## Literate config — edit README.org, not the .el files

`init.el` and `early-init.el` are **references**: they are tangled (generated)
from the source blocks in `README.org` and both files carry the header
`Tangled from README.org — do not edit by hand`.

- Make all config changes as `#+begin_src emacs-lisp` blocks in `README.org`.
- Re-tangle after editing: saving `README.org` inside Emacs does it
  automatically (`my/org-babel-tangle-config`, *Literate Config* section);
  otherwise run `C-c C-v t` / `M-x org-babel-tangle`. Either regenerates
  both `early-init.el` and `init.el`.
- Commit the regenerated `.el` files together with the `README.org` change —
  both are tracked, and a stale tangle is what actually runs at startup.
- Which file a block feeds comes from the `:header-args:emacs-lisp:` property
  of its section: `:tangle early-init.el` on *Early Init*, `:tangle init.el`
  on *Init* and every top-level section after it. The global default on line 4
  is `:tangle no`, so a block tangles only where a section or the block itself
  overrides it.
- Only `emacs-lisp` blocks tangle. The `yaml`, `nix` and `authinfo` blocks in
  the prose are illustrations and never reach a `.el` file.
- Tangle with the same Emacs you run this config on. Older Org versions
  re-indent the tab-indented blocks differently and rewrite the whole file,
  burying the real change in a whitespace diff.
- Do not hand-edit `init.el` / `early-init.el` directly — the next tangle
  overwrites your changes.

## Packages come from Elpaca, not Nix

- Nix supplies only the Emacs binary and tree-sitter grammars; third-party
  packages are installed and built by **Elpaca** under `var/elpaca/`.
- Elpaca-managed `use-package` forms use `:ensure t` (or an explicit recipe
  like `:ensure (:host github :repo ...)`). Built-in Emacs libraries and
  Nix-supplied extras (`mu4e`) keep `:ensure nil`. **Never** add `:straight t`.
- The Elpaca installer lives in the *Init → Bootstrap* block; it runs before
  any `use-package` form because `elpaca-use-package-mode` must be active
  when those forms are expanded.
- `package-enable-at-startup` stays nil in `early-init.el` (Elpaca activates
  packages itself), and `package-archives` is left alone for archive metadata.
- In Elpaca-managed packages, hook startup modes on `elpaca-after-init-hook`
  (not `after-init-hook`): their `use-package` blocks run *inside*
  `after-init-hook`, so an `after-init-hook` they add would never fire.
  Built-in libraries (`which-key`) keep `after-init-hook`.
- `elpa/` and `var/*` are gitignored (runtime/cache state); the Elpaca tree
  lives under `var/elpaca/`.

## Runtime state lives under `var/`

`early-init.el` repoints `user-emacs-directory` to `~/.emacs.d/var/`, so all
generated state (autosave, recentf, saveplace, history, eln-cache, transient,
tramp, etc.) is kept out of the config root. Note this means a bare
`user-emacs-directory` reference resolves to `var/`.

## Environment quirks

- **Window system is `pwayl`**, not PGTK and not X11:
  `system-configuration-features` contains `PWAYL`, `(framep (selected-frame))`
  is `pwayl`, and there is no GTK. The PGTK knobs that used to live in
  `early-init.el` (`pgtk-wait-for-event-timeout`,
  `pgtk-use-im-context-on-new-connection`) are unbound here and were dropped;
  the only public knob is `pwayl-initialized`. Don't add `pgtk-*` or `x-*`
  settings expecting an effect.
- **pwayl sets `DISPLAY` to the Wayland socket name** (`wayland-0`, see
  `x-open-connection` in `lisp/term/pwayl-win.el`). A `DISPLAY` test therefore
  does not mean X11, and there are no X tools (`xclip`, `xsel`, `xdotool`)
  installed. `xclip.el` prefers `wl-copy`, so it still works on tty frames.
- **Not IGC**: the stock collector, so `gc-cons-*` is the live mechanism. The
  config ran the IGC/MPS branch until that was reverted: the incremental
  collector did not reclaim garbage over multi-day daemon uptimes (~4 GB
  committed, 4.6 GB RSS, most of it string data that one full collect
  released). The stock collector's periodic full collections keep that from
  accumulating. The
  `igc-step-interval` block is guarded by `boundp` and inert (`igc-step-multiplier`,
  `igc-cons-threshold` do NOT exist, and neither does anything else IGC on this
  build). `focus-out-hook` is gone (removed in 28); use
  `after-focus-change-function`.
- **Clipboard**: GUI frames use the Wayland clipboard natively (`gui-set-selection`
  works with no external tool); the `xclip` shim is `:if (locate-library "xclip")`
  and tty-only, via `tty-setup-hook`. Without the guard a failed or missing
  Elpaca install leaves the hook firing on every `emacsclient -t` frame and
  dying on a void `xclip-mode`.
- `read-process-output-max` stays at 1 MiB — larger values defeat themselves
  against the Linux `fs.pipe-max-size` (1 MiB) cap; the `F_SETPIPE_SZ` fcntl
  fails silently and leaves the pipe at 64 kB.
- Do not reintroduce obsolete/dead code that has been deliberately removed:
  `native-comp-deferred-compilation` alias (use `native-comp-jit-compilation`),
  `idle-update-delay` (removed in Emacs 30), `eglot-events-buffer-size`
  (obsolete since Eglot 1.16 — use `eglot-events-buffer-config`), redundant
  `mode-line` cache hooks.
- Packages deliberately dropped, not merely unconfigured: **Evil**/Meow (no
  modal editing — plain Emacs bindings plus the repeat maps), and **Flycheck**
  (diagnostics are Flymake's, under `C-c e`; running both double-reports every
  error). Do not add them back.

## LLM config

`gptel` has exactly one backend: **DeepSeek** at `api.deepseek.com`. The key
is read lazily by `my-gptel-key` — `~/.authinfo.gpg`
(`machine api.deepseek.com login apikey password …`), then `DEEPSEEK_API_KEY`,
then a prompt. Never commit a key, and do not add a second backend or a proxy
without being asked for one.

## Verification

There is **no test/lint/build tooling** in this repo. Verify a change by:
1. Tangling from `README.org`, and checking `git diff` on the `.el` files
   shows only the region you meant to touch.
2. Byte-compiling the result (`emacs -Q -l early-init.el --batch -f
   batch-byte-compile init.el`) to catch read errors and malformed
   `use-package` forms. Loading `early-init.el` first is required: it
   bootstraps Elpaca and enables `elpaca-use-package-mode`, which advises
   `use-package`'s `:ensure` handling at macro-expansion time. Warnings about
   free variables from packages not on the batch load-path are expected noise.
3. Launching Emacs and checking startup for errors / unexpected modeline output.

Steps 1 and 2 are also available as one call — `my-gptel-check-config`,
exposed to gptel as the `check_config` tool (*Agentic gptel* section). It
tangles into a scratch directory, diffs the result against the checked-in
`.el` files, and byte-compiles in a subprocess, touching nothing in the
working tree. Indent new source blocks with spaces, not tabs, so the tangle
is stable across Org versions.

## Agent definitions and skills

- `agents/config-reviewer.md` — a `gptel-agent` sub-agent that reviews a
  pending change to this config. Picked up via `gptel-agent-dirs`.
- `.claude/skills/emacs-config/SKILL.md` — these conventions as a loadable
  skill. `gptel-agent` builds its own system prompt and does **not** read this
  file, so anything an agent must know has to live in the skill as well. Keep
  the two in step.

## Vendored packages

`site-lisp/templ-ts-mode/` is a vendored standalone package (a separate git
repo) for the `templ` language. Treat it as third-party, not config.

It is recorded as a **gitlink** (`160000`) with no `.gitmodules` entry, so a
fresh `git clone` leaves the directory empty and nothing tells git where to
fetch it from. Nothing here depends on it at startup, so this is untidy rather
than broken — but either add a `.gitmodules` entry or commit the files
outright before relying on a clean clone.
