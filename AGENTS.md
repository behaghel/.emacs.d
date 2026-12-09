# Repository Guidelines

## Coding-agent sessions (Pi)

For tasks that edit repository files:

1. Run `git status --short --branch` before editing. Preserve existing changes; never discard, stash, or overwrite someone else's work without permission.
2. Check `command -v as`: it must resolve to the shared `agent-session`, not a system assembler. If missing or an assembler, bootstrap from a checkout with `devenv -q shell -- as …`. The shared module is pinned through `devenv.yaml` and launches `pi` by default.
3. If already in this task's managed worktree, verify with `as . list --inspect --json` and continue there. A new agent conversation is not a reason to allocate another worktree. Invalid or missing metadata is not permission to repair or replace a session.
4. Otherwise use `as <task-slug> create --json` and its returned `session.worktreePath` and `session.branch`. Do not use `start` from an existing agent: it launches nested Pi. Human operators may use `as <task-slug> start`.
5. Keep edits on the worktree's `agent/` branch or a task-specific `feat/`, `fix/`, `docs/`, or `chore/` branch there. Use absolute worktree paths for read/edit/write tools; a command's `cd` does not relocate later tool calls.
6. Creation requires a clean primary checkout on its upstream default branch. If blocked, report and ask Hubert; never switch the user's primary branch, move changes, relax guards, or fabricate a session. Initial adoption must be committed before creating sessions.
7. Prefer `as <task-slug> run <command> [args...]` from any checkout; it selects the worktree and enters quiet devenv. Do not add a redundant outer `cd … && devenv -q shell --`. Inside the managed worktree, `as . run …` is equivalent. Use explicit `sh -c` for pipelines and `as <task-slug> doctor --json` for diagnostics. Named `run` does not relocate subsequent tools. `as . cd` requires shell integration; `agent-session . cd` only prints the path.
8. Keep commits coherent and verified. Interactive Pi sessions preserve configured authorship and signing; never disable signing to bypass a locked token. Host-launched Herbert Engineer using its trusted GitHub App publication path instead records ordinary private checkpoints with its host-supplied Engineer identity and process-local unsigned-commit settings, without changing repository or personal Git configuration or requesting per-task exceptions. The publication host creates the public commit through the selected App and requires positive signature verification before publishing its branch or PR; an unsigned local checkpoint is not publication identity. This checkpoint contract does not apply to interactive Pi or authorise direct code push, merge or deployment by Engineer. When interactive publishing is requested, push the signed task branch and open/update its PR; report tests, commit, worktree, and check state. Never merge or deploy automatically.
9. Do not repair, force-clean, or remove other sessions without explicit permission. Offer `as <task-slug> finish --dry-run` from another checkout after review/merge rather than deleting the invoking worktree. Doctor findings are not permission to mutate resources.

Only ignored `devenv.local.nix`, `devenv.local.yaml`, and `.envrc.local` are linked into worktrees. Never link or copy `private/`, credentials, `var/`, `straight/`, private Pi histories, `.pi/npm/`, or generated agent configuration. Pi resources use native Pi package management, not devenv-generated client configuration. Read-only questions do not require a worktree.

## Purpose
- This repository is an Emacs configuration written mostly in Emacs Lisp.
- Optimize for safe batch loading, predictable module boundaries, stable interactive UX, and small local changes over broad rewrites.
- Tracked Elisp is authoritative; edit it directly rather than generating config from Org. See `core/README.md`.

## Agent Inputs
- No Cursor rules were found in `.cursor/rules/`.
- No `.cursorrules` file was found.
- No Copilot instructions file was found at `.github/copilot-instructions.md`; treat this `AGENTS.md` as the canonical agent guidance.

## Project Layout
- `init.el`: main entry point; sets `user-emacs-directory`, bootstraps packages, loads modules.
- `early-init.el`: early startup tuning.
- `core/`: always-on infrastructure such as paths, package bootstrap, predicates, startup, and keybind foundations.
- `modules/lang/`: language-specific configuration; `modules/interactive/`: interactive-only modules grouped by category like `editing/`, `navigation/`, `email/`, `ui/`.
- `modules/writing/`: writing helpers that are still loaded from the legacy path.
- `packages/`: local package-style libraries intended to be reusable/extractable; keep defaults neutral and activate/configure them from modules.
- `lisp/`: shared local libraries such as `hub-utils.el`, `hub-keys.el`, `hub-struct.el`.
- `test/`: ERT tests and test helpers.
- `scripts/`: repo-local validation helpers used by hooks and CI; `etc/`: static assets; `var/`: runtime state files.
- `private/setup.el`: gitignored sensitive local overrides only; it is not the normal place for personal configuration and should ideally remain empty.

## Architecture Rules
- Keep runtime layers explicit: `core` is always available; `interactive` is loaded only outside batch unless forced.
- Batch sessions must not expose `modules/interactive` on `load-path`; CI lint checks this.
- Keep package/library defaults neutral and reusable. Place extractable local packages under `packages/`; put normal personal configuration and activation in tracked config modules under the relevant domain/category; use `private/setup.el` only for secrets or values that truly cannot be committed.
- Do not add new tracked files under the retired `settings/` directory.
- Module feature names should be namespaced by category, not by `hub/`; examples: `navigation/perspective-auto`, `email/view`.
- Repo-specific function and variable names should use the `hub/` prefix.
- Put generic helpers in `lisp/` only when they are shared by multiple modules.
- Keep interactive-only dependencies out of always-on code unless guarded.
- Evil normal state is the default for all modes. Emacs state is exception-based; each exception is registered in `editing/evil.el` with a justifying comment. Bépo ctsr rotation requires normal or motion state and does not apply in emacs state.

## Environment And Setup
- Preferred workflow: enable `direnv` and run `direnv allow` at repo root.
- In managed worktrees, prefer `as <task-slug> run <command> [args...]` (or `as . run …` there); it enters quiet devenv. Otherwise use `devenv -q shell -- <command>` to match local hooks and CI.
- `devenv.nix` defines convenience scripts and pre-commit hooks; check it before inventing new commands.
- When a general tool dependency is missing from the development environment, install it through `devenv.nix` instead of reimplementing that capability inside repo code.
- Exception: LaTeX packages expected by Emacs document/export workflows must be added in `~/nixos-config/`, not only in this repo's `devenv.nix`. The canonical Home Manager linkage lives in `~/nixos-config/modules/home/emacs/texlive.nix`, re-exported by `~/nixos-config/modules/home/texlive/default.nix`, so GUI Emacs and system activation get the same TeX Live closure.
- CI and many local checks run with `HOME=$PWD` so state stays inside the repository.
- Environment predicates live in `core/core-predicates.el`: `hub/interactive-p`, `hub/batch-p`, `hub/gui-p`, `hub/tty-p`, `hub/ci-p`.

## Scoped Dependency Installation
- For a reviewed, pinned Emacs Straight dependency, prefer the [guarded package installer](scripts/package-install.md) over ad hoc checkout/thaw/rebuild scripts. The `package:install` devenv command delegates to `scripts/package-install`.
- Plan first: `as <task-slug> run package:install --config /absolute/installed/config --package gdocs`. Select the installed configuration explicitly; do not assume the invoking worktree is the installation target. The default is read-only.
- Apply only with separate installation authority, adding `--apply --expect FULL_REVISION_FROM_DRY_RUN`. Acceptance, publication or merge alone does not authorize installation, live reload or restart.
- Missing source, incompatible caches or dependency changes are blockers to report, not permission to fetch, broaden the rebuild, repair state or bypass guards. Inspect interrupted or failed applies before retrying; never remove an existing installation lock implicitly.
- Disk installation and compiled-library verification do not activate definitions in a running Emacs. Leave restart under the user's control and verify managed library paths afterward.
- This workflow is for Emacs dependencies. Development tools remain declarative in `devenv.nix`; Pi resources continue to use native Pi package management.

## Build, Lint, And Test Commands
- Full batch load smoke check: `devenv shell -- env HOME=$PWD emacs --batch -l init.el --eval '(message "Loaded")' --kill`
- Equivalent devenv shortcut: `devenv run load-check`
- Force a fuller CI-like load: `devenv shell -- ci:load-all`
- Format all tracked Elisp: `devenv shell -- elisp:format-all`
- Checkdoc all tracked Elisp: `devenv shell -- elisp:checkdoc-all`
- Run all configured pre-commit gates: `devenv shell -- pre-commit:all`
- Run pre-commit directly: `devenv shell -- pre-commit run -a`
- Parse changed or selected files: `devenv shell -- ./scripts/elisp-parse path/to/file.el`
- Checkdoc selected files: `devenv shell -- ./scripts/elisp-checkdoc path/to/file.el`
- Format selected files: `devenv shell -- ./scripts/elisp-format path/to/file.el`
- Run all ERT tests under `test/`: `devenv shell -- ./scripts/elisp-ert`
- Run smoke tests only: `devenv shell -- env HOME=$PWD emacs --batch -l ert -l test/smoke.el -f ert-run-tests-batch-and-exit`
- Run one test file: `devenv shell -- env HOME=$PWD emacs --batch -Q -L . -l ert -l test/test-helpers.el -l test/perspective-auto-test.el -f ert-run-tests-batch-and-exit`
- Run a single named ERT test: `devenv shell -- env HOME=$PWD emacs --batch -Q -L . -l ert -l test/test-helpers.el -l test/perspective-auto-test.el --eval '(ert-run-tests-batch-and-exit (quote hub/persp-auto-creates-and-switches))'`
- Alternate single-test selector by regexp: `devenv shell -- env HOME=$PWD emacs --batch -Q -L . -l ert -l test/test-helpers.el -l test/eve-test.el --eval '(ert-run-tests-batch-and-exit "eve-delete-word-updates-segment")'`

## What CI Enforces
- `.github/workflows/emacs.yml` runs on pushes and pull requests.
- CI sets up Emacs `30.2`.
- CI performs architecture lint, full config load, formatting, checkdoc, init load, and ERT tests without generating configuration.
- CI runs all configuration and package-local ERT suites on every PR and push.
- Straight cache keys depend on Emacs version and `straight/versions/default.el`.
- Architecture lint also rejects core files requiring namespaced module features and modules using `hub/*` helpers without `(require 'hub-utils)`.

## Pre-commit Hooks
- Hooks are configured from `devenv.nix` and installed via `pre-commit`.
- `elisp-format`: indents and runs `whitespace-cleanup`; if it modifies files, the commit fails and you must restage.
- `elisp-checkdoc`: fails on remaining checkdoc warnings after filtering known structural exceptions.
- `elisp-parse`: batch-reads forms to catch syntax and reader errors.
- `elisp-ert`: runs all tests in `test/*-test.el`.
- After editing hook configuration in `devenv.nix`, reload the environment and reinstall hooks.

## Elisp File Conventions
- New `.el` files should start with a standard header line and `lexical-binding: t`.
- Use the common section structure: header, `Commentary`, `Code`, `provide`, footer.
- Keep filenames aligned with the provided feature and directory namespace.
- Prefer one responsibility per module.
- Use docstrings for functions, macros, variables, `defcustom`, and tests when appropriate.

## Imports And Dependencies
- Use `require` for hard dependencies that must exist.
- Use `require ... nil 'noerror` only for genuinely optional packages.
- Prefer `with-eval-after-load` when extending package maps or behavior after package init.
- In tests, add minimal stubs for optional packages instead of requiring the full stack.
- Keep local helper requires near the top of the file.
- Existing files often put local `hub-*` requires first, then built-ins, then package-specific modules; preserve nearby style rather than reordering noisily.
- If a module calls `hub/*` helpers, include `(require 'hub-utils)` explicitly; CI checks this convention.
- Do not silently swallow required-module failures; avoid `ignore-errors` around required code paths unless the fallback is intentional and documented.

## Formatting And Whitespace
- Use spaces, not tabs, in Elisp; `.editorconfig` sets `indent_size = 2`.
- Keep lines and forms readable; prefer multi-line formatting over dense one-liners for complex logic.
- Let Emacs indentation decide alignment.
- Preserve final newlines and trim trailing whitespace.
- Do not hand-format against the repo style; run the formatter when you touch `.el` files.

## Naming Conventions
- Prefix repo-owned functions, variables, commands, macros, and groups with `hub/`.
- Internal helpers should use `hub/name--private-helper` style.
- Predicates should end in `-p`.
- Buffer-local internals commonly use `defvar-local` and `--` private markers.
- Constants in tests may use `*-test--sample-data` style.
- Feature names should mirror paths, e.g. `modules/interactive/email/view.el` provides `email/view`.

## Types, Data, And State
- Emacs Lisp is dynamically typed here; express invariants through naming, docstrings, `defcustom :type`, and careful helper boundaries.
- Prefer `defcustom` for user-facing configuration and `defvar` or `defvar-local` for internal mutable state.
- Use `setq-local` for buffer-local behavior.
- Prefer alists and plists consistently within a given module; do not mix representations casually.
- When persisting data, write into `var/` under `user-emacs-directory`.

## Error Handling
- Use `user-error` for interactive misuse and invalid user actions.
- Use `condition-case` around operations that can fail externally, such as optional packages, filesystem work, rendering, or parsing.
- Use `ignore-errors` sparingly and only when failure is acceptable and non-fatal.
- Prefer explicit fallbacks over silent suppression.
- Avoid breaking batch load because an optional interactive package is absent.

## Hooks, Keymaps, And UX
- This repo cares about keybinding consistency; read `docs/keybinding-semantics.md` before changing keymaps.
- Prefer leader/localleader semantics and preserve established Bepo-aware bindings.
- Re-assert fragile bindings in mode hooks or `with-eval-after-load` when package init order can overwrite them.
- For mode-specific setup, use hooks and idempotent setup functions.
- Prefer small, named minor modes as the building blocks for cohesive editing, display, or workflow behavior. Keep defaults neutral and activate them from the appropriate hooks or commands. Use buffer-local modes unless the behavior is genuinely global; disabling a mode should remove its own effects and preserve existing settings.
- When touching legacy hooks, advice, or display helpers, look for opportunities to group behavior into a reusable minor mode with a clear on/off lifecycle. Do not wrap isolated settings just for uniformity or broaden a task into a wholesale retrofit.
- Avoid global side effects in modules that should only affect one mode or one environment.
- Keep discovery-friendly labels and DWIM bindings aligned with `modules/interactive/editing/keys.el` and `lisp/hub-keys.el`.

## Package Configuration Style
- `use-package` is the standard package declaration pattern.
- Prefer built-in packages with `:straight (:type built-in)` when that is already the repo pattern.
- Use `:commands`, `:hook`, `:after`, and `:config` conservatively; keep startup implications clear.
- If a package is interactive-only, keep it out of batch-only paths.
- When changing dependencies, review whether `straight/versions/default.el` also needs updating.

## Testing Style
- Put ERT tests in `test/*-test.el`.
- Load `test/test-helpers.el` when the test relies on repo helper macros or temp project setup.
- Prefer focused unit tests over broad integration tests when validating a single module behavior.
- Stub optional external packages with minimal APIs rather than making tests network- or package-install-dependent.
- Name tests descriptively with the `hub/...` or module-specific prefix style already used in the file.

## Change Discipline
- Keep edits minimal and scoped to the task.
- Do not rewrite unrelated formatting or move modules around unless required.
- Never store secrets or truly sensitive values in tracked files; reserve `private/setup.el` for those rare uncommittable values only. Normal personal configuration belongs in tracked modules under the appropriate domain/category.
- When introducing mutable paths, route them through `var/` or `etc/` according to whether they are runtime state or static assets.
- Before handoff, run the most relevant load/test commands for the touched area and mention any checks you could not run.

## Google Docs Publishing Discipline
- Encapsulate each semantic feature in its owning conversion/diff modules. Generic engines must not acquire feature-specific branches, identity rules, normalization, lengths, segment addressing or request policy. Use a small semantic-neutral contract; moving helpers out while leaving semantic decisions in the engine is not encapsulation. Record and regression-test the boundary when adding an extension; do not introduce a registry or DSL without a concrete unmet need.
- Treat Org ↔ Google Docs work as a multi-stage pipeline: Org source classification, preflight, Org → IR, upload/enrichment, remote Docs JSON → IR, diff, batchUpdate requests, and async callback context.
- Before debugging by live trial-and-error, run or extend `M-x org-google-docs-debug-pipeline`. With a prefix argument it may fetch the linked Google Doc and append remote JSON, remote IR, and diff requests; never print OAuth tokens or credential payloads.
- Add fixture-level integration tests for every new semantic feature across the full local flow, not only unit tests for individual helpers. Cover create and push paths, repeated push/diff behavior, and async callback buffer/account preservation when uploads or network callbacks are involved.
- Keep `gdocs` dependency changes as normal source commits in the reviewed upstream/fork: one feature branch per concern, small commits with tests in the same commit, and an explicit dependency revision in `straight/versions/default.el`. Use commit/PR links for provenance; do not carry exported patch copies or a local patch-application layer in this repository.
- Prefer fail-closed semantics for document fidelity: if a recognized semantic construct cannot be preserved yet, block before remote mutation with an actionable diagnostic instead of silently dropping it, emitting literal fallback text, or relying on styling-only approximations.
- For each semantic feature, do not call it done until the live smoke checklist has passed: create new doc, push existing linked doc, modify and push again, pull back when supported, and inspect pipeline trace/requests when behavior is surprising.

## Common Pitfalls
- Do not add interactive-only requires to always-on files unless they are guarded for batch safety.
- Do not put new tracked content under `settings/`; use `modules/`, `lisp/`, `etc/`, `var/`, or `private/setup.el` as appropriate.
- Do not use `ignore-errors` to hide required dependency failures; prefer explicit optional loading or `condition-case` with a real fallback.
- Do not forget `test/test-helpers.el` or `-Q -L .` when running isolated ERT tests; many tests rely on that setup.
- Do not handwave formatting/checkdoc; the pre-commit hooks will fail and require restaging if they modify files.
