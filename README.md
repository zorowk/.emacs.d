# Emacs configuration

A personal Emacs 32 setup for programming, planning, writing and reading.
It favors built-in commands, familiar keys and a quiet interface. Use
`C-z C-h` to browse applications or `C-c n C-h` to find a note command.

<p align="center">
  <img src="dashboard.png" alt="Emacs dashboard" width="600" />
</p>

## Installation

Use Emacs 32.0 or newer. If you already have an Emacs configuration, try
this one in a separate directory first.

```sh
git clone https://github.com/zorowk/.emacs.d.git ~/.emacs-zoro
emacs --init-directory="$HOME/.emacs-zoro"
```

Before using your own files, review [identity and paths](elisp/init-const.el).
The defaults point to `~/Dropbox/brain/` for Org and `~/Dropbox/notes/` for
Denote. Review the account settings in [Gnus](elisp/init-gnus.el) before
sending mail.

The first launch needs network access. Emacs 32 supplies the built-in
libraries, including `use-package`. The only package manager is `package.el`.
It prefers GNU ELPA, then NonGNU ELPA, then MELPA. Crux is pinned to MELPA.
Archive upgrades leave built-in libraries in place.

The graphical setup uses Modus themes and JetBrains Mono. For Chinese text
it uses Noto Sans CJK SC on Linux and PingFang SC on macOS. Change the font
families in [init-ui.el](elisp/init-ui.el) if necessary.

## Daily use

| Task | Keys |
| --- | --- |
| Switch buffers or list them in Ibuffer | `C-x b` or `C-x C-b` |
| Open the current file's directory | `C-x C-j` |
| Move to indentation or the start of the line | `C-a` |
| Smart kill line | `C-k` |
| Rename the file and buffer | `C-c r` |
| Edit with elevated privileges | `C-x C-r` |
| Search this buffer or a directory | `M-s l` or `M-s r` |
| Jump to an outline heading or visible text | `M-g o` or `C-c j` |
| Act on the current candidate | `C-.` |
| Expand the selection or browse undo history | `C-=` or `C-z u` |
| Expand a Tempo tag, choose a template, move to its next field | `M-+`, `M-*`, `C-c t n` |
| Return to the dashboard | `C-z d` |

Use `C-h k` to inspect a binding and `C-h C-k` to visit its definition.
The same pattern works for functions and variables with `f` and `v`.
Use `C-c i` to search Info manuals. For occasional commands such as
`expreg-contract` and `toggle-truncate-lines`, use `M-x`.

### Planning and notes

Start with `C-c a a` for the daily agenda. Press `g` to refresh it.
Use `C-c c` followed by a capture key.

| Key | Destination | Purpose |
| --- | --- | --- |
| `t` | `gtd.org` → Personal | Personal task |
| `w` | `gtd.org` → Deepin | Work task |
| `n` | `notes.org` → Quick notes | Short note |

Use `M-x calendar` for appointments. On a date, press `i d` to add an event,
`i w` for a weekly event or `d` to view entries. The native `diary` file
lives beside `gtd.org`. In Diary mode, press RET after a date to indent
an event. Press RET on an empty indented line to return to the left margin.

```text
2027-01-04
    09:00 Team meeting
    14:00-15:30 Design review
```

For longer notes, use `C-c n n` to create a Denote file, `C-c n f` to find
one and `C-c n g` to search its contents. Open today's journal with `C-c n j`.
Org PDF export uses LuaLaTeX with shell escape enabled. Only export trusted
documents. The preview setting selects XeLaTeX.

### Development

Use `C-x g` for Magit and `C-x p` for project commands. Vertico handles
minibuffer choices. Corfu displays in-buffer completions from Eglot and Cape.
Install ripgrep for `M-s r` and the language servers you use.

| Language | Server |
| --- | --- |
| C and C++ | `clangd` |
| Python | `pyright-langserver` |
| Rust | `rust-analyzer` |
| LaTeX | `texlab` |
| JavaScript and TypeScript | `typescript-language-server` |

Eglot starts in the configured language modes. Use `M-.` for definitions,
`M-,` to go back, `C-M-.` to search symbols and `C-c l f` to format a buffer.

### Reading and communication

Open Elfeed with `C-z e`, EWW with `C-z w`, Elpher with `C-z b` and Gnus
with `C-z g`. In a Gnus summary, TAB expands or collapses a thread.
Use `C-c s` to look up a word. Hyperbole's implicit links are available
through `C-z h`. HyWiki is disabled.

### Optional AI tools

`C-z a` opens Agent Shell. Review the [agent configuration](elisp/init-llm.el)
before use. It sets the permission responder to allow requests automatically.
Local integrations are discovered through `zoro-skill-directories`.

When Agenda Workspace is installed, set the work task's `DIR` property to
a local project directory. In the agenda, `W` sends the task to an agent,
`C-c C-j` opens the session and `C-c C-r` answers a pending decision.

## Configuration

| File or module | Responsibility |
| --- | --- |
| [early-init.el](early-init.el) and [init.el](init.el) | Version check, startup and module order |
| [init-const](elisp/init-const.el) and [init-package](elisp/init-package.el) | Shared paths, package sources and Customize output |
| [init-core](elisp/init-core.el) and [init-edit](elisp/init-edit.el) | Global behavior and editing keys |
| [init-ui](elisp/init-ui.el), [init-theme](elisp/init-theme.el) and [init-dashboard](elisp/init-dashboard.el) | Fonts, appearance and startup page |
| [init-files](elisp/init-files.el), [init-buffer](elisp/init-buffer.el) and [init-dired](elisp/init-dired.el) | File recovery, buffers and directories |
| [init-search](elisp/init-search.el) and [init-complete](elisp/init-complete.el) | Minibuffer search and in-buffer completion |
| [init-development](elisp/init-development.el) and [init-templates](elisp/init-templates.el) | Projects, Tree-sitter and Tempo |
| [init-org](elisp/init-org.el) | Agenda, Diary, capture, Denote and export |
| [init-reader](elisp/init-reader.el) and [init-gnus](elisp/init-gnus.el) | Reading, news and mail |

## Maintenance

Run `M-x package-refresh-contents` and `M-x package-upgrade-all`, then restart.
Customize writes to `custom-set-variables.el`. Backups and auto-saves live
under `.backup/` and `.auto-save/` in the configuration directory. Use
`M-x recover-file` or `M-x recover-session` after an interrupted edit.

## Verification

Run these commands from the checkout after installing packages.

```sh
emacs -Q --batch --eval '(setq user-emacs-directory default-directory)' \
  -l early-init.el --eval '(package-activate-all)' -l init.el -l scripts/check-startup.el
emacs -Q --batch -L test -l test/run-tests.el
emacs -Q --batch -l scripts/byte-compile-config.el
scripts/run-startup-benchmark.sh
```

Compilation treats warnings as errors and writes to a temporary directory.
The startup benchmark measures five warm batch runs by default. Set
`ZORO_STARTUP_RUNS` and `ZORO_STARTUP_MAX_MS` to change the run count and
the 2000 ms limit. For a module timing report, run the following command.

```sh
emacs -Q --batch --eval '(setq user-emacs-directory default-directory)' \
  -l early-init.el -l elisp/benchmark-startup.el \
  --eval '(zoro-startup-benchmark-activate-packages)' -l init.el \
  --eval '(zoro-startup-benchmark-report)'
```

Batch startup skips graphical rendering and login shell import. In a graphical
session the dashboard renders when displayed and the shell import runs
asynchronously. See [test findings](test/FINDINGS.md) and the
[CI scorecard](scripts/config-score.el) for validation details.

## Credits

Derived from [M-EMACS](https://github.com/MatthewZMD/.emacs.d) by Mingde
(Matthew) Zeng. Maintained by zorowk. See the source headers for attribution
and [LICENSE](LICENSE) for the license.
