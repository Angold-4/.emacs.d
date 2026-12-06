# Emacs Configuration

A modular, lightweight Emacs configuration for Emacs 30+ targeting code review,
note-taking with Org-mode, and a unified buffer experience with Evil mode.

## Overview

This configuration was refactored from a monolithic setup into a clean, modular
architecture. The key insight is that **LSP should be on-demand** - you don't
need a language server running just to read code.

### What Makes This Different

| Feature | This Config | Typical Config |
|---------|-------------|----------------|
| LSP Activation | Manual (`C-x l`) | Auto-enabled |
| Tree-sitter | Emacs 30 built-in | External package |
| Startup Time | ~1-2 seconds | Often 3-5+ seconds |
| Keybindings | Shared vocabulary + mode-local maps | Ad hoc per package |
| Theme Toggle | `M-x +theme/toggle` | Usually manual |

### Package Summary (~58 packages)

| Category | Packages | Purpose |
|----------|----------|---------|
| **Core** | straight.el, use-package | Package management |
| **Evil** | evil, evil-collection, key-chord | Vim emulation |
| **Completion** | vertico, orderless, marginalia, company, yasnippet | Fuzzy minibuffer + in-buffer completion |
| **LSP** | lsp-mode, lsp-ui | Language servers (on-demand) |
| **Languages** | rust-mode, go-mode, typescript-mode, etc. | Language support |
| **Syntax** | Built-in tree-sitter (Emacs 30) | Highlighting |
| **Org** | org-bullets, htmlize | Note-taking & export |
| **Agents** | pilish | Pi coding agent as native buffers |
| **Tools** | magit, projectile, treemacs | Development |
| **UI** | ligature, rainbow-delimiters | Visual polish |

## Design Principles

1. **Lightweight** - LSP is on-demand (not auto-enabled), tree-sitter for syntax highlighting
2. **Unified** - Everything is a buffer, navigable with hjkl via Evil mode
3. **Modular** - Each feature in its own file under `core/`
4. **Easy Setup** - Clone, open Emacs, packages install automatically

The rationale for extending this buffer experience to agent workflows is in
[Human judgment and programmed agent workflows](docs/agent-evaluation-and-programmed-workflows.md).
It explains how human judgment during execution shapes results from the same
agents, the risk of unexposed trade-offs, and why evaluation loops need
executable control as models become more capable.

The first workflow built on that rationale is proposed in
[tradeoffs-trace](docs/tradeoffs-trace.md): a programmed Pi pipeline that
enforces checks, reviews and deadlines, and surfaces the trade-offs and
findings from implementation in one Emacs decision view.

## Quick Start

```bash
# Clone this repo
git clone https://github.com/Angold-4/.emacs.d ~/.emacs.d

# Start Emacs (packages will install on first run)
emacs
```

On first startup, straight.el will bootstrap and install all packages.
This takes 2-3 minutes. Subsequent starts are fast (~1-2 seconds).

### Post-Install Steps

```
;; Install tree-sitter grammars (optional, for better syntax highlighting)
M-x +treesit/install-all-grammars

;; If you want to verify LSP works
;; Open a .rs/.go/.ts file, then:
C-x l   ; Start LSP manually
```

## Module Structure

```
~/.emacs.d/
├── early-init.el          # GC optimization, disable package.el
├── init.el                 # Entry point, loads modules
├── core/
│   ├── init-core.el        # Macros and utilities
│   ├── init-straight.el    # Package management
│   ├── init-ui.el          # Fonts, ligatures, fringes
│   ├── init-themes.el      # Dark/light theme toggle
│   ├── init-evil.el        # Evil and global keybindings
│   ├── init-completion.el  # Vertico, Orderless, Company
│   ├── init-lsp.el         # LSP-mode on demand
│   ├── init-languages.el   # Language modes and tree-sitter
│   ├── init-org.el         # Org-mode configuration
│   ├── init-tools.el       # Projectile, Treemacs, terminal tools
│   ├── init-git.el         # Magit ownership and Git review dispatch
│   ├── init-git-store.el   # Canonical repositories and local contexts
│   ├── init-git-sync.el    # Durable shared mirror synchronization
│   ├── init-git-ui.el      # Evil review buffers, Changes Tree, diffs
│   ├── init-forge.el       # Forge cache and authentication adapter
│   ├── init-git-pr.el      # Cached pull-request workspace
│   └── init-pilish.el      # Pi coding agent (Pilish) as native buffers
└── themes/
    ├── noctilux-theme.el       # Dark theme (existing)
    └── minimal-light-theme.el  # Light theme (new)

```


## Keybindings

### Navigation (Evil Normal Mode)

| Key | Action |
|-----|--------|
| `h/j/k/l` | Standard Vim movement |
| `H` | Beginning of line |
| `L` | End of line |
| `J` | Move down 8 lines |
| `K` | Move up 8 lines |
| `C-h/j/k/l` | Window navigation (left/down/up/right) |
| `jk` | Exit insert mode (chord) |

### Files & Buffers

| Key | Action |
|-----|--------|
| `C-p` | Find file in project (fuzzy match via Vertico) |
| `C-c C-f` | Search with ripgrep |
| `C-c r` | Rename buffer |
| `C-x b` | Switch buffer (persp-aware) |
| `C-x g` | Magit status |
| `C-c g` | Git/code-review dispatch |

The Git workbench supports local and cached pull-request review, a collapsible
Changes Tree, persistent reviewed checkmarks, and explicit offline-capable
synchronization. See [git.md](git.md) for the daily workflow and
[docs/git.md](docs/git.md) for the architecture.

### LSP & Code

| Key | Action |
|-----|--------|
| `C-x l` | **Start LSP** for current buffer |
| `C-c .` | Show documentation (eldoc) |
| `M-l` | Code actions |
| `M-/` | Find type definition |
| `M-?` | Find references |
| `C-c f` | Format buffer |
| `C-c e n/p` | Next/previous error |

### Org-mode

| Key | Action |
|-----|--------|
| `C-c l` | Store link |
| `C-c a` | Org agenda |
| `C-c d` | Set deadline |
| `C-c s` | Schedule |
| `TAB` | Cycle visibility |

### Theme

| Command | Action |
|---------|--------|
| `M-x +theme/toggle` | Toggle dark/light theme |
| `M-x +theme/load-dark` | Load dark theme (noctilux) |
| `M-x +theme/load-light` | Load light theme (minimal-light) |

### Other

| Key | Action |
|-----|--------|
| `s-`` | Select treemacs window |
| `C-x t t` | Toggle treemacs |
| `M-RET` | Toggle fullscreen |
| `C-y` (visual) | Copy to system clipboard |
| `C-v` | Paste system clipboard (normal / visual / insert) |
| `C-q` | Visual block selection |

### Pi Agent (Pilish)

Pi is a minimal, extensible coding agent; [Pilish](https://github.com/dnouri/pilish)
renders a Pi session as Markdown in one window and the prompt in an ordinary
Emacs buffer in another. No terminal, no PTY. `C-c m` is the dedicated prefix,
a deliberately small subset matching the OpenCode integration:

| Key | Action |
|-----|--------|
| `C-c m c` | Create (start or focus) a session in this workspace |
| `C-c m m` | Browse every previous session (all projects) |
| `C-c m a` | Pick the agent's model |
| `C-c C-p` | Pi menu (in a Pilish buffer): new/rename/compact/fork/tree/export/thinking/skills |

`C-c m m` opens the session browser and, when this project has no session yet,
starts/reuses one first — Pilish's browser is meant to be opened from a live
session, and its RET guard needs one. RET then resumes any session in the list;
with no live session linked, RET also opens the selected session directly.

For several sessions at once, `C-u C-c m c` prompts for a name; each named
session gets its own chat/input buffers and its own `pi` process, so `alpha`
and `beta` run concurrently in the same project. To watch more than one, put
each pair in its own frame (`M-x make-frame`) or workspace (`C-c w s`, this
config's persp-mode; tab-bar is disabled here); `M-x pilish RET name` focuses
a named session.

Pilish's own `C-c C-*` bindings are removed so this config's global `C-c`
keys apply inside its buffers; a prompt is sent with RET in the input buffer's
normal state (type, ESC, RET), which also queues it while the agent is busy.
The one kept binding is `C-c C-p`, Pilish's transient menu: it collides with
nothing global here (`C-c C-k` is the only real collision and stays with LSP)
and it is the single discoverable surface for the rest of the Pi harness —
new session, rename, compact, fork, tree browser, export, model, thinking,
session stats, prompt images, skills, prompt templates and extension
commands. Disable it with `+pilish-keep-menu` nil if you want the bare
`C-c m` surface only; everything also remains on `M-x pilish-*`.

Pilish's startup header is suppressed by default (`+pilish-startup-header`
nil): it advertises the `C-c C-*` keys this config strips. Set it to `banner`
for just the version/details line, or `full` for Pilish's own header.

The read-only chat buffer runs in Evil **normal** state, so hjkl, `w`, `H`/`L`,
`J`/`K`, visual selection and yank work as in any other buffer; `i`/`a` focus
the input, RET visits a file, TAB folds a block. Chat and input share one frame
with the input in the lower third and scroll independently (a window parked at
the end follows new output, one scrolled up stays put).

Completed assistant thinking is removed by default, so the transcript stays
on prompts, answers, and tool output; `+pilish-show-thinking` brings the
blocks back. Live thinking still streams while the agent works, then
disappears when the turn completes.

The model picked with `C-c m a` is remembered: it is written to Pi's own
`~/.pi/agent/settings.json` (`defaultProvider`/`defaultModel`), so every new
session starts on it. Disable with `+pilish-remember-model` nil.

Models are served through the **Vercel AI Gateway** (`vercel-ai-gateway`).
The `pi` CLI is a subprocess of Emacs, so its credentials live with Pi, not in
this repository: set `AI_GATEWAY_API_KEY` in the environment Emacs sees, or add
the key to Pi's own `~/.pi/agent/auth.json` under the `vercel-ai-gateway` entry.
OpenCode's store (`~/.local/share/opencode/auth.json`, provider id `vercel`) is
a different file and is **not** read by Pi. Override the default provider/model
with `+pilish-provider` and `+pilish-model` (`M-x customize-group RET tools`).
Pilish needs the `pi` CLI (`npm install -g @earendil-works/pi-coding-agent`)
and its Markdown tree-sitter grammars, installed on first run.

## Theme

Two themes are included:

- **noctilux** (dark) - Default, pure black background (#000000)
- **minimal-light** (light) - Pure white background, blue/yellow syntax

Toggle with `M-x +theme/toggle`.

## LSP Support

LSP is **not** enabled by default. Press `C-x l` to start LSP for the current buffer.

Supported language servers (install separately):
- **C/C++**: clangd
- **Rust**: rust-analyzer
- **Go**: gopls
- **Python**: pyright or pylsp
- **TypeScript/JavaScript**: typescript-language-server

## Dependencies

### Required
- Emacs 30+
- Git

### Recommended
- ripgrep (`rg`) - for fast project search
- fd - for fast file finding

### Language Servers (optional)
```bash
# Rust
rustup component add rust-analyzer

# Go
go install golang.org/x/tools/gopls@latest

# Python
pip install pyright

# TypeScript/JavaScript
npm install -g typescript-language-server typescript

# C/C++
# Ubuntu/Debian
sudo apt install clangd
# macOS
brew install llvm
```

### Formatters (optional)
```bash
# Rust
rustup component add rustfmt

# Python
pip install black

# JavaScript/TypeScript
npm install -g prettier

# C/C++
# Usually comes with clang
```

## Customization

### Changing the font

Edit `init-ui.el`:
```elisp
(defvar +ui/default-font "Your Font Name")
(defvar +ui/default-font-size 130)  ; 130 = 13pt
```

### Org files location

Edit `init-org.el`:
```elisp
(setq org-directory "~/your/org/path/")
(setq org-agenda-files '("~/your/org/path/"))
```

### Adding new modules

Create a new file in `core/` (e.g., `init-mymodule.el`) and add it to the
`+init-modules` list in `init.el`.

## Troubleshooting

### Tree-sitter version mismatch
```
Cannot activate tree-sitter, because language grammar for X is unavailable (version-mismatch)
```

Run `M-x +treesit/install-all-grammars` to reinstall grammars.

### Slow startup

- Check startup time with the message: "Emacs loaded in X seconds"
- Native compilation should be enabled (check `native-comp-available-p`)
- Ensure you're not auto-starting LSP (it should only start with `C-x l`)

### Package issues

```bash
# Remove and reinstall straight.el
rm -rf ~/.emacs.d/straight
# Then restart Emacs
```

## License

MIT
