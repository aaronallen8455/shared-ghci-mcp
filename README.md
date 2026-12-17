# shared-ghci

A GHCi session that you and an AI agent use together. GHCi runs in tmux, so
you can attach and type as usual, while the agent works with the same session
through an MCP server.

- **No lost output.** `tmux pipe-pane` copies everything GHCi prints to
  `.shared-ghci/ghci.log`, and the agent reads its results from that log
  rather than from the screen. Scrollback limits and wrapped lines can't cut
  off an error message.
- **Exact command boundaries, whatever the prompt.** After each command the
  server types an end-marker line, `System.IO.putStrLn
  "<<shared-ghci:\&17>>"`. GHCi runs it once the command finishes, so the
  printed `<<shared-ghci:17>>` marks the end of the command's output. Your
  prompt, `.ghci` files and `:set prompt` don't matter.
- **No clobbering.** The agent won't send a command while one of its own is
  still running, or while you have a partly typed line at the prompt. Two
  agents with their own MCP servers on the same session take turns too: a
  lock file and `.shared-ghci/owner` (the server whose command is running)
  keep one from typing over the other.

## Requirements

- tmux (any recent version; checked: `$PATH`, `~/.nix-profile/bin`, Homebrew, `/usr/bin`)
- GHC and cabal (the server depends on `aeson`)

## Setup

```sh
# 1. Build and install the MCP server
cabal install --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always

# 2. Put the launcher on your PATH
ln -s "$PWD/bin/ghci-session" ~/.local/bin/ghci-session
```

Then register the MCP server with your agent: Claude Code, GitHub Copilot,
or both.

### Claude Code

```sh
claude mcp add --scope user shared-ghci -- "$HOME/.local/bin/shared-ghci-mcp"
```

### GitHub Copilot (CLI and VS Code)

Copilot CLI and Copilot in VS Code share a user-level MCP configuration,
`~/.copilot/mcp-config.json` (`$COPILOT_HOME/mcp-config.json` if
`COPILOT_HOME` is set), so registering the server once makes it available in
both, for all projects.

With Copilot CLI installed:

```sh
copilot mcp add shared-ghci -- "$HOME/.local/bin/shared-ghci-mcp"
```

Or in VS Code, run **MCP: Add Server** from the Command Palette, choose
**Command (stdio)**, enter the full path to `shared-ghci-mcp` (e.g.
`/Users/you/.local/bin/shared-ghci-mcp`), name it `shared-ghci`, and choose
**Copilot Global**.

Or edit `~/.copilot/mcp-config.json` yourself:

```json
{
  "mcpServers": {
    "shared-ghci": {
      "type": "stdio",
      "command": "/Users/you/.local/bin/shared-ghci-mcp",
      "args": [],
      "tools": ["*"]
    }
  }
}
```

To register it for one project only, put the same `mcpServers` entry in
`.mcp.json` at the project root. Copilot CLI loads it once you trust the
folder. VS Code reads it too, and offers it in **MCP: Add Server** when
`chat.mcp.workspaceRootConfig.enabled` is on.

### Finding the session

The server looks for `.shared-ghci/` in each of these directories and their
parents, in order:

1. `SHARED_GHCI_DIR`, if it is set (and then nowhere else).
2. The agent's workspace folders, if the client reports them (MCP
   "roots"). The server asks for them when it starts and again whenever
   they change.
3. The server's working directory, usually the directory the agent was
   started in.

If the tools say "No shared GHCi session found for <dir>", none of those is
in the project: set `SHARED_GHCI_DIR` to the project root in the server's
environment, e.g. with `--env SHARED_GHCI_DIR=/path/to/project` for
`claude mcp add` or `copilot mcp add`, or an `"env"` object in the JSON
configuration.

### Sources

- `app/Main.hs`: the MCP server (JSON-RPC over stdio, using aeson)
- `src/SharedGhci/Session.hs`: driving tmux and reading the log
- `src/SharedGhci/Output.hs`: pure helpers (finding end markers, escape-code
  stripping, input preparation, shortening long output)

## Usage

In a Haskell project root:

```sh
ghci-session up                         # start (cabal repl), or restart if GHCi exited; attach
ghci-session start -- cabal repl mylib  # pick a component; don't attach
ghci-session start -- stack ghci
ghci-session start -- ./repl.sh         # any wrapper script, e.g. GHCi in docker
ghci-session attach                     # attach later (detach: C-b d)
ghci-session log                        # page the full raw log
ghci-session restart | stop | status
```

The session uses its own tmux server (`tmux -L shared-ghci`), so it doesn't
interfere with your normal tmux sessions. That server keeps 100,000 lines of
scrollback. If GHCi exits (`:q`, a crash, a failed build), anyone attached
is detached automatically. The session stays in place, so the agent can still
see why GHCi exited and restart it, and `ghci-session attach` shows the last
output. `ghci-session up`, `start` or `restart` starts GHCi again in the same
session. `up` and `start` reuse the original command unless you give a new one.

`.shared-ghci/` contains a `.gitignore` that ignores the whole directory.

### Viewing the session in Neovim (or any terminal)

```vim
:vsplit | terminal ghci-session attach
```

The session's tmux server has no status bar and doesn't use the terminal's
alternate screen. tmux therefore scrolls the terminal it is attached to,
rather than repainting it in place. GHCi's output ends up in that terminal's
own scrollback: a Neovim `:terminal` buffer, iTerm, and so on. You can then
scroll and search it with normal Neovim motions. Neovim keeps 10,000 lines of
terminal scrollback by default; to keep more:

```vim
autocmd TermOpen * setlocal scrollback=100000
```

When tmux redraws the whole screen, for example after the window is resized,
the visible lines can appear twice in the scrollback. tmux's own scrollback
(`C-b [`) has everything too.

These settings take effect when the session's tmux server starts. If a
session from an older version is running, restart the server with
`ghci-session stop` and `tmux -L shared-ghci kill-server`, then start again.

### Wrapper scripts and Docker

The launcher runs whatever command you give it unchanged, so any wrapper
works: a script, `docker run ...`, `nix develop -c ...`. For a script that runs
GHCi in Docker:

- Run the container with `-it`. tmux gives the script a real terminal, and
  GHCi needs one inside the container too.
- Compiler errors show paths as the container sees them (e.g.
  `/app/src/Foo.hs`). If the project is mounted somewhere other than its host
  path, tell the agent how to map them, for example in `CLAUDE.md` or
  `.github/copilot-instructions.md`.

## Agent tools

| Tool             | Purpose                                                         |
|------------------|-----------------------------------------------------------------|
| `ghci_reload`    | `:reload` and return the compiler errors and warnings           |
| `ghci_eval`      | Any GHCi input: expressions, `:t`, `:i`, `:browse`, multi-line code (see below) |
| `ghci_wait`      | Keep waiting for a command that timed out (sending any of its inputs not yet sent), or for GHCi to start |
| `ghci_interrupt` | Send Ctrl-C                                                     |
| `ghci_restart`   | Restart GHCi with the original command (e.g. after `.cabal` changes) |
| `ghci_status`    | Show whether GHCi is ready, plus recent output (including yours) |

`ghci_eval` splits its input into separate GHCi inputs and sends them one
at a time. Imports, `:` commands, expressions and binds (`x <- getLine`,
`let y = ...`) that start at column 0 are each sent on their own; indented
lines continue the line above. Consecutive declarations (a signature and its
equations, data types, instances) are sent together, wrapped in `:{ :}`. A
line counts as a declaration if it starts with a keyword such as `data` or
`instance`, or has `=` or `::` outside brackets; Template Haskell splices are
kept with the declarations around them. When a call is sent as several
inputs, each input's output starts with a `>>> ` line showing that input (its
first line), and inputs with no output are left out. If the command times
out partway, `ghci_wait` sends the rest once the current input finishes.

Output longer than 400 lines is shortened to the first 300 and last 60 lines.
The full text goes to `.shared-ghci/last-output.txt`.

You may want to add this to a project's `CLAUDE.md` (Claude Code) or
`.github/copilot-instructions.md` (Copilot):

> After editing Haskell sources, use the `ghci_reload` tool for compiler
> feedback instead of running `cabal build`. Use `ghci_eval` with `:t` and
> `:i` to check types.

## Caveats

- You'll see the end-marker line and its output in the terminal after each
  command the agent runs.
- A command that reads from stdin (e.g. `getLine`) receives the end-marker
  line as its input, and the agent's call then times out. `ghci_interrupt`
  recovers.
- The agent won't type anything while you're running something in GHCi (a
  server started with `:main`, a long evaluation, a `:reload`). It tells by
  terminal echo: GHCi turns echo off while it waits at its prompt, and it is on
  otherwise. Behind a wrapper that keeps the outer terminal raw, such as
  `docker run -it`, echo tells it nothing, so it relies on the last line of
  output looking like GHCi's prompt instead. `ghci_wait` waits until GHCi is
  back at its prompt.
- The prompt is removed from the agent's output by matching it against the
  prompt GHCi shows next. Runs of digits (line numbers, clocks) match any
  digits, but a prompt that changes in other ways between consecutive prompts
  can leave prompt text in the output.
- Escape sequences are removed from the output the agent sees, including any
  that your program prints on purpose.

## Tests

```sh
cabal test unit         # pure tests of SharedGhci.Output (instant)
cabal test integration  # real GHCi in tmux, driven over MCP (~10s)
```

The integration suite starts `ghci` on a small module in a temporary
directory using `bin/ghci-session`. It then runs the server and acts as an MCP
client, covering:

- evaluation and multi-line input
- a project `.ghci` with its own prompt, and changing the prompt mid-session
  (to multi-line and line-numbered prompts)
- starting through a wrapper script
- a 300+ line reload error, returned in full
- timeouts, `ghci_wait` and interrupts
- shortening long output
- refusing to send while someone has typed input at the prompt
- detecting that GHCi exited, and restarting it
- protocol errors

It needs tmux and `ghci` on `PATH`. If tmux can't be found, the suite prints
a message and is skipped. Set `SHARED_GHCI_TMUX` to point at tmux if it is
installed somewhere unusual.
