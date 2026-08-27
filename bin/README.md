# bin

Hand-written scripts that live at `~/.local/bin` on a working machine. They are
here because `.zshrc-local` defines aliases for several of them (`,coa`, `,coax`,
the `,luna*` family), and without the scripts those aliases are decorative.

There is no install step. On a new machine, symlink them:

    for f in ~/personal/dotfiles/bin/*; do ln -sf "$f" ~/.local/bin/; done

## What needs configuring separately

Nothing here contains a secret, which also means nothing here works on its own.

- `agent-notify`, `agent-scream` read `~/.config/agent-notify/env` for
  `NTFY_TOPIC` and `NTFY_SCREAM_TOPIC`. Those topic names are the credential —
  anyone who knows them can push to the phone — so they stay out of this repo.
- `codex-auto` expects `~/.codex/` and the per-account homes it picks between.
- `yt-transcript` needs whatever key the transcription call uses.
