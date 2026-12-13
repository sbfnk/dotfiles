# Antigravity guidance

## Terminal sandbox

- The terminal sandbox keeps a repository's `.git` read-only, hides `~/.config` and `~/.ssh`, and has no network. Ask to run outside the sandbox from the first attempt for any git command that writes (`add`, `commit`, `checkout`, `switch`, `merge`, `stash`, `worktree`), any that contacts a remote (`fetch`, `pull`, `push`, `clone`, `ls-remote`) and every `gh` command; inside it they fail with "Operation not permitted" or "Could not read from remote repository".
- Read-only git commands (`status`, `diff`, `log`, `show`) work inside the sandbox.
