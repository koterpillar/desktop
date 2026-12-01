---
name: diffle
description: >
  Review diffs and GitHub PRs in diffle, answer review threads in the browser,
  and publish guided tours of changes. Use when the user mentions "diffle".
---

# diffle

`diffle` starts a local web server that shows a git diff in the browser. Use
the active review for an in-browser conversation. By default, closing the
last tab of a review that diffle opened stops the server and prints the open
threads to stdout as an agent prompt. Status messages go to stderr.

## Reply in the browser

1. From the review's worktree, run `diffle comments list --state open`. Use
   `-C <path>` on `list` and `reply` if the review is in another worktree.
   If no review is running, start the requested comparison and keep it open.
   `--keep-alive` lets the server survive tab closes.
2. Read each thread's `anchor` and `messages`. Threads can be on lines,
   whole files, or tour passages. Use the thread `id` for replies. `--path`
   filters by repository-relative file path, and `--state all` includes
   resolved threads. The JSON also includes tour checklist answers when present.
3. Answer questions in place with `diffle comments reply <thread-id> 'Markdown reply'`.
   Use `diffle comments reply <thread-id> -` to read the reply from stdin.
   Make and verify any requested change before reporting it in the thread.
   Replies appear in the open browser review with the agent label.
4. The reviewer can reply in the same thread. Run `comments list` again when
   asked, or poll while the reviewer has requested a live review. Each list is
   a one-shot read. New browser replies do not start a turn in an idle agent.
   On a repeat pass, check message IDs and `author: agent` to avoid answering
   the same message twice.

## Publish a guided tour

Run `diffle skill` for the installed version's HTML elements, validation rules,
and examples. Use `diffle tour push <file>` to check and show the tour in the
active review. The reviewer can comment on tour passages and answer checklist
items. Read and answer them with the same `comments` commands. Push an updated
tour to refresh it in place. `diffle tour export <file>` saves a standalone HTML
copy and requires an open review tab.

## Choose what to review

| Command | What it shows |
| --- | --- |
| `diffle` or `diffle working` | `HEAD..worktree`, including staged and untracked files |
| `diffle main` | What this branch added since it left `main`, plus uncommitted changes |
| `diffle HEAD~3` | The last three commits plus uncommitted changes |
| `diffle main..feat` | `main` against `feat` |
| `diffle main...feat` | What `feat` added since it left `main` |
| `diffle show [rev]` | One commit against its first parent (default `HEAD`) |
| `diffle pr [number\|url]` | A GitHub pull request (default: the PR for this branch) |
| `diffle range-diff <a>..<b> <c>..<d>` | How one commit series became another |

`worktree` can be used on either side of `..`. A lone revision compares from
the merge base.

## Useful options

* `-C <path>`: run as if started in `<path>` (any directory in a worktree).
* `-p, --port <port>`: port (default 4966, or the next free one; `0` = random).
* `--no-open`: do not open a browser.
* `--keep-alive`: keep running after all tabs close. Stop with Ctrl+C.
* `--no-watch`: do not watch for file changes.
* `--auto-viewed <glob>`: mark matching files as viewed (repeatable), for
  example `--auto-viewed '*.lock'`.
* `-U, --context <n>`: context lines around changes (default 5).
* `--no-lsp`, `--lsp <language=command>`: control language servers.
* `--no-checkout`: do not check out the new side of the review.

## Other commands

* `diffle config`: print the config file path and contents
  (`~/.config/diffle/config.json`).
* `diffle lsp`: show which language server each language gets, and which are
  missing from `PATH`.
* `diffle completion`: print a shell completion script.

## Tips

* To save the review, redirect stdout: `diffle main > review.md`.
* Ctrl+C stops `diffle` at any time.
* Run `diffle --help` for the full, current option list.
