# Herdr configuration

Herdr reads its live configuration from `~/.config/herdr-app/`. This directory in the dotfiles repository, `config/herdr-app/`, holds the configuration you can commit.

Edit the repository files when possible. If you change the live configuration, make sure that the corresponding changes are present here before committing.

Mybox copies this directory into `~/.config/herdr-app/` on a full run, so an edit here does not reach Herdr by itself. After every change, put it there: run `config/herdr-app/tools/herdr-sync` from the repository root, or copy the changed files yourself. Then check `herdr-app status` for errors.

`settings.json` and `layouts/my-main.json` are symbolic links instead of copies: Herdr writes them itself (zoom, Look options, fonts, the theme picker), and this way the repository sees those changes. If Herdr replaces a link with a file, bring the intended changes back here. A file Herdr creates in `~/.config/herdr-app/`, such as a layout or mod duplicated in the app, exists only there until you copy it into this directory.

The files are copied rather than linked because Herdr cannot load icons or a relative module import (`./sidebar.js`) through a symbolic link. Herdr also reloads a mod only when its file is replaced, not when it is overwritten in place, so when you copy by hand, replace the file: `cp --remove-destination <file> ~/.config/herdr-app/<the same path>`. A plain `cp` overwrites in place and Herdr keeps the old mod. Layouts reload on their own.

The sync rules in [`packages/desktop.yaml`](../../packages/desktop.yaml) exclude this `AGENTS.md`, which Herdr writes itself, and `tools/herdr-sync`, which only agents run.

Create new configuration files in this repository first, then sync.
