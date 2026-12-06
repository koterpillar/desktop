# Herdr configuration

Herdr reads its live configuration from `~/.config/herdr-app/`. Edit the repository files in `config/herdr-app/` first. If you edit or create a file in Herdr, bring the intended changes back to the repository before you commit.

Mybox installs these files on a full run. To apply changes by hand, copy the repository configuration files to the same relative paths under `~/.config/herdr-app/`. Skip `AGENTS.md` because Herdr writes its own copy there.

Keep `settings.json` and `layouts/my-main.json` as symbolic links to their repository files. Herdr writes to those paths when you change its appearance. If either path is a regular file, bring any intended changes back to the repository before restoring the link.

Use a temporary file next to the destination, then move it into place. Herdr reloads a mod when the file is replaced. Copy icons and all mod files, including files imported by another mod file, as regular files. Herdr needs regular files to load those icons and imports.

From the repository root, set `file` to the path under `config/herdr-app/` for each file you copy.

```sh
(
    file=mods/my-tabs/main.js
    destination="$HOME/.config/herdr-app/$file"
    directory="$(dirname "$destination")"
    mkdir -p "$directory" || exit 1
    temporary="$(mktemp "$directory/.herdr-copy.XXXXXX")" || exit 1
    trap 'rm -f "$temporary"' EXIT
    cp -p "config/herdr-app/$file" "$temporary" && mv -f "$temporary" "$destination"
)
```

If you delete or rename a repository file, remove its old live copy by hand. Keep files Herdr created, such as its data and any layouts or mods you duplicated in the app. After copying, run `herdr-app status` and look for errors.
