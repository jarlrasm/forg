# forg for VS Code

Highlighting for `.forg` files, and through `forgc lsp`: errors as you type, the type on hover, go to definition,
formatting with `forgc fmt` and the outline of a file.

## Install

`forgc` has to be on the `PATH` (see "Installing `forgc`" in the [README](../../README.md)). Then, in this folder:

```bash
npm install
```

```bash
ln -s "$PWD" ~/.vscode/extensions/forg
```

Restart VS Code. To work on the extension instead, open this folder in VS Code and press F5.

## Settings

- `forg.server.command`: the command that starts the server, `["forgc", "lsp"]` by default.
- `forg.server.libraries`: library folders for `-I`, relative to the workspace folder, like `["lib"]`.

The server runs in the workspace folder, and uses its `Project.forg` if there is one.
