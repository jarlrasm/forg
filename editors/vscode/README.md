# forg for VS Code

Highlighting for `.forg` files, and through `forgc lsp`: errors as you type, the type on hover, go to definition,
formatting with `forgc fmt` and the outline of a file.

## Install

`forgc` has to be on the `PATH` (see "Installing `forgc`" in the
[README](https://github.com/jarlrasm/forg/blob/master/README.md#installing-forgc)). Then, in this folder, get the
language client, make the package `forg-0.1.0.vsix` and install it:

```bash
npm install
```

```bash
npm run package
```

```bash
code --install-extension forg-0.1.0.vsix
```

Restart VS Code. `npm run package` gets `@vscode/vsce` with `npx` the first time.

## Working on the extension

Open this folder in VS Code and press F5, or link the folder instead of installing the package, so a change is
there after a restart:

```bash
ln -s "$PWD" ~/.vscode/extensions/forg
```

## Settings

- `forg.server.command`: the command that starts the server, `["forgc", "lsp"]` by default.
- `forg.server.libraries`: library folders for `-I`, relative to the workspace folder, like `["lib"]`.

The server runs in the workspace folder, and uses its `Project.forg` if there is one.
