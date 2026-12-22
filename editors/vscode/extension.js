const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

function serverOptions() {
  const config = vscode.workspace.getConfiguration("forg");
  const [command, ...args] = config.get("server.command");
  const libraries = config.get("server.libraries").flatMap((folder) => ["-I", folder]);
  const folder = vscode.workspace.workspaceFolders?.[0]?.uri.fsPath;
  return { command, args: [...args, ...libraries], options: folder ? { cwd: folder } : {} };
}

function activate() {
  client = new LanguageClient("forg", "forg", serverOptions(), {
    documentSelector: [{ scheme: "file", language: "forg" }],
  });
  return client.start();
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
