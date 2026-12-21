// Launches VS Code with the extension under development and runs the test suite in it,
// against the language server built by dune.
//
// Environment:
//   CREUSOT_LSP  path to the creusot-lsp executable
//                (default: _build/install/default/bin/creusot-lsp)
//   VSCODE_VERSION  VS Code version to download (default: stable)

import * as fs from "fs";
import * as os from "os";
import * as path from "path";
import { runTests } from "@vscode/test-electron";

async function main() {
  const root = path.resolve(__dirname, "../..");
  const lspPath = path.resolve(process.env.CREUSOT_LSP || path.join(root, "_build/install/default/bin/creusot-lsp"));
  if (!fs.existsSync(lspPath)) {
    console.error(`Language server not found: ${lspPath}\nBuild it with \`dune build\` or set CREUSOT_LSP.`);
    process.exit(1);
  }

  // Fresh user settings pointing the extension to the server under test.
  const userDataDir = fs.mkdtempSync(path.join(os.tmpdir(), "creusot-ide-test-"));
  fs.mkdirSync(path.join(userDataDir, "User"));
  fs.writeFileSync(
    path.join(userDataDir, "User", "settings.json"),
    JSON.stringify({ "creusot.lspPath": lspPath }, null, 2),
  );

  try {
    await runTests({
      version: process.env.VSCODE_VERSION || "stable",
      extensionDevelopmentPath: root,
      extensionTestsPath: path.join(__dirname, "suite", "index.js"),
      launchArgs: [
        path.join(root, "vscode", "test", "fixture"),
        "--disable-extensions",
        "--disable-workspace-trust",
        "--user-data-dir",
        userDataDir,
      ],
    });
  } catch (err) {
    console.error("Tests failed:", err);
    process.exit(1);
  } finally {
    fs.rmSync(userDataDir, { recursive: true, force: true });
  }
}

main();
