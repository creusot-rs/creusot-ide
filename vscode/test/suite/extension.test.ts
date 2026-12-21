// End-to-end tests: VS Code -> extension -> creusot-lsp, checked through VS Code's
// provider commands (what the editor itself calls to render code lenses and links).
// The workspace is vscode/test/fixture.

import * as assert from "assert";
import * as path from "path";
import * as vscode from "vscode";

const extensionId = "creusot-rs.creusot-ide";

function fixtureUri(file: string): vscode.Uri {
  const folder = vscode.workspace.workspaceFolders?.[0];
  assert.ok(folder, "the fixture workspace should be open");
  return vscode.Uri.joinPath(folder.uri, file);
}

// Retry until `f` returns a non-empty array: the server may still be starting.
async function poll<T>(f: () => Thenable<T[] | undefined>, timeoutMs = 30000): Promise<T[]> {
  const deadline = Date.now() + timeoutMs;
  for (;;) {
    const result = await f();
    if (result && result.length > 0) {
      return result;
    }
    if (Date.now() > deadline) {
      return result ?? [];
    }
    await new Promise((resolve) => setTimeout(resolve, 500));
  }
}

const fmtRange = (r: vscode.Range) => `${r.start.line}:${r.start.character}-${r.end.line}:${r.end.character}`;

suite("Creusot IDE", () => {
  suiteSetup(async () => {
    const extension = vscode.extensions.getExtension(extensionId);
    assert.ok(extension, `extension ${extensionId} should be installed`);
    await extension.activate();
  });

  test("extension is active", () => {
    assert.strictEqual(vscode.extensions.getExtension(extensionId)?.isActive, true);
  });

  // Creusot >= 0.7 output: the module name comes from the file path under verif/<crate>_<kind>/,
  // the impl subject from the comment after the header.
  for (const [file, title] of [
    ["verif/fixture_rlib/f.coma", "f::M"],
    ["verif/fixture_rlib/impl_Clone_for_S/clone.coma", "impl{<S as std::clone::Clone>}::clone::M"],
  ]) {
    test(`coma file: code lens with the demangled name of ${file}`, async () => {
      const uri = fixtureUri(file);
      const doc = await vscode.workspace.openTextDocument(uri);
      await vscode.window.showTextDocument(doc);
      assert.strictEqual(doc.languageId, "coma");

      const lenses = await poll(() =>
        vscode.commands.executeCommand<vscode.CodeLens[]>("vscode.executeCodeLensProvider", uri),
      );
      assert.deepStrictEqual(
        lenses.map((lens) => [lens.command?.title, lens.command?.command]),
        [[title, "creusot.peekLocations"]],
      );
    });
  }

  test("coma file: source locations are document links", async () => {
    const uri = fixtureUri("verif/fixture_rlib/f.coma");
    const doc = await vscode.workspace.openTextDocument(uri);
    await vscode.window.showTextDocument(doc);
    assert.strictEqual(doc.languageId, "coma");

    const links = await poll(() =>
      vscode.commands.executeCommand<vscode.DocumentLink[]>("vscode.executeLinkProvider", uri),
    );
    const actual = links
      .map((link) => [fmtRange(link.range), link.target && path.basename(link.target.path)])
      .sort();
    assert.deepStrictEqual(actual, [
      ["0:0-0:28", "lib.rs"], // (* #"src/lib.rs" 1 0 1 23 *)
      ["2:16-2:36", "lib.rs"], // "src/lib.rs" 2 4 2 5
    ]);
  });
});
