import { workspace, ExtensionContext, Uri, window } from "vscode";
import * as vscode from "vscode";
import child_process from "child_process";
import process, { env } from "process";
import path from "path";
import os from "os";
import fs from "fs";

import {
  LanguageClient,
  LanguageClientOptions,
  Executable,
  State,
} from "vscode-languageclient/node";

// Default install location of Creusot
function getDefaultLSPPath(): string {
  if (process.platform == 'darwin') {
    return path.join(os.homedir(), '.creusot', '_opam', 'bin', "creusot-lsp");
  } else {
    return path.join(env.XDG_DATA_HOME || path.join(os.homedir(), ".local", "share"), "creusot", "_opam", "bin", "creusot-lsp");
  }
}

function creusotLspPath(): string {
   return workspace.getConfiguration("creusot").get("lspPath") || ""
}

function creusotHome(): string {
   return workspace.getConfiguration("creusot").get("home") || ""
}

function creusotDataHome(): string {
   return workspace.getConfiguration("creusot").get("dataHome") || ""
}

function creusotConfigHome(): string {
   return workspace.getConfiguration("creusot").get("configHome") || ""
}

function creusotDebug(): boolean {
  return workspace.getConfiguration("creusot").get("debug") || false
}

function creusotJobs(): number {
  return workspace.getConfiguration("creusot").get("jobs") || 2
}

function getLspPath(): string {
  const lspPath: string = creusotLspPath();
  return lspPath === "" ? getDefaultLSPPath() : lspPath;
}

function getServerExecutable(): Executable {
  const exe: Executable = { command: getLspPath() };
  if (creusotDebug()) {
    exe.args = ["--debug"];
  }
  return exe
}

const languages = [
  { scheme: "file", language: "rust" },
  { scheme: "file", language: "coma" },
  { scheme: "file", language: "why3session" },
  { scheme: "file", language: "why3proof" },
];

function cargoCreusot(args: Array<string>): { status: number|null, stdout: string|Buffer, stderr: string|Buffer } {
  const options: child_process.SpawnSyncOptions = {};
  const home = creusotHome();
  const dataHome = creusotDataHome();
  const configHome = creusotConfigHome();
  if (home !== "" || dataHome !== "" || configHome !== "") {
    const env = { ...process.env };
    if (home !== "") {
      env.HOME = home;
    }
    if (dataHome !== "") {
      env.XDG_DATA_HOME = dataHome;
    }
    if (configHome !== "") {
      env.XDG_CONFIG_HOME = configHome;
    }
    options.env = env;
  }
  return child_process.spawnSync("cargo", args, options);
}

function getCreusotVersion(): Array<number>|null {
  const raw_output = cargoCreusot(["creusot", "version"]);
  if (raw_output.status != 0) {
    window.showErrorMessage("Could not get cargo creusot version: failed to run `cargo creusot version`");
    return null;
  }
  const output = typeof raw_output.stdout == 'string' ? raw_output.stdout : raw_output.stdout.toString();
  const match = output.match(/cargo-creusot (\d+)\.(\d+)\.(\d+)(-[a-z]*)?/);
  if (match === null) {
    window.showErrorMessage("Could not get cargo creusot version: failed to parse output of `cargo creusot version`");
    return null;
  }
  return [+match[1], +match[2], +match[3]];
}

const version = getCreusotVersion();

function creusotVersionAtLeast(major: number, minor: number, fix: number): boolean {
  if (version === null) {
    // Either Creusot could not be found, or Creusot changed its version output; we can't do anything about the former so we assume the latter here.
    return true
  }
  return major < version[0] || major == version[0] && (minor < version[1] || minor == version[1] && (fix < version[2] || fix == version[2]))
}

function startServer(context: ExtensionContext): { client: LanguageClient, start: (explicit?: boolean) => Promise<void> } {
  const outputChannel = vscode.window.createOutputChannel("Creusot IDE", { log: true });
  const traceOutputChannel = vscode.window.createOutputChannel("Creusot IDE Trace", { log: true });
  const clientOptions: LanguageClientOptions = {
    outputChannel,
    traceOutputChannel,
    documentSelector: languages,
    synchronize: {},
    initializationOptions: { jobs: creusotJobs() },
  };
  const client = new LanguageClient("creusot-ide", "Creusot IDE", getServerExecutable(), clientOptions);

  // The server loads the proofs of the focused file first.
  const sendFocus = (editor: vscode.TextEditor | undefined) => {
    if (editor !== undefined && editor.document.uri.scheme === "file" && client.isRunning()) {
      client.sendNotification("creusot/didFocus", { uri: editor.document.uri.toString() });
    }
  };
  context.subscriptions.push(window.onDidChangeActiveTextEditor(sendFocus));

  const statusItem = window.createStatusBarItem(vscode.StatusBarAlignment.Left);
  statusItem.text = "$(warning) Creusot IDE";
  statusItem.tooltip = "The Creusot language server failed to start. Click to see the output.";
  statusItem.command = "creusot.showOutput";
  context.subscriptions.push(statusItem);
  registerCommand(context, "creusot.showOutput", () => outputChannel.show(true));
  context.subscriptions.push(client.onDidChangeState((e) => {
    if (e.newState === State.Running) {
      statusItem.hide();
      sendFocus(window.activeTextEditor);
    }
  }));

  // Failures are reported in the status bar. If the server executable is missing
  // and `explicit` is set (the user asked to (re)start the server), an error
  // notification is also shown. If the server fails to start, the failure is only
  // shown in the status bar.
  const notifyFailure = (message: string) => {
    window.showErrorMessage(message, "Go to output").then((choice) => {
      if (choice !== undefined) {
        outputChannel.show(true);
      }
    });
  };
  const start = async (explicit: boolean = false) => {
    const lspPath = getLspPath();
    try {
      if (path.basename(lspPath) !== lspPath) {
        fs.accessSync(lspPath, fs.constants.X_OK);
      }
    } catch {
      const message = `Creusot language server not found: ${lspPath}`;
      outputChannel.appendLine(message);
      statusItem.show();
      if (explicit) {
        notifyFailure(message);
      }
      return;
    }
    try {
      if (client.needsStop()) {
        await client.restart();
      } else {
        await client.start();
      }
    } catch {
      statusItem.show();
    }
  };
  start();
  return { client, start };
}

type RawPosition = { line: number, character: number }
type RawRange = { start: RawPosition, end: RawPosition }
type RawLocation = { uri: string, range: RawRange }
type RawItem = { id: string, label: string, range: RawRange }

const mkPosition = (raw: RawPosition) => new vscode.Position(raw.line, raw.character)
const mkRange = (raw: RawRange) => new vscode.Range(mkPosition(raw.start), mkPosition(raw.end))
const mkLocation = (raw: RawLocation) => new vscode.Location(Uri.parse(raw.uri), mkRange(raw.range))

function registerCommand(context: ExtensionContext, name: string, cmd: Parameters<typeof vscode.commands.registerCommand>[1]) {
  const disposable = vscode.commands.registerCommand(name, cmd)
  context.subscriptions.push(disposable)
}

function getExtension(fname: string): string {
  return fname.slice((fname.lastIndexOf(".") - 1 >>> 0) + 2);
}

async function createTests(client: LanguageClient) {
  const controller = vscode.tests.createTestController(
    'creusotProofs',
    'Creusot Proofs'
  );

  function addTestItems(rawUri: string, items: RawItem[]) {
    console.log("addTestItems", rawUri, items);
    const uri = Uri.parse(rawUri);
    const fileItem = controller.createTestItem(uri.toString(), uri.fsPath, uri);
    controller.items.add(fileItem);
    for (const item of items) {
      const test = controller.createTestItem(item.id, item.label, uri);
      test.range = mkRange(item.range);
      fileItem.children.add(test);
    }
  }
  client.onNotification("creusot/testitems", addTestItems);

  async function runHandler(request: vscode.TestRunRequest, cancellation: vscode.CancellationToken) {
    if (vscode.workspace.workspaceFolders === undefined) {
      vscode.window.showErrorMessage("Could not run tests: no root path found");
      return;
    }
    const rootPath = vscode.workspace.workspaceFolders[0].uri.fsPath;
    const run = controller.createTestRun(request, "Prove");
    let requests: readonly vscode.TestItem[];
    if (request.include) {
      requests = request.include
    } else {
      const tmp: vscode.TestItem[] = [];
      for (const i of controller.items) {
        tmp.push(i[1]);
      }
      requests = tmp;
    };
    for (const test of requests) {
      if (cancellation.isCancellationRequested) {
        break;
      }
      if (getExtension(test.id) === "coma") {
        async function runTest(test: vscode.TestItem, rootPath: string) {
          run.enqueued(test);
          run.started(test);
          run.appendOutput(`Starting test ${test.label} (${test.id})\n\r`);
          // Save the rust file
          if (test.uri) { await vscode.workspace.save(test.uri); }
          process.chdir(rootPath);
          // why3find prove
          const output = cargoCreusot(creusotVersionAtLeast(0, 12, 0) ? ["creusot", test.id] : ["creusot", "prove", test.id]);
          run.appendOutput(`Finishing test ${test.label}\n\r`);
          if (output.status !== 0) {
            const logs = output.stdout.toString() + "\n" + output.stderr.toString();
            run.failed(test, new vscode.TestMessage("Failed proof\n" + logs));
            return;
          }
          run.passed(test);
        }
        await runTest(test, rootPath);
      }
    }
    run.end();
  }
  controller.createRunProfile("Run", vscode.TestRunProfileKind.Run, runHandler);
  async function debugHandler(request: vscode.TestRunRequest) {
    const rootPath = vscode.workspace.rootPath;
    if (rootPath === undefined) {
      vscode.window.showErrorMessage("Could not debug tests: no root path found");
      return;
    }
    if (!request.include) { return; }
    const test0 = request.include[0];
    const run = controller.createTestRun(request, "Launch IDE", false);
    run.started(test0);
    process.chdir(rootPath);
    cargoCreusot(creusotVersionAtLeast(0, 12, 0) ? ["creusot", test0.id, "-i"] : ["creusot", "prove", test0.id, "-i"]);
    run.end();
  }
  controller.createRunProfile("Debug", vscode.TestRunProfileKind.Debug, debugHandler);
}

export function activate(context: ExtensionContext) {
  /* Basic system commands */
  registerCommand(context, "creusot.openFile", async (file) => {
    const uri = Uri.file(file);
    const document = await workspace.openTextDocument(uri);
    await window.showTextDocument(document);
  })
  registerCommand(context, "creusot.peekLocations", async (rawUri, rawPosition, rawLocations: RawLocation[]) => {
    const uri = Uri.parse(rawUri)
    const position = mkPosition(rawPosition)
    const locations = rawLocations.map(mkLocation)
    await vscode.commands.executeCommand("editor.action.peekLocations", uri, position, locations, "peek")
  })
  /* Creusot Build */
  const creusotBuild = new vscode.Task(
    { type: "shell" },
    vscode.TaskScope.Workspace,
    "Creusot Build",
    "creusot",
    new vscode.ShellExecution("cargo", creusotVersionAtLeast(0, 12, 0) ? ["creusot"] : ["creusot", "--only=coma"])
  )
  registerCommand(context, "creusot.build", async () => {
    await vscode.tasks.executeTask(creusotBuild)
  })
  /* Launch Why3 IDE */
  const why3ide = new vscode.Task(
    {
      type: "shell",
      command: "cargo",
      args: ["creusot", "why3", "ide"]
    },
    vscode.TaskScope.Workspace,
    "Launch Why3 IDE",
    "creusot",
    new vscode.ShellExecution("cargo", ["creusot", "why3", "ide"])
  )
  registerCommand(context, "creusot.why3ide", async () => {
    await vscode.tasks.executeTask(why3ide)
  })

  /* Why3find Prove */
  const creusotProve = new vscode.Task(
    {
      type: "shell",
      command: "why3find",
    },
    vscode.TaskScope.Workspace,
    "Creusot Prove",
    "creusot",
    new vscode.ShellExecution("cargo", creusotVersionAtLeast(0, 12, 0) ? ["creusot"] : ["creusot", "prove"])
  )
  registerCommand(context, "creusot.prove", async () => {
    await vscode.tasks.executeTask(creusotProve)
  })

  const { client, start } = startServer(context);

  /* Virtual document to show Why3 proof context */
  const why3Scheme = 'why3';
  const why3DocProvider = new class implements vscode.TextDocumentContentProvider {
    // TODO: emit onDidChange events when proofs change
    onDidChangeEmitter = new vscode.EventEmitter<Uri>();
    onDidChange = this.onDidChangeEmitter.event;
    provideTextDocumentContent(uri: Uri): Thenable<string> {
      return client.sendRequest("creusot/showTask", uri.toString());
    }
  }
  context.subscriptions.push(vscode.workspace.registerTextDocumentContentProvider(why3Scheme, why3DocProvider));

  createTests(client);

  registerCommand(context, "creusot.stop", async () => {
    await client.stop();
  })

  registerCommand(context, "creusot.restart", async () => {
    await start(true);
  })
}
