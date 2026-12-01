"""A fake language server for the vowls tests.

Usage: python3 fake-server.py CONFIG

CONFIG is a JSON object:

  name              name used in the answers (default "fake")
  encoding          positionEncoding to choose: "utf-8", "utf-16" or "utf-32"
  delays            {method: seconds} to wait before answering
  hold              methods to hold until the fake/release notification
  initialize_error  true to respond to initialize with an error
  completion        list of completion items
  completion_shape  "array" for CompletionItem[], "null" for no result
  completion_provider  capability override, e.g. {} or false
  resolve_edits     additional text edits returned by completionItem/resolve
  hover             text of the hover response, including an empty string
  incomplete        true to mark completion answers incomplete
  references        list of locations
  formatting        list of text edits
  diagnostics       list of diagnostics published after each change
  content_modified  list of methods whose first request fails with ContentModified
  partial           true to send references as partial results
  watch             true to register a watcher of **/*.txt after initialization

Besides LSP, it answers these requests:

  fake/text       the text of a document as the server sees it ({"uri": ...})
  fake/log        the methods, opened documents, and ids of cancelled requests
  fake/release    release pending and future requests for {"method": ...}
"""

import json
import sys
import threading

CONFIG = json.loads(sys.argv[1]) if len(sys.argv) > 1 else {}
LOCK = threading.Lock()
DOCS = {}
LOG = []
OPENED = []
HELD = {method: [] for method in CONFIG.get("hold", [])}
CANCELLED = set()
FAILED_ONCE = set()
ENCODING = CONFIG.get("encoding", "utf-16")


def send(message):
    body = json.dumps(message).encode("utf-8")
    with LOCK:
        sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(body))
        sys.stdout.buffer.write(body)
        sys.stdout.buffer.flush()


def read_message():
    length = None
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        name, _, value = line.decode("ascii").partition(":")
        if name.lower() == "content-length":
            length = int(value)
    return json.loads(sys.stdin.buffer.read(length).decode("utf-8"))


def units(text):
    if ENCODING == "utf-8":
        return len(text.encode("utf-8"))
    if ENCODING == "utf-32":
        return len(text)
    return len(text.encode("utf-16-le")) // 2


def offset(text, position):
    lines = text.split("\n")
    line = position["line"]
    start = sum(len(l) + 1 for l in lines[:line])
    current = lines[line] if line < len(lines) else ""
    column = 0
    for i, _ in enumerate(current):
        if units(current[:i]) >= position["character"]:
            column = i
            break
    else:
        column = len(current)
    return start + column


def apply_change(text, change):
    if "range" not in change:
        return change["text"]
    beg = offset(text, change["range"]["start"])
    end = offset(text, change["range"]["end"])
    return text[:beg] + change["text"] + text[end:]


def capabilities():
    return {
        "positionEncoding": ENCODING,
        "textDocumentSync": {"openClose": True, "change": 2, "save": {"includeText": False}},
        "completionProvider": CONFIG.get("completion_provider",
                                         {"triggerCharacters": ["."], "resolveProvider": True}),
        "referencesProvider": True,
        "definitionProvider": True,
        "hoverProvider": True,
        "signatureHelpProvider": {"triggerCharacters": ["("]},
        "documentFormattingProvider": True,
        "renameProvider": True,
        "codeActionProvider": True,
        "executeCommandProvider": {"commands": ["fake.apply"]},
        "workspaceSymbolProvider": True,
        "inlayHintProvider": True,
        "documentSymbolProvider": True,
    }


def whole_first_word(uri, text):
    """Return a text edit replacing the first word of the document URI with TEXT."""
    doc = DOCS.get(uri, "")
    word = len(doc) - len(doc.lstrip("abcdefghijklmnopqrstuvwxyz"))
    return {"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": word}},
            "newText": text}


def first_uri():
    return next(iter(DOCS), None)


def answer(message):
    method = message["method"]
    params = message.get("params") or {}
    if method == "initialize":
        return {"capabilities": capabilities(), "serverInfo": {"name": CONFIG.get("name", "fake")}}
    if method == "shutdown":
        return None
    if method == "textDocument/completion":
        items = CONFIG.get("completion", [])
        if CONFIG.get("completion_shape") == "array":
            return items
        if CONFIG.get("completion_shape") == "null":
            return None
        return {"isIncomplete": bool(CONFIG.get("incomplete")), "items": items}
    if method == "completionItem/resolve":
        item = dict(params)
        item["documentation"] = "doc of " + item["label"]
        if "resolve_edits" in CONFIG:
            item["additionalTextEdits"] = CONFIG["resolve_edits"]
        return item
    if method == "textDocument/references":
        token = params.get("partialResultToken")
        if CONFIG.get("partial") and token is not None:
            for location in CONFIG.get("references", []):
                send({"jsonrpc": "2.0", "method": "$/progress",
                      "params": {"token": token, "value": [location]}})
            return []
        return CONFIG.get("references", [])
    if method == "textDocument/definition":
        return CONFIG.get("references", [])[:1]
    if method == "textDocument/hover":
        return {"contents": {"kind": "plaintext", "value": CONFIG.get("hover", CONFIG.get("name", "fake") + " hover")}}
    if method == "textDocument/formatting":
        return CONFIG.get("formatting", [])
    if method == "textDocument/signatureHelp":
        return {"signatures": [{"label": "f(a, b)", "parameters": [{"label": "a"}, {"label": "b"}]}],
                "activeSignature": 0, "activeParameter": 1}
    if method == "textDocument/rename":
        uri = params["textDocument"]["uri"]
        return {"changes": {uri: [whole_first_word(uri, params["newName"])]}}
    if method == "textDocument/codeAction":
        uri = params["textDocument"]["uri"]
        return [{"title": "Shout", "kind": "quickfix",
                 "edit": {"changes": {uri: [whole_first_word(uri, "SHOUT")]}}},
                {"title": "Apply by command", "command": {"title": "apply", "command": "fake.apply"}}]
    if method == "workspace/executeCommand":
        uri = first_uri()
        send({"jsonrpc": "2.0", "id": "applyEdit-1", "method": "workspace/applyEdit",
              "params": {"edit": {"changes": {uri: [whole_first_word(uri, "applied")]}}}})
        return None
    if method == "textDocument/inlayHint":
        return [{"position": {"line": 0, "character": 1}, "label": ": hint", "kind": 1}]
    if method == "workspace/symbol":
        uri = first_uri()
        return [{"name": "fred", "kind": 12,
                 "location": {"uri": uri, "range": {"start": {"line": 1, "character": 0},
                                                    "end": {"line": 1, "character": 4}}}}]
    if method == "textDocument/documentSymbol":
        rng = {"start": {"line": 1, "character": 0}, "end": {"line": 1, "character": 4}}
        return [{"name": "fred", "kind": 12, "range": rng, "selectionRange": rng}]
    if method == "fake/text":
        return DOCS.get(params["uri"])
    if method == "fake/log":
        return {"methods": list(LOG), "opened": list(OPENED), "cancelled": sorted(CANCELLED)}
    raise KeyError(method)


def respond(message, delay):
    def run():
        if message["id"] in CANCELLED:
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32800, "message": "cancelled"}})
            return
        if message["method"] == "initialize" and CONFIG.get("initialize_error"):
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32603, "message": "initialization failed"}})
            return
        if message["method"] in CONFIG.get("content_modified", []) and message["method"] not in FAILED_ONCE:
            FAILED_ONCE.add(message["method"])
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32801, "message": "content modified"}})
            return
        try:
            result = answer(message)
            send({"jsonrpc": "2.0", "id": message["id"], "result": result})
        except KeyError:
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32601, "message": "unknown method"}})

    if delay > 0:
        timer = threading.Timer(delay, run)
        timer.daemon = True
        timer.start()
    else:
        run()


def publish(uri):
    if "diagnostics" in CONFIG:
        send({"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics",
              "params": {"uri": uri, "diagnostics": CONFIG["diagnostics"]}})


def main():
    while True:
        message = read_message()
        if message is None:
            return
        method = message.get("method")
        if method is None:
            LOG.append("response:" + str(message.get("id")))
            continue
        LOG.append(method)
        params = message.get("params") or {}
        if "id" in message:
            if method in HELD:
                HELD[method].append(message)
            else:
                respond(message, CONFIG.get("delays", {}).get(method, 0))
        elif method == "fake/release":
            for request in HELD.pop(params["method"], []):
                respond(request, 0)
        elif method == "exit":
            return
        elif method == "initialized" and CONFIG.get("watch"):
            send({"jsonrpc": "2.0", "id": "register-1", "method": "client/registerCapability",
                  "params": {"registrations": [{"id": "watch", "method": "workspace/didChangeWatchedFiles",
                                                "registerOptions": {"watchers": [{"globPattern": "**/*.txt"}]}}]}})
        elif method == "$/cancelRequest":
            CANCELLED.add(params["id"])
        elif method == "textDocument/didOpen":
            doc = params["textDocument"]
            DOCS[doc["uri"]] = doc["text"]
            OPENED.append(doc)
            publish(doc["uri"])
        elif method == "textDocument/didChange":
            uri = params["textDocument"]["uri"]
            for change in params["contentChanges"]:
                DOCS[uri] = apply_change(DOCS[uri], change)
            publish(uri)


if __name__ == "__main__":
    main()
