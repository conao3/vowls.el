"""A fake language server for the vowls tests.

Usage: python3 fake-server.py CONFIG

CONFIG is a JSON object:

  name              name used in the answers (default "fake")
  encoding          positionEncoding to choose: "utf-8", "utf-16" or "utf-32"
  delays            {method: seconds} to wait before answering
  hold              methods to hold until the fake/release notification
  ignore_exit       keep running after receiving exit
  initialize_error  true to respond to initialize with an error
  completion        list of completion items
  completion_shape  "array" for CompletionItem[], "null" for no result
  completion_provider  capability override, e.g. {} or false
  resolve_edits     additional text edits returned by completionItem/resolve
  hover             text of the plaintext hover response
  hover_contents    override contents with Markdown or MarkedString data
  sync              override textDocumentSync
  prepare_rename    result of prepareRename, including null
  prepare_rename_error  true to reject prepareRename
  quickfixes        quick fix objects, with edits taken from their titles
  tcp               announce an ephemeral loopback port and serve one client
  navigation        offer hierarchy, code lens and document link providers
  inlay_label       label of the inlay hint
  document_highlights  highlights returned by documentHighlight, or null
  semantic_range_only  advertise only range support for semantic tokens
  semantic_tokens   data array for semantic tokens
  incomplete        true to mark completion answers incomplete
  references        list of locations
  formatting        list of text edits
  diagnostics       list of diagnostics published after each change
  pull_diagnostics  list of diagnostics returned by textDocument/diagnostic
  content_modified  list of methods whose first request fails with ContentModified
  partial           true to send references as partial results
  watch             true to register a watcher of **/*.txt after initialization
  workspace_symbols  symbols answered to workspace/symbol, {name, containerName, line},
                    located in the first opened document

Besides LSP, it answers these requests:

  fake/initialize the parameters received in the initialize request
  fake/text       the text of a document as the server sees it ({"uri": ...})
  fake/log        received methods, document notifications, request params of interest,
                  and cancelled ids
  fake/publish    send one publishDiagnostics notification using the given params
  fake/request    send a request to the client with the given id, method and params
  fake/release    release pending and future requests for {"method": ...}
"""

import json
import os
import socket
import sys
import threading

CONFIG = json.loads(sys.argv[1]) if len(sys.argv) > 1 else {}
LOCK = threading.Lock()
DOCS = {}
LOG = []
INITIALIZE_PARAMS = {}
OPENED = []
DOCUMENT_EVENTS = []
SAVES = []
WATCH_CHANGES = []
ACTION_CONTEXTS = []
COMMAND_PARAMS = []
CONFIGURATIONS = []
RESPONSES = []
DIAG_REQUESTS = []
RANGE_FORMATS = []
ON_TYPE_FORMATS = []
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
    result = {
        "positionEncoding": ENCODING,
        "textDocumentSync": CONFIG.get("sync", {"openClose": True, "change": 2, "save": {"includeText": False}}),
        "completionProvider": CONFIG.get("completion_provider",
                                         {"triggerCharacters": ["."], "resolveProvider": True}),
        "referencesProvider": True,
        "definitionProvider": True,
        "hoverProvider": True,
        "signatureHelpProvider": {"triggerCharacters": ["("]},
        "documentFormattingProvider": True,
        "renameProvider": {"prepareProvider": True} if "prepare_rename" in CONFIG else True,
        "codeActionProvider": {"resolveProvider": True} if CONFIG.get("code_action_resolve") else True,
        "executeCommandProvider": {"commands": ["fake.apply", "fake.arguments"]},
        "workspaceSymbolProvider": True,
        "inlayHintProvider": True,
        "documentSymbolProvider": True,
    }
    if "document_highlights" in CONFIG:
        result["documentHighlightProvider"] = True
    if CONFIG.get("navigation"):
        result.update(
            callHierarchyProvider=True,
            typeHierarchyProvider=True,
            codeLensProvider={"resolveProvider": True},
            documentLinkProvider={"resolveProvider": True},
        )
    if "range_formatting" in CONFIG:
        result["documentRangeFormattingProvider"] = True
    if "on_type_formatting" in CONFIG:
        result["documentOnTypeFormattingProvider"] = {
            "firstTriggerCharacter": "\n",
            "moreTriggerCharacter": [";"],
        }
    if "semantic_tokens" in CONFIG:
        full_val = {"delta": True} if "semantic_delta" in CONFIG else True
        result["semanticTokensProvider"] = {
            "legend": {"tokenTypes": ["variable", "function"], "tokenModifiers": []},
            "range" if CONFIG.get("semantic_range_only") else "full": full_val,
        }
    if "pull_diagnostics" in CONFIG:
        result["diagnosticProvider"] = {
            "identifier": "fake",
            "interFileDependencies": False,
            "workspaceDiagnostics": False,
        }
    if "locations_by_method" in CONFIG:
        result["typeDefinitionProvider"] = True
        result["implementationProvider"] = True
        result["declarationProvider"] = True
    return result


def whole_first_word(uri, text):
    """Return a text edit replacing the first word of the document URI with TEXT."""
    doc = DOCS.get(uri, "")
    word = len(doc) - len(doc.lstrip("abcdefghijklmnopqrstuvwxyz"))
    return {"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": word}},
            "newText": text}


def replace_symbol(uri, symbol, text):
    """Return text edits replacing occurrences of SYMBOL in document URI with TEXT."""
    edits = []
    for line_no, line in enumerate(DOCS.get(uri, "").split("\n")):
        col = line.find(symbol)
        if col >= 0:
            beg = units(line[:col])
            end = units(line[:col + len(symbol)])
            edits.append({"range": {"start": {"line": line_no, "character": beg},
                                    "end": {"line": line_no, "character": end}},
                          "newText": text})
    return edits


def first_uri():
    return next(iter(DOCS), None)


def answer(message):
    method = message["method"]
    params = message.get("params") or {}
    if method == "initialize":
        INITIALIZE_PARAMS.update(params)
        return {"capabilities": capabilities(), "serverInfo": {"name": CONFIG.get("name", "fake")}}
    if method == "shutdown":
        return None
    if CONFIG.get("navigation"):
        uri = first_uri()
        span = whole_first_word(uri, "")["range"]
        item = {
            "name": "symbol",
            "kind": 12,
            "uri": uri,
            "range": span,
            "selectionRange": span,
            "data": {"owner": CONFIG.get("name", "fake")},
        }
        if method in (
            "textDocument/prepareCallHierarchy",
            "textDocument/prepareTypeHierarchy",
        ):
            assert params["textDocument"]["uri"] == uri and "position" in params
            return [item]
        if method.startswith(("callHierarchy/", "typeHierarchy/")):
            assert params["item"] == item
            if method == "callHierarchy/incomingCalls":
                return [{"from": item, "fromRanges": [span]}]
            if method == "callHierarchy/outgoingCalls":
                return [{"to": item, "fromRanges": [span]}]
            return [item]
        if method in ("textDocument/codeLens", "textDocument/documentLink"):
            assert params["textDocument"]["uri"] == uri
            return [{"range": span, "data": item["data"]}]
        if method == "codeLens/resolve":
            assert params["data"] == item["data"]
            return dict(
                params,
                command={
                    "title": "Run",
                    "command": "fake.arguments",
                    "arguments": [42],
                },
            )
        if method == "documentLink/resolve":
            assert params["data"] == item["data"]
            return dict(params, target="https://example.invalid/")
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
        return {"contents": CONFIG.get("hover_contents", {
            "kind": "plaintext", "value": CONFIG.get("hover", CONFIG.get("name", "fake") + " hover"),
        })}
    if method == "textDocument/formatting":
        return CONFIG.get("formatting", [])
    if method == "textDocument/rangeFormatting":
        RANGE_FORMATS.append(params.get("range"))
        return CONFIG.get("range_formatting", [])
    if method == "textDocument/onTypeFormatting":
        ON_TYPE_FORMATS.append({"ch": params.get("ch"), "position": params.get("position")})
        return CONFIG.get("on_type_formatting", [])
    if method in ("textDocument/typeDefinition", "textDocument/implementation", "textDocument/declaration"):
        table = CONFIG.get("locations_by_method") or {}
        return table.get(method, [])
    if method == "textDocument/diagnostic":
        assert params["identifier"] == "fake"
        prev = params.get("previousResultId")
        DIAG_REQUESTS.append(prev)
        rid = CONFIG.get("diagnostic_result_id", "pull-r1")
        if prev == rid:
            return {"kind": "unchanged", "resultId": rid}
        return {"kind": "full", "resultId": rid, "items": CONFIG.get("pull_diagnostics", [])}
    if method == "textDocument/signatureHelp":
        return {"signatures": [{"label": "f(a, b)", "parameters": [{"label": "a"}, {"label": "b"}]}],
                "activeSignature": 0, "activeParameter": 1}
    if method == "textDocument/prepareRename":
        return CONFIG["prepare_rename"]
    if method == "textDocument/rename":
        uri = params["textDocument"]["uri"]
        if CONFIG.get("rename_all"):
            return {"changes": {u: replace_symbol(u, "fred", params["newName"]) for u in DOCS}}
        return {"changes": {uri: [whole_first_word(uri, params["newName"])]}}
    if method == "textDocument/codeAction":
        uri = params["textDocument"]["uri"]
        ACTION_CONTEXTS.append(params["context"])
        if "quickfixes" in CONFIG:
            return [{"title": "Refactor", "kind": "refactor", "isPreferred": True}] + [
                {"kind": "quickfix", **fix,
                 "edit": {"changes": {uri: [whole_first_word(uri, fix["title"])]}}}
                for fix in CONFIG["quickfixes"]
            ]
        if CONFIG.get("code_action_resolve"):
            return [{"title": "Deferred shout", "kind": "quickfix", "data": {"uri": uri}},
                    {"title": "Apply by command", "command": {"title": "apply", "command": "fake.apply"}}]
        return [{"title": "Shout", "kind": "quickfix",
                 "edit": {"changes": {uri: [whole_first_word(uri, "SHOUT")]}}},
                {"title": "Apply by command", "command": {"title": "apply", "command": "fake.apply"}}]
    if method == "codeAction/resolve":
        action = dict(params)
        uri = action["data"]["uri"]
        action["edit"] = {"changes": {uri: [whole_first_word(uri, "RESOLVED")]}}
        return action
    if method == "workspace/executeCommand":
        COMMAND_PARAMS.append(params)
        if params.get("command") == "fake.arguments":
            return None
        uri = first_uri()
        send({"jsonrpc": "2.0", "id": "applyEdit-1", "method": "workspace/applyEdit",
              "params": {"edit": {"changes": {uri: [whole_first_word(uri, "applied")]}}}})
        return None
    if method == "textDocument/semanticTokens/full" and "semantic_tokens" in CONFIG:
        ans = {"data": CONFIG["semantic_tokens"]}
        if "semantic_delta" in CONFIG:
            ans["resultId"] = "sem-r1"
        return ans
    if method == "textDocument/semanticTokens/full/delta" and "semantic_delta" in CONFIG:
        return {"resultId": "sem-r2", "edits": CONFIG["semantic_delta"]}
    if method == "textDocument/inlayHint":
        return [
            {
                "position": {"line": 0, "character": 1},
                "kind": 1,
                "tooltip": {"kind": "plaintext", "value": "Type info"},
                "label": CONFIG.get("inlay_label", ": hint"),
            }
        ]
    if method == "workspace/symbol" and "workspace_symbols" in CONFIG:
        uri = first_uri()
        out = []
        for sym in CONFIG["workspace_symbols"]:
            loc = {"uri": uri}
            if "line" in sym and sym["line"] is not None:
                loc["range"] = {"start": {"line": sym["line"], "character": 0},
                                "end": {"line": sym["line"], "character": 1}}
            out.append({"name": sym["name"], "kind": 12,
                        "containerName": sym.get("containerName", ""),
                        "location": loc})
        return out
    if method == "workspace/symbol":
        uri = first_uri()
        return [{"name": "fred", "kind": 12,
                 "location": {"uri": uri, "range": {"start": {"line": 1, "character": 0},
                                                    "end": {"line": 1, "character": 4}}}}]
    if method == "textDocument/documentHighlight":
        return CONFIG["document_highlights"]
    if method == "textDocument/documentSymbol":
        rng = {"start": {"line": 1, "character": 0}, "end": {"line": 1, "character": 4}}
        return [{"name": "fred", "kind": 12, "range": rng, "selectionRange": rng}]
    if method == "fake/initialize":
        return INITIALIZE_PARAMS
    if method == "fake/text":
        return DOCS.get(params["uri"])
    if method == "fake/log":
        return {"methods": list(LOG), "opened": list(OPENED), "documents": list(DOCUMENT_EVENTS),
                "cancelled": sorted(CANCELLED),
                "saves": list(SAVES), "watched": list(WATCH_CHANGES), "actions": list(ACTION_CONTEXTS),
                "commands": list(COMMAND_PARAMS), "configurations": list(CONFIGURATIONS),
                "responses": list(RESPONSES), "diag_requests": list(DIAG_REQUESTS),
                "range_formats": list(RANGE_FORMATS), "on_type_formats": list(ON_TYPE_FORMATS)}
    if method == "fake/publish":
        send({"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics", "params": params})
        return None
    if method == "fake/request":
        send({"jsonrpc": "2.0", **params})
        return None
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
        if message["method"] == "textDocument/semanticTokens/full/delta" and CONFIG.get("semantic_delta_error_once") and "semantic_delta" not in FAILED_ONCE:
            FAILED_ONCE.add("semantic_delta")
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32602, "message": "stale resultId"}})
            return
        if message["method"] == "codeAction/resolve" and CONFIG.get("code_action_resolve_error_once") and "code_action_resolve" not in FAILED_ONCE:
            FAILED_ONCE.add("code_action_resolve")
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32603, "message": "resolve action failed"}})
            return
        if message["method"] == "textDocument/prepareRename" and CONFIG.get("prepare_rename_error"):
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32602, "message": "cannot rename"}})
            return
        if message["method"] == "completionItem/resolve" and CONFIG.get("resolve_error_once") and "completionItem/resolve" not in FAILED_ONCE:
            FAILED_ONCE.add("completionItem/resolve")
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32603, "message": "resolve failed"}})
            return
        if message["method"] in CONFIG.get("always_content_modified", []):
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32801, "message": "content modified"}})
            return
        if message["method"] in CONFIG.get("always_server_cancelled", []):
            send({"jsonrpc": "2.0", "id": message["id"],
                  "error": {"code": -32802, "message": "server cancelled"}})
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
            RESPONSES.append(message)
            LOG.append("response:" + str(message.get("id")))
            continue
        LOG.append(method)
        params = message.get("params") or {}
        if method in ("textDocument/didOpen", "textDocument/didChange", "textDocument/didClose"):
            DOCUMENT_EVENTS.append([method, params["textDocument"]["uri"]])
        if "id" in message:
            if method in HELD:
                HELD[method].append(message)
            else:
                respond(message, CONFIG.get("delays", {}).get(method, 0))
        elif method == "fake/release":
            for request in HELD.pop(params["method"], []):
                respond(request, 0)
        elif method == "exit" and not CONFIG.get("ignore_exit"):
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
        elif method == "textDocument/didClose":
            DOCS.pop(params["textDocument"]["uri"], None)
        elif method == "workspace/didChangeConfiguration":
            CONFIGURATIONS.append(params)
        elif method == "workspace/didChangeWatchedFiles":
            WATCH_CHANGES.extend(params["changes"])
        elif method == "textDocument/didSave":
            SAVES.append(params)
        elif method == "textDocument/didChange":
            uri = params["textDocument"]["uri"]
            for change in params["contentChanges"]:
                DOCS[uri] = apply_change(DOCS[uri], change)
            publish(uri)


if __name__ == "__main__":
    if CONFIG.get("tcp"):
        with socket.socket() as listener:
            listener.bind(("127.0.0.1", 0))
            listener.listen()
            print(listener.getsockname()[1], flush=True)
            connection, _ = listener.accept()
            with connection:
                os.dup2(connection.fileno(), 0)
                os.dup2(connection.fileno(), 1)
                main()
    else:
        main()
