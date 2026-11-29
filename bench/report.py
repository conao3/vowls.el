"""Summarize bench records (records.jsonl) into report.md and SVG charts.

Usage: python3 report.py DIR [BASELINE_DIR]
"""

import collections
import json
import pathlib
import statistics
import sys

CLIENT_LABELS = {
    "none": "no LSP (floor)",
    "eglot": "eglot",
    "eglot-booster-io": "eglot + booster (I/O)",
    "control-async": "control: eglot + async references",
    "lsp-mode": "lsp-mode (plists)",
    "lsp-mode-booster": "lsp-mode + booster",
    "vowls": "vowls",
}
SCENES = ["typing", "navigation", "type-during-format", "scroll", "type-during-references"]

SURFACE, TEXT, TEXT2, BLUE = "#fcfcfb", "#0b0b0b", "#52514e", "#2a78d6"


def percentile(values, p):
    if not values:
        return None
    v = sorted(values)
    return v[min(len(v) - 1, int(p * len(v)))]


def fmt(x, digits=0):
    return "-" if x is None else f"{x:,.{digits}f}"


def load(directory):
    records = []
    for line in (directory / "records.jsonl").read_text().splitlines():
        if line.strip():
            records.append(json.loads(line))
    return records


EXPECTED_TEXT = {
    "type-during-references": "let total = 1 + 2 + 3 + 4 + 5 + 6 + 7;",
    "type-during-format": "fn bench_typing() { let x = 1 + 2; }",
}


def squeeze(text):
    return "".join(text.split())


def kept_text(record):
    """Return whether the typed text was kept, ignoring whitespace a formatter changed."""
    kept = record.get("typed-text-present")
    tail = record.get("buffer-tail")
    expected = EXPECTED_TEXT.get(record.get("scene"))
    if kept is False and tail and expected and squeeze(expected) in squeeze(tail):
        return True
    return kept


def complete_rounds(records):
    """Return the records of the complete rounds, and the rounds left out.

    A round is complete when every client finished its session in it.  The
    time budget can end a run in the middle of a round.
    """
    sessions = collections.defaultdict(set)
    failed = set()
    for r in records:
        if r["type"] == "session":
            sessions[r["round"]].add(r["client"])
            if r["exit"] != 0:
                failed.add(r["round"])
    clients = set().union(*sessions.values()) if sessions else set()
    rounds = {r.get("round") for r in records}
    bad = {n for n in rounds if n in failed or sessions.get(n) != clients}
    return [r for r in records if r.get("round") not in bad], sorted(bad)


BASELINE_KEYS = ["Cpu", "Cores", "Emacs", "TargetRev", "NixpkgsRev", "HarnessHash", "KeyInput", "Display"]


def client_hashes(env):
    return dict(x.split("=") for x in env.get("ClientHashes", "").split())


def with_baseline(directory, records, baseline):
    """Add the records of the clients that only BASELINE measured.

    The conditions of the two runs must be the same; otherwise exit.  A run
    is valid to compare only with the clients whose files did not change.
    """
    run, base = (json.loads((d / "environment.json").read_text()) for d in (directory, baseline))
    differ = [f"{k}: {base.get(k)} (baseline) and {run.get(k)}" for k in BASELINE_KEYS if base.get(k) != run.get(k) or k not in run]
    if differ:
        sys.exit("The baseline was measured under other conditions: " + "; ".join(differ))
    measured = {r["client"] for r in records}
    base_records, _ = complete_rounds(load(baseline))
    clients = {r["client"] for r in base_records} - measured
    stale = [c for c in sorted(clients) if client_hashes(base).get(c) != client_hashes(run).get(c)]
    if stale:
        sys.exit("These baseline clients changed, measure them again: " + ", ".join(stale))
    added = [r for r in base_records if r["client"] in clients]
    return records + added, {"Baseline": baseline.name, "Clients": sorted(clients), "Date": base["Date"], "VowlsRev": base.get("VowlsRev")}


# The key that starts the slow request of a scene: f5, and M-? as Emacs prints it.
START_KEYS = {"type-during-format": "f5", "type-during-references": "134217791"}


def summarize(records):
    keys = collections.defaultdict(list)
    mismatches = collections.Counter()
    errors = collections.Counter()
    scene_ends = collections.defaultdict(list)
    operations = collections.defaultdict(list)
    sessions = collections.defaultdict(list)
    stalls = collections.defaultdict(list)
    popup_records = collections.defaultdict(list)
    features = {}
    started = set()
    for r in records:
        t = r["type"]
        group = (r.get("corfu"), r.get("client"))
        if t == "key":
            # In the scenes that type during a slow request, count the keys from
            # the command that starts it, not the moves before it.
            run = group + (r["round"], r["scene"])
            if r["scene"] in START_KEYS:
                if r["key"] == START_KEYS[r["scene"]]:
                    started.add(run)
                if run not in started:
                    continue
            keys[group + (r["scene"],)].append(r["latency"])
            if not r["match"]:
                mismatches[group + (r["scene"],)] += 1
            if r["error"]:
                errors[group + (r["scene"], r["command"])] += 1
        elif t == "scene-end":
            r["typed-text-present"] = kept_text(r)
            scene_ends[group + (r["scene"],)].append(r)
        elif t == "operation":
            operations[group + (r["name"],)].append(r)
        elif t == "session":
            sessions[r["client"]].append(r)
        elif t == "stall":
            stalls[group + (r["scene"],)].append(r)
        elif t == "popup":
            popup_records[group].append(r)
        elif t == "start":
            features[r["client"]] = r.get("features")
    return keys, mismatches, errors, scene_ends, operations, sessions, stalls, popup_records, features


def write_report(directory, records, used=None):
    keys, mismatches, errors, scene_ends, operations, sessions, stalls, popup_records, features = summarize(records)
    env = json.loads((directory / "environment.json").read_text())
    profiles = sorted({g[0] for g in keys})
    clients = [c for c in CLIENT_LABELS if c in sessions]
    out = ["# Benchmark report", ""]
    out.append(f"Emacs {env['Emacs']}, {env['Cpu']} ({env['Cores']} threads), target {env['Target']} at `{env['TargetRev'][:7]}`, "
               f"{len({r['round'] for r in records if r['type'] == 'session'})} rounds, display: {env['Display']}, key input: {env.get('KeyInput', 'unread')}, date {env['Date']}, vowls.el at `{env.get('VowlsRev', 'unknown')}`.")
    out.append("")
    if used:
        out.append(f"From the baseline `{used['Baseline']}` ({used['Date']}): {', '.join(CLIENT_LABELS[c] for c in used['Clients'])}. "
                   "The other clients were measured in this run.")
        out.append("")
    out.append("Load average (1 minute) at the start and the end of the sessions: "
               + ", ".join(f"{s['load'].split()[0]} to {s.get('load_end', '-').split()[0]} ({c}, round {s['round']})"
                           for c, ss in sessions.items() for s in ss) + ".")
    out.append("")
    failed = [(g, s) for g, ss in sessions.items() for s in ss if s["exit"] != 0]
    if failed:
        out.append("Sessions that did not finish: " + ", ".join(f"{g}/round {s['round']} (exit {s['exit']})" for g, s in failed))
        out.append("")
    for profile in profiles:
        out.append(f"## Corfu profile: {profile}")
        out.append("")
        out.append("Key latency in ms, from the scheduled time of a key until its command has finished and the frame is redisplayed.")
        out.append("")
        out.append("| scene | client | keys | p50 | p95 | p99 | max | stall max | GC ms | popups | keys lost | typed text kept | formatted | key mismatches |")
        out.append("|---|---|---|---|---|---|---|---|---|---|---|---|---|---|")
        for scene in SCENES:
            for client in clients:
                lat = keys.get((profile, client, scene), [])
                ends = scene_ends.get((profile, client, scene), [])
                if not lat and not ends:
                    continue
                stall = max((e["stall-max"] for e in ends), default=None)
                gcs = [e["gc-ms"] for e in ends if "gc-ms" in e]
                gc_ms = statistics.mean(gcs) if gcs else None
                popups = statistics.mean([e["popups"] for e in ends]) if ends else None
                lost = sum(e.get("keys-lost", 0) for e in ends)
                kept = [e.get("typed-text-present") for e in ends if e.get("typed-text-present") is not None]
                kept_cell = f"{sum(1 for k in kept if k)}/{len(kept)}" if kept else "-"
                formatted = [e.get("formatted") for e in ends if e.get("formatted") is not None]
                formatted_cell = f"{sum(1 for k in formatted if k)}/{len(formatted)}" if formatted else "-"
                out.append(f"| {scene} | {CLIENT_LABELS[client]} | {len(lat)} | {fmt(percentile(lat, .5))} | {fmt(percentile(lat, .95))} "
                           f"| {fmt(percentile(lat, .99))} | {fmt(max(lat) if lat else None)} | {fmt(stall)} | {fmt(gc_ms)} | {fmt(popups, 1)} "
                           f"| {lost} | {kept_cell} | {formatted_cell} | {mismatches.get((profile, client, scene), 0)} |")
        out.append("")
        out.append("Operations: time from the key until the results are shown, and the number of results (median over rounds).")
        out.append("")
        out.append("| operation | client | results | elapsed ms | rounds without results |")
        out.append("|---|---|---|---|---|")
        for name in ["definition", "references-local", "references-std"]:
            for client in clients:
                ops = operations.get((profile, client, name), [])
                if not ops:
                    continue
                done = [o for o in ops if o["count"] is not None]
                counts = sorted({o["count"] for o in done})
                elapsed = statistics.median([o["elapsed"] for o in done]) if done else None
                out.append(f"| {name} | {CLIENT_LABELS[client]} | {', '.join(map(str, counts)) or '-'} | {fmt(elapsed)} | {len(ops) - len(done)} |")
        out.append("")
        out.append("Main-thread stalls over 100 ms: how many, and the command that ran last before the most common ones.")
        out.append("")
        out.append("| scene | client | stalls over 100 ms | longest ms | most common last commands |")
        out.append("|---|---|---|---|---|")
        for scene in SCENES:
            for client in clients:
                long = [x for x in stalls.get((profile, client, scene), []) if x["ms"] > 100]
                if not long:
                    continue
                common = collections.Counter(x["command"] for x in long).most_common(3)
                out.append(f"| {scene} | {CLIENT_LABELS[client]} | {len(long)} | {fmt(max(x['ms'] for x in long))} "
                           f"| {', '.join(f'`{c}` ×{n}' for c, n in common)} |")
        out.append("")
        places = {c: popup_records.get((profile, c), []) for c in clients}
        if any(places.values()):
            out.append("Completion popups in the typing scene, per round: how many opened, at how many places "
                       "(the text of the line up to point), and the median time from the last key.")
            out.append("")
            out.append("| client | popups | places | median ms |")
            out.append("|---|---|---|---|")
            for c in clients:
                ps = [x for x in places[c] if x.get("scene") == "typing"]
                if not ps:
                    continue
                rounds = max(1, len({r["round"] for r in sessions[c]}))
                out.append(f"| {CLIENT_LABELS[c]} | {len(ps) / rounds:.1f} | "
                           f"{len({(x['round'], x['line'].strip()) for x in ps}) / rounds:.1f} | "
                           f"{fmt(statistics.median(x['ms'] for x in ps))} |")
            out.append("")
        errs = [(g, n) for g, n in errors.items() if g[0] == profile]
        if errs:
            out.append("Commands that signaled an error: " + ", ".join(f"{CLIENT_LABELS[g[1]]} {g[2]} `{g[3]}` ×{n}" for g, n in errs))
            out.append("")
        chart(directory / f"{profile}-p99.svg",
              f"Keys per second at the p99 latency (1000 / p99 ms, higher is better), corfu profile {profile}",
              [(f"{scene} / {CLIENT_LABELS[c]}", 1000 / max(1.0, percentile(keys.get((profile, c, scene), []), .99)))
               for scene in SCENES for c in clients if keys.get((profile, c, scene))])
        out.append(f"![Keys per second at the p99 latency, corfu profile {profile} (higher is better)]({profile}-p99.svg)")
        out.append("")
    out.append("## Client features")
    out.append("")
    for client, f in features.items():
        out.append(f"- {CLIENT_LABELS.get(client, client)}: `{json.dumps(f)}`")
    out.append("")
    (directory / "report.md").write_text("\n".join(out))


def esc(s):
    return s.replace("&", "&amp;").replace("<", "&lt;")


def chart(path, title, rows):
    rows = [(label, v) for label, v in rows if v is not None]
    if not rows:
        return
    label_w, bar_w = 420, 360
    vmax = max(v for _, v in rows) or 1
    body = [f'<text x="10" y="22" font-size="15" fill="{TEXT}">{esc(title)}</text>']
    y = 40
    for label, v in rows:
        w = max(2, bar_w * v / vmax)
        body.append(f'<text x="{label_w - 8}" y="{y + 15}" text-anchor="end" fill="{TEXT}">{esc(label)}</text>')
        body.append(f'<rect x="{label_w}" y="{y}" width="{w:.1f}" height="22" rx="4" fill="{BLUE}"/>')
        body.append(f'<text x="{label_w + w + 6:.1f}" y="{y + 15}" fill="{TEXT2}">{v:,.1f}</text>')
        y += 30
    width = label_w + bar_w + 90
    path.write_text(f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{y + 10}" viewBox="0 0 {width} {y + 10}" '
                    f'font-family="sans-serif" font-size="13">\n<rect width="{width}" height="{y + 10}" fill="{SURFACE}"/>\n'
                    + "\n".join(body) + "\n</svg>\n")


SUMMARY_CLIENTS = [("none", "#8a8984"), ("eglot", "#eb6834"), ("lsp-mode", "#1baf7a"), ("vowls", "#2a78d6")]
SUMMARY_SCENES = [("typing", "Typing with completion"),
                  ("type-during-references", "Typing while std references are searched"),
                  ("type-during-format", "Typing while a 3,093 line file is formatted"),
                  ("scroll", "Scrolling")]


def summary_chart(path, title, groups):
    """Write grouped horizontal bars: GROUPS is [(scene label, [(client, color, value, note)])]."""
    label_w, bar_w, row = 150, 430, 24
    values = [v for _, rows in groups for _, _, v, _ in rows if v]
    vmax = max(values) if values else 1
    body = [f'<text x="10" y="24" font-size="15" font-weight="600" fill="{TEXT}">{esc(title)}</text>']
    y = 44
    for scene, rows in groups:
        body.append(f'<text x="10" y="{y + 14}" font-size="13" font-weight="600" fill="{TEXT}">{esc(scene)}</text>')
        y += 22
        for client, color, v, note in rows:
            w = 0 if not v else max(2.0, bar_w * v / vmax)
            body.append(f'<text x="{label_w - 8}" y="{y + 15}" text-anchor="end" fill="{TEXT2}">{esc(CLIENT_LABELS[client])}</text>')
            if w:
                body.append(f'<rect x="{label_w}" y="{y + 2}" width="{w:.1f}" height="{row - 6}" rx="4" fill="{color}"/>')
            text = note or f"{v:,.1f}"
            body.append(f'<text x="{label_w + w + 6:.1f}" y="{y + 15}" fill="{TEXT}">{esc(text)}</text>')
            y += row
        y += 8
    width = label_w + bar_w + 140
    path.write_text(f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{y + 6}" viewBox="0 0 {width} {y + 6}" '
                    f'font-family="sans-serif" font-size="13">\n<rect width="{width}" height="{y + 6}" fill="{SURFACE}"/>\n'
                    + "\n".join(body) + "\n</svg>\n")


def write_summary(directory, records):
    """Write summary.md and summary-<profile>.svg: p99 of the main scenes for the main clients."""
    keys, mismatches, errors, scene_ends, operations, sessions, stalls, popup_records, features = summarize(records)
    profiles = sorted({g[0] for g in keys})
    out = ["Key latency p99 in ms (lower is better), main-thread stall max in ms, and what each client did.", ""]
    for profile in profiles:
        out.append(f"corfu profile `{profile}`:")
        out.append("")
        out.append("| scene | " + " | ".join(CLIENT_LABELS[c] for c, _ in SUMMARY_CLIENTS) + " |")
        out.append("|---|" + "---|" * len(SUMMARY_CLIENTS))
        groups = []
        for scene, label in SUMMARY_SCENES:
            cells, rows = [], []
            for client, color in SUMMARY_CLIENTS:
                lat = keys.get((profile, client, scene), [])
                ends = scene_ends.get((profile, client, scene), [])
                if not lat and not ends:
                    cells.append("-")
                    continue
                p99 = percentile(lat, .99)
                stall = max((e["stall-max"] for e in ends), default=0)
                lost = sum(e.get("keys-lost", 0) for e in ends)
                kept = [e.get("typed-text-present") for e in ends if e.get("typed-text-present") is not None]
                fmtd = [e.get("formatted") for e in ends if e.get("formatted") is not None]
                notes = []
                if lost:
                    notes.append(f"{lost} keys lost")
                if kept and not all(kept):
                    notes.append(f"typed text kept {sum(1 for k in kept if k)}/{len(kept)}")
                if scene == "type-during-format" and fmtd and client != "none":
                    notes.append(f"formatted {sum(1 for k in fmtd if k)}/{len(fmtd)}")
                if scene == "type-during-references" and client != "none":
                    ops = operations.get((profile, client, "references-std"), [])
                    counts = sorted({o["count"] for o in ops if o["count"] is not None})
                    notes.append("results " + (", ".join(map(str, counts)) or "none"))
                cells.append(f"{fmt(p99)} (stall {fmt(stall)})" + (f"; {'; '.join(notes)}" if notes else ""))
                bad = lost or (kept and not all(kept))
                rows.append((client, color, None if bad or not p99 else 1000 / max(1.0, p99),
                             "no result: keys lost" if bad else None))
            out.append(f"| {scene} | " + " | ".join(cells) + " |")
            groups.append((label, rows))
        out.append("")
        summary_chart(directory / f"summary-{profile}.svg",
                      f"Keys per second at the p99 latency, corfu {profile} (higher is better)", groups)
        out.append(f"![Keys per second at the p99 latency, corfu {profile} (higher is better)](summary-{profile}.svg)")
        out.append("")
    (directory / "summary.md").write_text("\n".join(out))


if __name__ == "__main__":
    directory = pathlib.Path(sys.argv[1])
    baseline = pathlib.Path(sys.argv[2]) if len(sys.argv) > 2 else None
    records, dropped = complete_rounds(load(directory))
    used = None
    if baseline:
        records, used = with_baseline(directory, records, baseline)
    write_report(directory, records, used)
    write_summary(directory, records)
    if dropped:
        print(json.dumps({"IncompleteRoundsLeftOut": dropped}))
    print(json.dumps({"Report": str(directory / "report.md")}))
