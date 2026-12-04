#!/usr/bin/env python3
"""Spike (result compaction, not for main): the offline readout over the JSON that
`scripts/eval compact` writes to .local/eval/compact/. No model call; reads Jev's and the
flash model's recorded answers where the dump holds them.

  python3 -I scripts/spike-compaction.py <dump.json>...

Arms, over every result of 500 estimated tokens or more of a read-only tool or `run`:
  R  a result repeating an earlier one (same tool and arguments; for read the same path and a
     range inside the earlier one) with no edit or write to that path (any file, for a
     non-read tool) between them: replaced by "unchanged since call N".
  Rp R, and a read's lines an earlier unchanged read of the file already shows, cut to a marker.
  P  head 40 lines, tail 20, one gap marker.
  J  Jev's chunks kept at probability >= t, and always the chunks holding the call's search
     pattern or a name the call gave, and the first line.
  F  the flash model's ranges (only the sampled results).
  O  the ceiling of J: exactly the chunks holding a line later output points at (hindsight).
  A  the plain rule alone: the chunks J always keeps (pattern, named symbols, first line).
  A+P  A and P together.
"""
import json
import re
import sys
from collections import defaultdict

JEV_USD_PER_M = 0.042
MARKER = 20  # provider tokens a gap marker or a repeat stub costs
THRESHOLDS = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9]


def load(path):
    d = json.load(open(path))
    calls = d["calls"]
    est = sum(c["estimate"] for c in calls)
    d["scale"] = sum(c["input"] for c in calls) / est if est else 1.0
    sizes = [c["messages"] for c in calls]
    # the call whose reply is assistant message j: its request held j messages
    d["callOfReply"] = {s: k for k, s in enumerate(sizes)}
    for r in d["results"]:
        r["firstCall"] = next((k for k, s in enumerate(sizes) if s > r["msg"]), len(calls))
        r["tokens"] = r["estimate"] * d["scale"]
        r["chars"] = sum(len(l) + 1 for l in r["lines"])
    return d


SCOPE = __import__("os").environ.get("SCOPE", "all")  # all | readonly | run


def in_scope(r):
    if r["error"]:
        return False
    if SCOPE == "readonly":
        return r["readOnly"]
    if SCOPE == "run":
        return r["tool"] == "run"
    return r["readOnly"] or r["tool"] == "run"


def call_of(d, j):
    if j in d["callOfReply"]:
        return d["callOfReply"][j]
    if j >= d["replyMsg"]:
        return len(d["calls"]) - 1
    return max((k for s, k in d["callOfReply"].items() if s <= j), default=0)


def path_of(args):
    return args.get("path") if isinstance(args, dict) else None


def rng(args):
    off = args.get("offset", 1)
    lim = args.get("limit")
    return off, (off + lim if lim else float("inf"))


def repeats(d):
    """For each result index repeating an earlier result, the earlier one's first call."""
    writes = [
        (v["msg"], path_of(v["args"]))
        for v in d["invocations"]
        if v["tool"] in ("edit", "write") or (v["tool"] == "run" and v["args"].get("program") != "git")
    ]
    out = {}
    res = d["results"]
    for a, r in enumerate(res):
        if not in_scope(r) or r["tool"] == "run":
            continue
        for e in res[:a]:
            if e["tool"] != r["tool"] or e["error"]:
                continue
            if r["tool"] == "read":
                if path_of(e["args"]) != path_of(r["args"]):
                    continue
                # the lines each shows, by their numbers: a read without a limit may be cut short
                if not numbered(r) or not numbered(r) <= numbered(e):
                    continue
                touched = any(
                    e["msg"] < m < r["msg"] and (p == path_of(r["args"]) or p is None)
                    for m, p in writes
                )
            else:
                if e["args"] != r["args"]:
                    continue
                touched = any(e["msg"] < m < r["msg"] for m, _ in writes)
            if not touched:
                out[a] = e["firstCall"]
                break
    return out


NUMBERED = re.compile(r"^\s*(\d+)\t")


def numbered(r):
    return {int(m.group(1)) for l in r["lines"] if (m := NUMBERED.match(l))}


def overlaps(d):
    """For each read, the indices of its lines an earlier read of the same file, with no edit
    or write to it between them, already shows (so still in the window, unchanged)."""
    writes = [
        (v["msg"], path_of(v["args"]))
        for v in d["invocations"]
        if v["tool"] in ("edit", "write") or (v["tool"] == "run" and v["args"].get("program") != "git")
    ]
    out = {}
    res = d["results"]
    for a, r in enumerate(res):
        if r["tool"] != "read" or not in_scope(r):
            continue
        shown = set()
        for e in res[:a]:
            if e["tool"] == "read" and not e["error"] and path_of(e["args"]) == path_of(r["args"]):
                if not any(e["msg"] < m < r["msg"] and p in (path_of(r["args"]), None) for m, p in writes):
                    shown |= numbered(e)
        dup = {k for k, l in enumerate(r["lines"]) if (m := NUMBERED.match(l)) and int(m.group(1)) in shown}
        if dup:
            out[a] = dup
    return out


def named(r):
    """Literal strings the call gave that a kept line may hold: its pattern's literal runs,
    its symbols' last segments, a path's last segment."""
    a = r["args"] if isinstance(r["args"], dict) else {}
    out = set()
    for k in ("pattern", "query"):
        if isinstance(a.get(k), str):
            out |= {w for w in re.split(r"[^A-Za-z0-9_]+", a[k]) if len(w) >= 4}
    for s in a.get("symbols", []) or []:
        out.add(s.split(".")[-1])
    for s in a.get("body", []) or []:
        out.add(s)
    return {w for w in out if len(w) >= 3}


def always(r):
    words = named(r)
    keep = {0}
    for c_i, c in enumerate(r["chunks"]):
        text = "\n".join(r["lines"][c["from"]:c["until"]])
        if any(w in text for w in words):
            keep |= set(range(c["from"], c["until"]))
    return keep


def kept_preview(r):
    n = len(r["lines"])
    return set(range(min(40, n))) | set(range(max(0, n - 20), n))


def kept_oracle(r):
    """The ceiling of chunk-level compaction: exactly the chunks holding a pointed line."""
    hit = {k for k, _ in r["pointed"]}
    keep = {0}
    for c in r["chunks"]:
        if any(c["from"] <= k < c["until"] for k in hit):
            keep |= set(range(c["from"], c["until"]))
    return keep


def kept_blocks(r, size):
    hit = {k // size for k, _ in r["pointed"]}
    return {0} | {k for k in range(len(r["lines"])) if k // size in hit}


def kept_jev(r, t):
    if "jev" not in r:
        return None
    keep = always(r)
    for p, c in zip(r["jev"]["probabilities"], r["chunks"]):
        if p >= t:
            keep |= set(range(c["from"], c["until"]))
    return keep


def kept_flash(r):
    if "flash" not in r:
        return None
    keep = set()
    for a, b in re.findall(r"(\d+)\s*-\s*(\d+)", r["flash"]["reply"]):
        keep |= set(range(int(a) - 1, int(b)))
    for a in re.findall(r"(?<![\d-])(\d+)(?![\d-])", r["flash"]["reply"]):
        keep.add(int(a) - 1)
    return keep & set(range(len(r["lines"])))


def gaps(keep, n):
    g, inside = 0, False
    for k in range(n):
        if k not in keep and not inside:
            g += 1
        inside = k not in keep
    return g


class Tally:
    def __init__(self):
        self.result_tokens = 0.0
        self.removed = 0.0
        self.saved_tokens = 0.0
        self.saved_cost = 0.0
        self.pointed = 0
        self.hit = 0
        self.miss_tokens = 0.0
        self.miss_cost = 0.0
        self.miss_rounds = 0
        self.miss_lines_cost = 0.0
        self.own_cost = 0.0
        self.ms = []


def account(d, r, keep, tally, stub=False, safe=frozenset()):
    calls = d["calls"]
    n = len(r["lines"])
    tally.result_tokens += r["tokens"]
    if stub:
        removed = max(0.0, r["tokens"] - MARKER)
        missed = []
    else:
        kept_chars = sum(len(r["lines"][k]) + 1 for k in keep)
        removed = max(0.0, r["tokens"] * (1 - kept_chars / r["chars"]) - MARKER * gaps(keep, n))
        missed = [(k, j) for k, j in r["pointed"] if k not in keep and k not in safe]
    tally.removed += removed
    tally.pointed += len(r["pointed"])
    tally.hit += len(r["pointed"]) - len(missed)
    for k, c in enumerate(calls[r["firstCall"]:], start=r["firstCall"]):
        tally.saved_tokens += removed
        rate = c["write"] if k == r["firstCall"] else c["read"]
        tally.saved_cost += removed * rate / 1e6
    # Realistic: the coder re-reads once, at the first call that needs a missed line: one extra
    # round at that call's window, and from then on the gaps holding missed lines ride again.
    # Pessimistic: one extra round per distinct later call pointing at a missed line.
    if missed:
        lines_tok = r["tokens"] / max(1, r["chars"])
        restored_chars = 0
        k = 0
        missed_set = {m for m, _ in missed}
        while k < n:
            if k in keep:
                k += 1
                continue
            g = k
            while g < n and g not in keep:
                g += 1
            if any(m in missed_set for m in range(k, g)):
                restored_chars += sum(len(r["lines"][x]) + 1 for x in range(k, g))
            k = g
        restored = restored_chars * lines_tok
        first = min(call_of(d, j) for _, j in missed)
        c = calls[first]
        tally.miss_rounds += 1
        tally.miss_tokens += c["input"] + restored * (len(calls) - first)
        tally.miss_cost += (c["cacheRead"] * c["read"] + (c["input"] - c["cacheRead"]) * c["write"]) / 1e6
        tally.miss_cost += restored * c["write"] / 1e6
        tally.miss_cost += sum(restored * x["read"] / 1e6 for x in calls[first + 1:])
    for j in sorted({j for _, j in missed}):
        c = calls[call_of(d, j)]
        tally.miss_lines_cost += (c["cacheRead"] * c["read"] + (c["input"] - c["cacheRead"]) * c["write"]) / 1e6


def turn_input(d):
    tokens = sum(c["input"] for c in d["calls"])
    cost = sum(
        (c["cacheRead"] * c["read"] + (c["input"] - c["cacheRead"]) * c["write"]) / 1e6
        for c in d["calls"]
    )
    return tokens, cost


def arms(d):
    rep = repeats(d)
    ov = overlaps(d)
    out = defaultdict(Tally)
    for a, r in enumerate(d["results"]):
        if not in_scope(r):
            continue
        if a in rep:
            account(d, r, None, out["R"], stub=True)
        else:
            account(d, r, set(range(len(r["lines"]))), out["R"])
        if a in rep:
            account(d, r, None, out["Rp (R + overlap)"], stub=True)
        else:
            dup = ov.get(a, set())
            account(d, r, set(range(len(r["lines"]))) - dup, out["Rp (R + overlap)"], safe=dup)
        account(d, r, kept_preview(r), out["P"])
        account(d, r, kept_oracle(r), out["O (oracle chunks)"])
        for size in (10, 20):
            account(d, r, kept_blocks(r, size), out[f"O{size} (oracle {size}-line)"])
        account(d, r, always(r), out["A (named chunks)"])
        account(d, r, always(r) | kept_preview(r), out["A+P"])
        for t in THRESHOLDS:
            k = kept_jev(r, t)
            if k is not None:
                account(d, r, k, out[f"J@{t}"])
                out[f"J@{t}"].own_cost += r["jev"]["input"] * JEV_USD_PER_M / 1e6
                out[f"J@{t}"].ms.append(r["jev"]["ms"])
                if a in rep:
                    account(d, r, None, out[f"R+J@{t}"], stub=True)
                else:
                    account(d, r, k, out[f"R+J@{t}"])
                out[f"R+J@{t}"].own_cost += r["jev"]["input"] * JEV_USD_PER_M / 1e6
        f = kept_flash(r)
        if f is not None:
            account(d, r, f, out["F"])
            out["F"].own_cost += r["flash"]["cost"] or 0
            out["F"].ms.append(r["flash"]["ms"])
            k = kept_jev(r, 0.3)
            if k is not None:
                account(d, r, k, out["J@0.3 on F's sample"])
            account(d, r, kept_preview(r), out["P on F's sample"])
    return out


def row(name, t, tin, tcost):
    rec = t.hit / t.pointed if t.pointed else float("nan")
    share_kept = 1 - t.removed / t.result_tokens if t.result_tokens else float("nan")
    net_tokens = t.saved_tokens - t.miss_tokens
    net_cost = t.saved_cost - t.miss_cost - t.own_cost
    ms = sorted(t.ms)
    lat = f"{ms[len(ms) // 2] / 1000:.1f}s/{ms[-1] / 1000:.1f}s" if ms else ""
    return (
        f"{name:22} kept {share_kept:6.1%}  recall {rec:6.1%} ({t.hit}/{t.pointed})  "
        f"saved {t.saved_tokens / tin:6.1%} in / {t.saved_cost / tcost:6.1%} $  "
        f"misses {t.miss_rounds:3} rounds {t.miss_tokens / tin:6.1%} in  "
        f"own {t.own_cost * 100:5.2f}¢  net {net_tokens / tin:6.1%} in / {net_cost / tcost:6.1%} $  "
        f"(pessimistic net {(t.saved_cost - t.miss_lines_cost - t.own_cost) / tcost:6.1%} $) {lat}"
    )


def main(paths):
    pooled = defaultdict(Tally)
    ptin = ptcost = 0.0
    for p in paths:
        d = load(p)
        tin, tcost = turn_input(d)
        ptin += tin
        ptcost += tcost
        scope = [r for r in d["results"] if in_scope(r)]
        print(
            f"\n== {d['workflow']}: {len(d['calls'])} calls, input {tin / 1e6:.2f}M tokens, "
            f"input cost {tcost * 100:.2f}¢; {len(scope)} results in scope, "
            f"{sum(r['tokens'] for r in scope) / 1e3:.0f}k tokens, "
            f"carried {sum(r['tokens'] * (len(d['calls']) - r['firstCall']) for r in scope) / tin:.1%} of input"
        )
        for name, t in arms(d).items():
            print(row(name, t, tin, tcost))
            pt = pooled[name]
            for k, v in vars(t).items():
                setattr(pt, k, getattr(pt, k) + v)
    print(f"\n== pooled: input {ptin / 1e6:.2f}M tokens, input cost {ptcost * 100:.2f}¢")
    for name, t in pooled.items():
        print(row(name, t, ptin, ptcost))



def table(paths):
    """One line a turn: net % of input tokens (and of input cost) for each free arm."""
    names = ["R", "Rp (R + overlap)", "P", "A+P", "O (oracle chunks)", "O20 (oracle 20-line)", "O10 (oracle 10-line)"]
    print("turn | model | calls | input | carried | " + " | ".join(n.split(" ")[0] for n in names))
    for p in paths:
        d = load(p)
        tin, tcost = turn_input(d)
        scope = [r for r in d["results"] if in_scope(r)]
        carried = sum(r["tokens"] * (len(d["calls"]) - r["firstCall"]) for r in scope) / tin
        a = arms(d)
        cells = []
        for n in names:
            t = a[n]
            cells.append(f"{(t.saved_tokens - t.miss_tokens) / tin:+.1%}")
        model = d["rates"].split("to ")[-1].split("'")[0] if "fitted" in d["rates"] else d["rates"][:30]
        print(f"{d['workflow'][:8]}{d['workflow'][-2:]} | {model} | {len(d['calls'])} | {tin / 1e6:.2f}M | {carried:.0%} | " + " | ".join(cells))


if __name__ == "__main__":
    (table if __import__("os").environ.get("TABLE") else main)(sys.argv[1:])
