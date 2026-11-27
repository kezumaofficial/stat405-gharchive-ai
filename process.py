"""Local re-implementation of getDay.sh (same filter, regex and output keys).

Streams each GH Archive hour straight from the web into memory (nothing saved to disk),
counts it, and writes hours/DATE-H.json. Then builds day_DATE.csv files and all.csv
in the exact "date,key,count" format the Slurm pipeline produces.

usage: python process.py [workers] [YYYY-MM-DD ...]   (default: all 72 days, 20 workers)
"""
import gzip, io, json, os, re, sys, time, urllib.request
from collections import Counter
from concurrent.futures import ProcessPoolExecutor, as_completed
import orjson

BASE = "https://data.gharchive.org"
OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "data")
HOURS_DIR = os.path.join(OUT, "hours")
AI = re.compile(r"copilot|chatgpt|gpt-?4|openai|\bclaude\b|codeium|cursor\.sh", re.I)
TOOLS = [("ai_copilot", re.compile(r"copilot", re.I)),
         ("ai_openai", re.compile(r"chatgpt|gpt-?4|openai", re.I)),
         ("ai_claude", re.compile(r"\bclaude\b", re.I)),
         ("ai_other", re.compile(r"codeium|cursor\.sh", re.I))]
BOTLIKE = re.compile(r"bot$", re.I)
DAYS = [f"{y}-{m:02d}-15" for y in range(2019, 2025) for m in range(1, 13)]


def jq_alt(*vals):
    """jq's a // b: first value that is not null/false."""
    for v in vals:
        if v is not None and v is not False:
            return v
    return vals[-1]


def count_hour(day, h):
    url = f"{BASE}/{day}-{h}.json.gz"
    c = Counter()
    bad = 0
    t0 = time.time()
    req = urllib.request.Request(url, headers={"User-Agent": "stat405-course-project"})
    with urllib.request.urlopen(req, timeout=120) as resp:
        for line in io.BufferedReader(gzip.GzipFile(fileobj=resp), 1 << 20):
            try:
                e = orjson.loads(line)
            except orjson.JSONDecodeError:
                bad += 1
                continue
            login = (e.get("actor") or {}).get("login")
            if not isinstance(login, str):
                bad += 1
                continue
            if login.endswith("[bot]"):
                c["bot_events"] += 1
                continue
            p = e.get("payload") or {}
            c[f'{e.get("type")}:{jq_alt(p.get("action"), p.get("ref_type"), "-")}'] += 1
            commits = jq_alt(p.get("commits"), [])
            c["commits"] += len(commits)
            msgs = [jq_alt(x.get("message"), "") if isinstance(x, dict) else "" for x in commits]
            hits = [m for m in msgs if isinstance(m, str) and AI.search(m)]
            c["ai_commits"] += len(hits)
            for key, rx in TOOLS:
                c[key] += sum(1 for m in hits if rx.search(m))
            if BOTLIKE.search(login):
                c["botlike_events"] += 1
    return {"day": day, "hour": h, "counts": dict(c), "bad_lines": bad,
            "bytes": int(resp.headers.get("Content-Length") or 0), "seconds": round(time.time() - t0, 1)}


def job(day, h):
    """Try up to 3 times; a 404 (hour missing from the archive) is not retried."""
    path = os.path.join(HOURS_DIR, f"{day}-{h}.json")
    if os.path.exists(path):
        return "cached", day, h
    err = None
    for attempt in range(3):
        try:
            r = count_hour(day, h)
            r["attempts"] = attempt + 1
            with open(path + ".tmp", "wb") as f:
                f.write(orjson.dumps(r))
            os.replace(path + ".tmp", path)
            return "ok", day, h
        except urllib.error.HTTPError as ex:
            err = f"HTTP {ex.code}"
            if ex.code == 404:
                break
        except Exception as ex:          # network drop, truncated gzip, timeout
            err = f"{type(ex).__name__}: {ex}"
        time.sleep(5 * (attempt + 1))
    return f"FAILED ({err})", day, h


def build_csvs(days):
    rows = []
    for day in days:
        tot = Counter()
        hours = 0
        for h in range(24):
            p = os.path.join(HOURS_DIR, f"{day}-{h}.json")
            if os.path.exists(p):
                tot.update(orjson.loads(open(p, "rb").read())["counts"])
                hours += 1
        fixed = ["commits", "ai_commits", "ai_copilot", "ai_openai", "ai_claude", "ai_other",
                 "bot_events", "botlike_events"]
        lines = [f"{day},{k},{v}" for k, v in sorted(tot.items()) if k not in fixed]
        lines += [f"{day},{k},{tot.get(k, 0)}" for k in fixed] + [f"{day},hours,{hours}"]
        with open(os.path.join(OUT, f"day_{day}.csv"), "w", newline="\n") as f:
            f.write("\n".join(lines) + "\n")
        rows += lines
    with open(os.path.join(OUT, "all.csv"), "w", newline="\n") as f:
        f.write("date,key,count\n" + "\n".join(rows) + "\n")


if __name__ == "__main__":
    workers = int(sys.argv[1]) if len(sys.argv) > 1 else 20
    days = sys.argv[2:] or DAYS
    os.makedirs(HOURS_DIR, exist_ok=True)
    tasks = [(d, h) for d in days for h in range(24)]
    t0 = time.time()
    done = 0
    with ProcessPoolExecutor(workers) as ex:
        futs = [ex.submit(job, d, h) for d, h in tasks]
        for f in as_completed(futs):
            status, d, h = f.result()
            done += 1
            if status != "cached":
                print(f"[{done}/{len(tasks)} {time.time() - t0:7.0f}s] {d} h{h:02d} {status}", flush=True)
    build_csvs(DAYS if len(days) == len(DAYS) else days)
    print(f"finished {len(tasks)} hours in {time.time() - t0:.0f}s", flush=True)
