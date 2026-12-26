"""The X robot for @bdgroves: a short calendar of clips, posted on the minute through X's official API.

  python social/x-run/robot.py plan              show the calendar and check every post (no network, no keys)
  python social/x-run/robot.py go                post whatever is approved and due; waits for the exact minute if it's early
  python social/x-run/robot.py report            read my own recent posts and write the timing report
  python social/x-run/robot.py test ID           hand one clip to X and check it plays there, without posting anything

House rules, built in:
  * Nothing goes out unless its line in queue.yml says `approved: true`, and `paused` is false.
  * One post a day at most, and at least `min_hours_between` apart.
  * No @mentions. X doesn't allow automated posts to mention people who haven't asked. Tag people by hand.
  * Two hashtags at most, and none that could be trending: X doesn't allow automated posts about trending topics.
  * The link goes in a reply under the clip, never in the clip's own post.
  * More than `late_limit_minutes` late means skip and shout, never post at a random hour.
  * state.json remembers each step, and the robot also looks at the account before posting, so nothing goes out twice.
  * Only the official API. X can suspend accounts for scripting its website.

Clips wait on the side branch "x-run-clips", so main stays small. Delete that branch when the run is over.
Keys come from the repo's secrets (X_API_KEY, X_API_SECRET, X_ACCESS_TOKEN, X_ACCESS_SECRET).
"""
from __future__ import annotations

import html
import json
import os
import re
import statistics as st
import subprocess
import sys
import time
from datetime import datetime, timedelta, timezone
from pathlib import Path
from zoneinfo import ZoneInfo

import yaml

HERE = Path(__file__).resolve().parent
PT = ZoneInfo("America/Los_Angeles")
API = "https://api.x.com/2"
STATE = HERE / "state.json"
CLIPS = HERE / "clips"          # downloaded when needed, never committed here
REPO, BRANCH = "bdgroves/30DayMapChallenge", "x-run-clips"
LIMIT = 280


# ------------------------------------------------------------ the calendar

def load():
    q = yaml.safe_load((HERE / "queue.yml").read_text(encoding="utf-8"))
    for p in q["posts"]:
        p["at"] = datetime.strptime(str(p["when"]), "%Y-%m-%d %H:%M").replace(tzinfo=PT)
    return q, sorted(q["posts"], key=lambda p: p["at"])


def state():
    return json.loads(STATE.read_text(encoding="utf-8")) if STATE.exists() else {}


def save(s):
    STATE.write_text(json.dumps(s, indent=1, sort_keys=True) + "\n", encoding="utf-8")


def length(t: str) -> int:
    """X's own count: a link is 23, emoji and wide letters are 2."""
    t = re.sub(r"https?://\S+", "x" * 23, t)
    return sum(1 if ord(c) < 0x1100 or 0x2000 <= ord(c) <= 0x200D or 0x2010 <= ord(c) <= 0x201F or 0x2032 <= ord(c) <= 0x2037 else 2 for c in t)


def waiting_clips():
    """Names of the clips on the side branch, or None if we can't look."""
    r = subprocess.run(["gh", "api", f"repos/{REPO}/contents?ref={BRANCH}", "--jq", ".[].name"], capture_output=True, text=True)
    return set(r.stdout.split()) if r.returncode == 0 else None


def fetch(name: str) -> Path:
    import requests
    CLIPS.mkdir(exist_ok=True)
    f = CLIPS / name
    if not f.exists():
        for wait in (0, 20, 60, 120, 240):                          # GitHub can take a few minutes to serve a new file
            time.sleep(wait)
            r = requests.get(f"https://raw.githubusercontent.com/{REPO}/{BRANCH}/{name}", timeout=300)
            if r.ok:
                break
        r.raise_for_status()
        f.write_bytes(r.content)
    return f


def problems(p, waiting=None) -> list[str]:
    out = []
    text, reply = p.get("text", "").strip(), p.get("reply", "").strip()
    if not text:
        out.append("no text")
    if length(text) > LIMIT:
        out.append(f"text is {length(text)} long, the limit is {LIMIT}")
    if length(reply) > LIMIT:
        out.append(f"reply is {length(reply)} long, the limit is {LIMIT}")
    if re.search(r"(^|\s)@\w", text + "\n" + reply):
        out.append("has an @mention; tag people by hand")
    if len(re.findall(r"#\w", text)) > 2:
        out.append("more than two hashtags")
    if re.search(r"https?://|brooksgroves\.com", text):
        out.append("the link belongs in the reply")
    if not p.get("clip"):
        out.append("no clip")
    elif waiting is not None and p["clip"] not in waiting:
        out.append(f"clip not on the side branch: {p['clip']}")
    if not p.get("alt", "").strip():
        out.append("no alt text")
    elif len(p["alt"]) > 1000:
        out.append("alt text is over 1,000 characters")
    return out


def plan() -> int:
    q, posts = load()
    s, prev, bad, waiting = state(), None, 0, waiting_clips()
    if waiting is None:
        print("(can't see the side branch from here, so clips aren't checked)")
    print("PAUSED" if q.get("paused") else "Running", "·", len(posts), "posts\n")
    for p in posts:
        pr = problems(p, waiting)
        if prev and (p["at"] - prev).total_seconds() < q["min_hours_between"] * 3600:
            pr.append(f"less than {q['min_hours_between']} hours after the one before")
        prev = p["at"]
        done = s.get(p["id"], {}).get("post")
        flag = "POSTED" if done else ("ready" if not pr else "needs work") + (", approved" if p.get("approved") else ", waiting for your OK")
        print(f"{p['at']:%a %b %d, %I:%M %p} · {p['id']} · {flag} · {length(p.get('text', ''))}/{LIMIT}, reply {length(p.get('reply', ''))}")
        for x in pr:
            print("   !", x)
        bad += bool(pr and p.get("approved") and not done)
    return 1 if bad else 0


# ------------------------------------------------------------ X

def auth():
    from requests_oauthlib import OAuth1
    return OAuth1(*(os.environ[k] for k in ("X_API_KEY", "X_API_SECRET", "X_ACCESS_TOKEN", "X_ACCESS_SECRET")))


def call(method, path, ok=(200, 201, 202, 204), **kw):
    import requests
    r = requests.request(method, path if path.startswith("http") else API + path, auth=auth(), timeout=kw.pop("timeout", 90), **kw)
    if r.status_code not in ok:
        raise RuntimeError(f"{method} {path.split('?')[0]} said {r.status_code}: {' '.join(r.text.split())[:300]}")
    return r.json() if r.text.strip() else {}


def me():
    return call("GET", "/users/me", params={"user.fields": "public_metrics"})["data"]


def upload(path: Path, alt: str) -> str:
    data = path.read_bytes()
    mid = call("POST", "/media/upload/initialize", json={"media_type": "video/mp4", "total_bytes": len(data), "media_category": "tweet_video"})["data"]["id"]
    step = 4 * 1024 * 1024
    for i in range(0, len(data), step):
        call("POST", f"/media/upload/{mid}/append", files={"media": ("clip.mp4", data[i:i + step], "application/octet-stream")},
             data={"segment_index": str(i // step)}, timeout=300)
    info = call("POST", f"/media/upload/{mid}/finalize", timeout=180).get("data", {}).get("processing_info")
    for _ in range(120):
        if not info or info.get("state") not in ("pending", "in_progress"):
            break
        time.sleep(max(3, info.get("check_after_secs", 5)))
        info = call("GET", "/media/upload", params={"command": "STATUS", "media_id": mid}).get("data", {}).get("processing_info")
    if info and info.get("state") != "succeeded":
        raise RuntimeError(f"X couldn't process the clip: {info}")
    try:
        call("POST", "/media/metadata", json={"id": mid, "metadata": {"alt_text": {"text": alt[:1000]}}})
    except Exception as e:  # noqa: BLE001
        print("  alt text not set:", e)
    return mid


def already_there(uid: str, text: str) -> str | None:
    """Was this very post made in the last day, by the robot or by hand?"""
    since = (datetime.now(timezone.utc) - timedelta(hours=24)).strftime("%Y-%m-%dT%H:%M:%SZ")
    got = call("GET", f"/users/{uid}/tweets", params={"max_results": 5, "start_time": since, "exclude": "retweets,replies"}).get("data", [])
    key = lambda t: re.sub(r"\W+", "", re.sub(r"https?://\S+", "", html.unescape(t)))[:60]
    return next((t["id"] for t in got if key(t["text"]) == key(text)), None)


def go() -> int:
    q, posts = load()
    s, now = state(), datetime.now(PT)
    if q.get("paused"):
        print("The run is paused. Nothing to do.")
        return 0
    # finish a reply that didn't make it, before anything new
    for p in posts:
        d = s.get(p["id"], {})
        if d.get("post") and p.get("reply") and not d.get("reply") and (now - p["at"]).total_seconds() < 6 * 3600:
            return send_reply(p, s)
    due = [p for p in posts if p.get("approved") and not s.get(p["id"], {}).get("post") and p["at"] - now < timedelta(minutes=q["wait_minutes"])]
    due = [p for p in due if now - p["at"] < timedelta(days=2) and s.get(p["id"], {}).get("missed") != str(p["when"])]
    if not due:
        nxt = next((p for p in posts if p["at"] > now and not s.get(p["id"], {}).get("post")), None)
        print("Nothing due." + (f" Next: {nxt['id']}, {nxt['at']:%a %b %d %I:%M %p}, {'approved' if nxt.get('approved') else 'waiting for an OK'}." if nxt else ""))
        return 0
    p = due[0]
    if now - p["at"] > timedelta(minutes=q["late_limit_minutes"]):
        print(f"::error title={p['id']} missed its time::It was due {p['at']:%a %I:%M %p} and it's {now:%a %I:%M %p}. Not posting late; give it a new time in queue.yml.")
        s[p["id"]] = {"missed": str(p["when"])}                     # say it once, not every hour
        save(s)
        return 1
    pr = problems(p, waiting_clips() or set())
    if pr:
        print(f"::error title={p['id']} isn't ready::" + "; ".join(pr))
        return 1
    last = max((datetime.fromisoformat(v["at"]) for v in s.values() if v.get("at")), default=None)
    if last and p["at"] - last < timedelta(hours=q["min_hours_between"]):
        print(f"::error title={p['id']} is too soon::The last one went out {last:%a %b %d %I:%M %p}.")
        return 1
    who = me()
    if who["username"].lower() != q["account"].lower():
        print(f"::error title=Wrong account::These keys belong to @{who['username']}.")
        return 1
    seen = already_there(who["id"], p["text"])
    if seen:
        print("Already posted by hand; noting it.")
        s[p["id"]] = {"post": seen, "at": now.isoformat(timespec="seconds"), "by": "hand"}
        save(s)
        return 0
    mid = upload(fetch(p["clip"]), p["alt"])               # early, so the clip is ready when the minute comes
    wait = (p["at"] - datetime.now(PT)).total_seconds()
    if wait > 0:
        print(f"Clip uploaded. Waiting {wait / 60:.0f} minutes for {p['at']:%I:%M %p}.", flush=True)
        time.sleep(wait)
        fresh = latest(p["id"])                                    # you may have changed your mind while we waited
        if not fresh:
            print("It was paused, moved or un-approved while waiting. Not posting.")
            return 0
        if fresh["clip"] != p["clip"] or fresh["alt"] != p["alt"]:
            mid = upload(fetch(fresh["clip"]), fresh["alt"])
        p = fresh
    pid = call("POST", "/tweets", json={"text": p["text"].strip(), "media": {"media_ids": [mid]}})["data"]["id"]
    s[p["id"]] = {"post": pid, "at": datetime.now(PT).isoformat(timespec="seconds"), "by": "robot", "followers": who["public_metrics"]["followers_count"]}
    save(s)
    print(f"::notice title={p['id']} is live::https://x.com/{q['account']}/status/{pid}", flush=True)
    if p.get("reply"):
        time.sleep(q.get("reply_after_seconds", 45))
        return send_reply(p, s)
    return 0


def latest(pid):
    """The calendar as it is on GitHub right now. None if this post shouldn't go out any more."""
    subprocess.run(["git", "pull", "-q", "--rebase", "--autostash"], check=True, cwd=HERE)
    q, posts = load()
    p = next((x for x in posts if x["id"] == pid), None)
    late = datetime.now(PT) - p["at"] if p else timedelta(days=9)
    ok = p and p.get("approved") and not q.get("paused") and timedelta(0) <= late < timedelta(minutes=q["late_limit_minutes"]) and not problems(p)
    return p if ok else None


def test() -> int:
    _, posts = load()
    want = sys.argv[2] if len(sys.argv) > 2 else ""
    p = next((x for x in posts if x["id"] == want), None)
    if not p:
        print("Say which one:", ", ".join(x["id"] for x in posts))
        return 1
    print("Keys belong to @" + me()["username"])
    mid = upload(fetch(p["clip"]), p.get("alt", ""))
    print(f"::notice title={want}::X took the clip and can play it (media {mid}). Nothing was posted.")
    return 0


def send_reply(p, s) -> int:
    d = s[p["id"]]
    try:
        d["reply"] = call("POST", "/tweets", json={"text": p["reply"].strip(), "reply": {"in_reply_to_tweet_id": d["post"]}})["data"]["id"]
        save(s)
        print("Link reply is under it.")
        return 0
    except Exception as e:  # noqa: BLE001
        print(f"::error title={p['id']}: the link reply failed::{e}")
        return 1


# ------------------------------------------------------------ the timing report

def pull(days=88, cap=250):
    """My own posts, newest first. X charges a tenth of a cent for each one."""
    who = me()
    since = (datetime.now(timezone.utc) - timedelta(days=days)).strftime("%Y-%m-%dT%H:%M:%SZ")
    rows, token = [], None
    while len(rows) < cap:
        q = {"max_results": min(100, max(5, cap - len(rows))), "start_time": since, "exclude": "retweets,replies",
             "tweet.fields": "created_at,public_metrics,entities,attachments", "expansions": "attachments.media_keys", "media.fields": "type,duration_ms"}
        if token:
            q["pagination_token"] = token
        j = call("GET", f"/users/{who['id']}/tweets", params=q)
        kind = {m["media_key"]: m["type"] for m in j.get("includes", {}).get("media", [])}
        for t in j.get("data", []):
            m = t["public_metrics"]
            ks = [kind.get(k) for k in t.get("attachments", {}).get("media_keys", [])]
            links = [u for u in t.get("entities", {}).get("urls", []) if "/photo/" not in u.get("expanded_url", "") and "/video/" not in u.get("expanded_url", "")]
            rows.append({"id": t["id"], "at": t["created_at"], "views": m.get("impression_count", 0), "likes": m["like_count"], "replies": m["reply_count"],
                         "reposts": m["retweet_count"] + m.get("quote_count", 0), "saves": m.get("bookmark_count", 0), "media": "video" if "video" in ks else "picture" if ks else "text",
                         "link": bool(links), "tags": len(t.get("entities", {}).get("mentions", [])), "text": t["text"][:90]})
        token = j.get("meta", {}).get("next_token")
        if not token:
            break
    return who, rows


def report() -> int:
    who, rows = pull()
    now = datetime.now(PT)
    hist = HERE / "history.json"
    h = json.loads(hist.read_text()) if hist.exists() else {"followers": {}}
    h["followers"][f"{now:%Y-%m-%d}"] = who["public_metrics"]["followers_count"]
    h["posts"] = rows
    hist.write_text(json.dumps(h, indent=0, ensure_ascii=False) + "\n", encoding="utf-8")
    med = lambda v: st.median(v) if v else 0
    L = [f"# @{who['username']}: what the numbers say", "", f"{now:%B %d, %Y} · {who['public_metrics']['followers_count']} followers · {len(rows)} posts in 88 days", ""]

    def table(title, key, order=None):
        g = {}
        for r in rows:
            g.setdefault(key(r), []).append(r)
        L.extend([f"## {title}", "", "| | posts | median views | best | median likes |", "|---|---|---|---|---|"])
        for k in order or sorted(g):
            if k in g:
                v = [r["views"] for r in g[k]]
                L.append(f"| {k} | {len(v)} | {med(v):.0f} | {max(v):,} | {med([r['likes'] for r in g[k]]):.0f} |")
        L.append("")

    at = lambda r: datetime.fromisoformat(r["at"].replace("Z", "+00:00")).astimezone(PT)
    table("By kind", lambda r: r["media"])
    table("Link in the post", lambda r: ("link" if r["link"] else "no link") + ", " + r["media"])
    table("By time of day (Pacific)", lambda r: ["12 to 5 am", "5 to 8 am", "8 to 11 am", "11 am to 2 pm", "2 to 5 pm", "5 to 8 pm", "8 pm to 12"][[5, 8, 11, 14, 17, 20, 24].index(next(x for x in (5, 8, 11, 14, 17, 20, 24) if at(r).hour < x))],
          ["12 to 5 am", "5 to 8 am", "8 to 11 am", "11 am to 2 pm", "2 to 5 pm", "5 to 8 pm", "8 pm to 12"])
    table("By day", lambda r: f"{at(r):%A}", ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"])
    table("How many that day", lambda r: (lambda n: "1" if n == 1 else "2" if n == 2 else "3 or more")(sum(at(x).date() == at(r).date() for x in rows)), ["1", "2", "3 or more"])
    (HERE / "REPORT.md").write_text("\n".join(L), encoding="utf-8")
    print("\n".join(L))
    return 0


if __name__ == "__main__":
    sys.exit({"plan": plan, "go": go, "report": report, "test": test}[sys.argv[1] if len(sys.argv) > 1 else "plan"]())
