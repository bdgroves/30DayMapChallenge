"""python social/x-run/test_robot.py : runs the robot against a pretend X. Never touches the network."""
import json
import tempfile
from datetime import datetime, timedelta
from pathlib import Path

import robot as R

REAL = datetime
clock = {"now": None}


class Clock(REAL):
    @classmethod
    def now(cls, tz=None):
        return clock["now"].astimezone(tz)


R.datetime = Clock
R.waiting_clips = lambda: {"a.mp4", "b.mp4"}
sent, during = [], []


def sleep(x):
    clock["now"] += timedelta(seconds=x)
    while during:
        during.pop()()


R.time.sleep = sleep
R.subprocess.run = lambda *a, **k: None
R.fetch = lambda n: n


def world(q, now, st=None, reply_breaks=False, by_hand=None, who="bdgroves"):
    R.HERE = Path(tempfile.mkdtemp())
    R.STATE = R.HERE / "state.json"
    (R.HERE / "queue.yml").write_text(q)
    if st:
        R.save(st)
    clock["now"] = REAL.strptime(now, "%Y-%m-%d %H:%M").replace(tzinfo=R.PT)
    sent.clear()
    during.clear()
    R.upload = lambda path, alt: "m-" + path
    left = {"breaks": reply_breaks}

    def call(method, path, **kw):
        if path == "/users/me":
            return {"data": {"id": "1", "username": who, "public_metrics": {"followers_count": 642}}}
        if path.endswith("/tweets") and method == "GET":
            return {"data": [{"id": "77", "text": by_hand + " https://t.co/abc"}]} if by_hand else {}
        if "reply" in kw["json"] and left["breaks"]:
            left["breaks"] = False
            raise RuntimeError("no luck")
        sent.append((clock["now"].strftime("%a %H:%M"), kw["json"]))
        return {"data": {"id": str(100 + len(sent))}}
    R.call = call


def cal(approved="true", paused="false", when="2026-12-29 10:20", text="Hello & lizards", extra=""):
    return f"""account: bdgroves
paused: {paused}
min_hours_between: 40
wait_minutes: 330
late_limit_minutes: 90
posts:
  - {{id: a, when: {when}, approved: {approved}, clip: a.mp4, text: "{text}", reply: "Look https://brooksgroves.com/x/", alt: "alt"}}
{extra}"""


def check(name, ok):
    print("ok  " if ok else "FAIL", name)
    assert ok, name


world(cal(), "2026-12-29 09:08"); R.go()
check("early start waits, posts on the minute, link in the reply", [x[0] for x in sent] == ["Tue 10:20", "Tue 10:20"] and "https" not in sent[0][1]["text"] and sent[1][1]["reply"]["in_reply_to_tweet_id"] == "101")
R.go(); check("a second run does nothing", len(sent) == 2)
world(cal(approved="false"), "2026-12-29 10:20"); R.go(); check("not approved, not posted", not sent)
world(cal(paused="true"), "2026-12-29 10:20"); R.go(); check("paused, not posted", not sent)
world(cal(), "2026-12-29 09:08"); during.append(lambda: (R.HERE / "queue.yml").write_text(cal(approved="false"))); R.go(); check("un-approved while waiting, not posted", not sent)
world(cal(), "2026-12-29 09:08"); during.append(lambda: (R.HERE / "queue.yml").write_text(cal(paused="true"))); R.go(); check("paused while waiting, not posted", not sent)
world(cal(), "2026-12-29 09:08"); during.append(lambda: (R.HERE / "queue.yml").write_text(cal(when="2026-12-31 13:25"))); R.go(); check("moved while waiting, not posted", not sent)
world(cal(), "2026-12-29 09:08"); during.append(lambda: (R.HERE / "queue.yml").write_text(cal(text="Better words"))); R.go(); check("reworded while waiting, new words go out", sent[0][1]["text"] == "Better words")
world(cal(), "2026-12-29 11:30"); R.go(); check("70 minutes late still goes", len(sent) == 2)
world(cal(), "2026-12-29 12:30"); a, b = R.go(), R.go(); check("two hours late is skipped, and said once", not sent and (a, b) == (1, 0))
world(cal(), "2026-12-29 10:20", by_hand="Hello &amp; lizards"); R.go(); check("already posted by hand, not doubled", not sent and R.state()["a"]["by"] == "hand")
world(cal(), "2026-12-29 10:20", reply_breaks=True); R.go(); n = len(sent); R.go(); check("a failed reply is retried, the clip isn't posted twice", n == 1 and len(sent) == 2 and "reply" in sent[1][1])
world(cal(), "2026-12-29 10:20", who="someone_else"); R.go(); check("wrong account, not posted", not sent)
world(cal(text="Hi @someone"), "2026-12-29 10:20"); R.go(); check("an @mention stops it", not sent)
world(cal(text="see brooksgroves.com"), "2026-12-29 10:20"); R.go(); check("a link in the post stops it", not sent)
world(cal(), "2026-12-29 10:20", st={"z": {"post": "5", "at": "2026-12-28T10:00:00-08:00"}}); R.go(); check("too soon after the last one, not posted", not sent)
print("All good.")
