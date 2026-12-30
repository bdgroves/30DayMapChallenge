# X robot

Posts short map clips for @bdgroves on X, on the minute, then the same post on Bluesky (bdgroves.bsky.social) a minute or two later. Only the ones Brooks has approved, and only through the official APIs.

If one site has trouble, the other still goes, and the next run picks up whatever is missing. state.json keeps a record for each.

- `queue.yml` is the calendar: time, words, link reply, alt text. `approved: true` on a post plus `paused: false` at the top lets it go out. The robot reads this file again at the last second, so a change of mind counts right up to the minute.
- `robot.py plan` checks everything. `report` reads our own posts and writes `REPORT.md`. `test ID` hands a clip to X without posting it.
- `test_robot.py` runs the rules against a pretend X. Run it after any change.
- Clips sit on the side branch `x-run-clips` (keep each under 95 MB). Delete the branch when the run is over.
- The `X robot` workflow runs it. GitHub's timer can run hours late, so it tries every hour from midnight every day, and the first run within 5.5 hours of a post waits for the exact minute. Starting it by hand (Actions, X robot, mode go) works too.
- No @mentions: X doesn't allow automated posts to mention people who haven't asked. Tag people by hand.
- Two hashtags at most, worked into the sentence where they fit. Nothing that could be trending (such as the Dakar's own tag during the race), because X doesn't allow automated posts about trending topics. Add those by hand.
- Costs, from X's price list on Dec 25, 2026: a clip with its link reply about 22 cents, a report about 15 cents.

## What the first report says (Dec 25, 2026)

112 posts in 88 days. Video did best (median 478 views, pictures 190, text 60). All ten videos over 1,000 views went out on a weekday between 10 am and 4:10 pm Pacific. The evening ones stayed under 500.
That isn't proof of a best hour: only 21 videos, and the biggest ones were also the first of their kind. So the calendar uses two slots, 10:20 am and 1:25 pm, to compare. The Dakar posts are the exception: 7:20 am, mid-afternoon in Europe, because Brooks asked for them early (Dec 29). Two scheduled tasks start the robot: "X robot: start it on time" at 9:08 am, and "X robot: start the Dakar on time" at 5:41 am from Jan 7 to 22, which also checks the race news first.
Posting less often did not clearly get more views per post. The best week had videos on four straight days, about 21 hours apart. When several went up on the same day, the last one usually sank. So: one a day. `x_reply: false` on a post keeps its link reply off X, where a post with a link costs 20 cents.
