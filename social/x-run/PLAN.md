# Coming up: cycling, spring and summer 2027

Penciled in on Dec 26, 2026. Brooks likes the idea; no words, clips or dates here are approved yet. Every post still needs his yes.

| When (Pacific) | What | Where |
|---|---|---|
| Tue Feb 23 | Strade Bianche clip and words ready for Brooks to look at | this is a preview, nothing goes out |
| Fri Mar 5, 10:20 am | Strade Bianche, the day before the race | X and Bluesky |
| Sat Apr 10, 10:20 am | Paris-Roubaix, the day before the race | X and Bluesky |
| Early May, before May 8 | Giro: the whole route | X and Bluesky |
| May 7 to 29 | Giro: every stage, the day before it's raced | Bluesky by robot |
| May 7 to 29 | Giro: the five or six biggest mountain days | X, posted by hand if the race is trending |
| Late June, before July 2 | Tour: the whole route | X and Bluesky |
| July 1 to 24 | Tour: every stage, the day before it's raced | Bluesky by robot |
| July 1 to 24 | Tour: the five or six biggest mountain days | X, posted by hand: the Tour will be trending, and X doesn't allow automated posts about trending topics |

The Tour Down Under (it overlaps the Dakar) and the other smaller races are skipped on purpose.

**Decide on Jan 26,** when the report shows whether a Dakar stage a day worked. If it didn't, cut Bluesky back to the big days too.

Before any of this can run:

- Use the 2027 course. As of December the Strade guide still shows an older one; the "Cycling maps" scheduled task swaps new routes in on the 8th and 22nd of each month.
- Film tall 4:5 clips. The race guides have a tall layout already (see `films/dakar.js` for how).
- The robot needs a Bluesky-only switch for a post. It has `bluesky: false`, but no `x: false` yet.
- The Claude scheduled task that starts the robot covers December and January only. Extend it for March, April, May and July.
- Same care as the Dakar: check the race every morning, hold the post after a serious crash, no race hashtags from the robot, no @mentions.
- Brooks races Ironman 70.3 Victoria on Sunday, May 30, the day the Giro ends. Don't plan anything by hand for him that weekend.
