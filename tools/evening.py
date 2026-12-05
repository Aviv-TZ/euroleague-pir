"""Game-evening runner (GitHub skips scheduled runs on busy evenings, so one run stays awake instead).
  python3 tools/evening.py            prints 'winner' when the Winner page should be rebuilt now, 'wait N' (seconds) while
                                      tonight's games still need it, or 'done' when there is nothing left for today.
The Winner page is rebuilt every 30 minutes while a game is on, and every 15 minutes once a game should be over
(about 2h15 after the tip) until the page shows it as final."""
import json, os, sys, time, calendar
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ts = lambda s: calendar.timegm(time.strptime(s[:19], '%Y-%m-%dT%H:%M:%S'))
def main():
    now = time.time()
    try:
        with open(os.path.join(ROOT, 'docs', 'winner', 'live.json')) as fh: L = json.load(fh)
    except Exception: print('done'); return
    age = now - ts(L.get('updated_utc', '2000-01-01T00:00:00'))
    games = [g for g in L.get('schedule') or [] if g.get('utc')]
    soon = [g for g in games if g.get('status') != 'final' and -24 * 3600 < now - ts(g['utc']) < 0 and ts(g['utc']) - now < 8 * 3600]
    on = [g for g in games if g.get('status') != 'final' and 0 <= now - ts(g['utc']) < 2.25 * 3600]
    over = [g for g in games if g.get('status') != 'final' and 2.25 * 3600 <= now - ts(g['utc']) < 24 * 3600]
    if over and age > 15 * 60: print('winner'); return
    if on and age > 30 * 60: print('winner'); return
    if over or on or soon:
        nxt = min([ts(g['utc']) for g in soon] or [now + 600])
        print('wait', int(max(60, min(600, nxt - now)))); return
    print('done')
if __name__ == '__main__':
    main()
