"""Closing betting lines (point spread) from OddsPapi for the EuroLeague and the Israeli Super League (Winner League).
Run in GitHub Actions with the ODDSPAPI_KEY secret (never printed). Personal account details are never read.
  - fixtures of each league since 2026-01-01: 1 request per league per run (of the 250 a month)
  - price history of every finished fixture not in the file yet: free (does not use the quota), 5.5 s apart
Closing line = the last prices before the tip; the spread market whose two prices are closest to even. Pinnacle first.
Writes cm/data/odds/lines.csv (one row per fixture) and cm/data/odds/upcoming.csv (fixtures not played yet)."""
import csv, json, os, sys, time, urllib.parse, urllib.request
KEY = os.environ.get('ODDSPAPI_KEY', '').strip()
if not KEY: sys.exit('ODDSPAPI_KEY is not set')
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
D = os.path.join(ROOT, 'cm', 'data', 'odds')
LEAGUES = {'euroleague': 138, 'israel': 1197}
BOOKS = ('pinnacle+30', 'bet365', '1xbet')
M = json.load(open(os.path.join(D, 'markets_basketball.json')))
last = {}
def call(path, wait=2.2, **q):
    if path in last: time.sleep(max(0, wait - (time.time() - last[path])))
    url = f'https://api.oddspapi.io/v4/{path}?' + urllib.parse.urlencode({**q, 'apiKey': KEY})
    for k in range(3):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers={'Accept': 'application/json'}), timeout=90) as r:
                last[path] = time.time(); return json.load(r)
        except urllib.error.HTTPError as e:
            last[path] = time.time()
            if e.code == 429: time.sleep(8); continue
            print(f'  {path} {dict((k, v) for k, v in q.items() if k != "apiKey")}: HTTP {e.code} {e.read().decode("utf-8", "ignore")[:200]}', flush=True); return None
        except Exception as e:
            print(f'  {path}: {e}', flush=True); time.sleep(5)
    return None

def last_before(entries, t):
    xs = [e for e in entries if e['createdAt'] < t]
    return max(xs, key=lambda e: e['createdAt'])['price'] if xs else None

def closing(H, start):
    t = start.replace('.000Z', '').replace('Z', '')
    for bk in BOOKS:
        v = ((H or {}).get('bookmakers') or {}).get(bk)
        if not v: continue
        best, ml, tot = None, None, None
        for mid, m in (v.get('markets') or {}).items():
            info = M.get(mid)
            if not info: continue
            p = [last_before(((m.get('outcomes') or {}).get(str(o)) or {}).get('players', {}).get('0') or [], t) for o in info['o']]
            if None in p: continue
            if info['t'] == 'moneyline': ml = p; continue
            gap = abs(1 / p[0] - 1 / p[1])
            if info['t'] == 'totals':   # the main total: the over/under whose two prices are closest to even
                if tot is None or gap < tot[0]: tot = (gap, info['h'], p)
                continue
            if best is None or gap < best[0]: best = (gap, -info['h'], p)
        if best or tot:
            r = dict(book=bk)
            if best: r.update(margin=best[1], p1=best[2][0], p2=best[2][1], ml1=ml[0] if ml else None, ml2=ml[1] if ml else None)
            if tot: r.update(total=tot[1], t_over=tot[2][0], t_under=tot[2][1])
            return r
    return None

def upcoming_lines(only=None, pre=None):
    """Current point spread of every upcoming fixture of both leagues (one request: one bookmaker, both tournaments),
    written in the sites' own team names: docs/coach_lines.json {league: [{home, away, start, margin_home}]}."""
    import re, unicodedata
    el = json.load(open(os.path.join(ROOT, 'docs', 'data.json')))
    wl = json.load(open(os.path.join(ROOT, 'docs', 'winner', 'data.json')))
    # the bookmakers list a game only in its last days: ask (1 request) only for a league with a game in the next 3 days
    import calendar
    # any game in the next 3 days, from the whole schedule (live.json), not only the projected round's fixtures
    def soon(D, live):
        try:
            with open(os.path.join(ROOT, live)) as fh: S = json.load(fh).get('schedule') or []
        except Exception: S = []
        return any(0 < (calendar.timegm(time.strptime(f['utc'][:19], '%Y-%m-%dT%H:%M:%S')) - time.time()) < 3 * 86400
                   for f in (D.get('fixtures') or []) + S if f.get('utc'))
    R = []
    for lg, LD, LV in (('euroleague', el, 'docs/live.json'), ('israel', wl, 'docs/winner/live.json')):
        if only and lg not in only: continue
        if not soon(LD, LV) and '--any' not in sys.argv: print(f'{lg}: no game in the next 3 days, not asked', flush=True); continue
        for bk in ('pinnacle', '1xbet'):   # 'pinnacle' (the whole-tournament call does not know 'pinnacle+30'); 1xbet opens games days earlier
            x = call('odds-by-tournaments', wait=1.2, tournamentIds=str(LEAGUES[lg]), bookmaker=bk)
            if isinstance(x, dict): x = x.get('data') or []
            if x: break
        for f in x or []: f['_book'] = bk
        R += x or []
    toks = lambda x: {w for w in re.sub(r'[^a-z0-9 ]', ' ', unicodedata.normalize('NFKD', str(x)).encode('ascii', 'ignore').decode().lower()).split()
                      if len(w) > 2 and w not in ('basket', 'basketball', 'club', 'the')}
    el_teams = sorted({f[k] for f in el.get('fixtures') or [] for k in ('home', 'away')} | {c['team'] for c in el.get('coaches') or []})
    KW = [('Maccabi Tel-Aviv', 'מכבי Rapyd'), ('Hapoel Tel-Aviv', 'הפועל IBI'), ('Hapoel Jerusalem', 'ירושלים'), ('Ironi Ness Ziona', 'נס ציונה'),
          ('Maccabi Rishon LeZion', 'ראשון'), ('Hapoel Eilat', 'אילת'), ('Hapoel Galil Elyon', 'גליל'), ('Maccabi Ironi Ramat Gan', 'רמת גן'),
          ('Maccabi Ashdod', 'אשדוד'), ('Bnei Herzliya Basket', 'הרצליה'), ('Ironi Kiryat ATA', 'קריית אתא'), ('Hapoel Haemek', 'העמק'),
          ('Hapoel Holon BC', 'חולון'), ('Hapoel Beer Sheva', 'ב"ש')]
    wl_teams = sorted({c['team'] for c in wl.get('coaches') or []})
    def name(lg, n):
        if lg == 'euroleague':
            t = toks(n); best = max(el_teams, key=lambda c: len(t & toks(c)) / max(1, len(t | toks(c))), default=None)
            return best if best and t & toks(best) else None
        kw = next((h for e, h in KW if e == n), None)
        return next((t for t in wl_teams if kw and kw in t), None)
    lg_of = {v: k for k, v in LEAGUES.items()}
    # the odds answer carries no team names: take them from the fixture list saved by the weekly run (no request)
    try:
        with open(os.path.join(D, 'upcoming.csv')) as fh: UP = {r['fixtureId']: r for r in csv.DictReader(fh)}
    except Exception: UP = {}
    out = {'euroleague': [], 'winner': []}
    for f in R:
        lg = lg_of.get(f.get('tournamentId')); bk = ((f.get('bookmakerOdds') or {}).get(f.get('_book', BOOKS[0])) or {})
        if not lg or f.get('statusId') != 0: continue
        best = None; tot = None
        for mid, m in (bk.get('markets') or {}).items():
            info = M.get(mid)
            if not info or info['t'] not in ('spreads', 'totals'): continue
            p = [(((m.get('outcomes') or {}).get(str(o)) or {}).get('players') or {}).get('0', {}).get('price') for o in info['o']]
            if None in p: continue
            gap = abs(1 / p[0] - 1 / p[1])
            if info['t'] == 'totals':
                if tot is None or gap < tot[0]: tot = (gap, info['h'])
            elif best is None or gap < best[0]: best = (gap, -info['h'])
        u = UP.get(f.get('fixtureId'), {})
        h, a = name(lg, f.get('participant1Name') or u.get('team1')), name(lg, f.get('participant2Name') or u.get('team2'))
        if best and h and a:
            out['euroleague' if lg == 'euroleague' else 'winner'].append(dict(home=h, away=a, start=f.get('startTime'), margin_home=best[1],
                                                                              **({'total': tot[1]} if tot else {})))
    # a league not asked this run (or with no answer) keeps its earlier lines of games not played yet
    try:
        with open(os.path.join(ROOT, 'docs', 'coach_lines.json')) as fh: old = json.load(fh)
    except Exception: old = {}
    nowz = time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime())
    for k in ('euroleague', 'winner'):
        have = {(x['home'], x['away']) for x in out[k]}
        out[k] += [x for x in old.get(k) or [] if (x['home'], x['away']) not in have and str(x.get('start', ''))[:19] > nowz]
    out['pre_deadline'] = {**(old.get('pre_deadline') or {}), **(pre or {})}   # last round each league was asked for before its deadline
    out['updated_utc'] = time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())
    with open(os.path.join(ROOT, 'docs', 'coach_lines.json'), 'w', encoding='utf-8') as fh: json.dump(out, fh, ensure_ascii=False)
    print('upcoming lines:', {k: len(v) for k, v in out.items() if k != 'updated_utc'}, '| fixtures answered', len(R), 'named', sum(1 for f in R if f.get('participant1Name') or f.get('fixtureId') in UP), flush=True)

if '--usage' in sys.argv:   # the plan's quota and use only (the account call is free; personal details are never printed)
    a = call('account') or {}
    print('plan:', [{k: x.get(k) for k in ('request_limit', 'requests_used', 'valid_from', 'valid_to') if k in x} for x in a.get('subscriptions') or []])
    for x in a.get('subscriptions') or []: print('  subscription fields:', sorted(x.keys()), '| numbers:', {k: v for k, v in x.items() if isinstance(v, (int, float)) and not isinstance(v, bool)})
    print('  account fields:', sorted(k for k in a.keys()), '| numbers:', {k: v for k, v in a.items() if isinstance(v, (int, float)) and not isinstance(v, bool)})
    sys.exit(0)

if '--pidnames' in sys.argv:   # player ids -> names from the current EuroLeague odds (1 request per bookmaker)
    names = {}
    for bk in ('20bet', 'betano', '1xbet'):
        R = call('odds-by-tournaments', wait=1.2, tournamentIds=str(LEAGUES['euroleague']), bookmaker=bk) or []
        for f in R if isinstance(R, list) else []:
            for v in (f.get('bookmakerOdds') or {}).values():
                for m in (v.get('markets') or {}).values():
                    for o in (m.get('outcomes') or {}).values():
                        for pk, pv in (o.get('players') or {}).items():
                            if pk != '0' and isinstance(pv, dict) and pv.get('playerName'): names[pk] = pv['playerName']
        print(bk, 'players named so far:', len(names), flush=True)
    with open(os.path.join(D, 'prop_players.csv'), 'w', newline='') as fh:
        w = csv.writer(fh); w.writerow(['pid', 'player']); w.writerows(sorted(names.items()))
    sys.exit(0)

if '--propshist' in sys.argv:   # backtest data: closing player lines of this season's finished EuroLeague games (price history is free)
    lim = int(sys.argv[sys.argv.index('--propshist') + 1])
    PB = ('1xbet', 'betano', '20bet')
    MK = call('markets', sportId=11) or []   # 1 request: market names, lines and outcome names
    info = {str(m.get('marketId')): m for m in MK} if isinstance(MK, list) else {}
    with open(os.path.join(D, 'lines.csv')) as fh:
        fx = [r for r in csv.DictReader(fh) if r['league'] == 'euroleague' and r['start'] >= '2026-09-01' and r['start'][:19] < time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime())]
    fx = fx[-lim:] if lim > 0 else fx
    fn = os.path.join(D, 'props_hist.csv'); out = []; shown = False
    for i, r in enumerate(fx):
        H = call('historical-odds', wait=5.5, fixtureId=r['fixtureId'], bookmakers=','.join(PB)) or {}
        t = r['start'].replace('.000Z', '').replace('Z', '')
        for bk, v in ((H.get('bookmakers') or {}).items()):
            for mid, m in (v.get('markets') or {}).items():
                mi = info.get(str(mid)) or {}; nm = mi.get('marketName') or ''
                if 'Player' not in nm: continue
                for oid, o in (m.get('outcomes') or {}).items():
                    on = next((u.get('outcomeName') for u in mi.get('outcomes') or [] if str(u.get('outcomeId')) == str(oid)), oid)
                    for pk, ent in (o.get('players') or {}).items():
                        if pk == '0' or not ent: continue
                        if not shown: print('  entry keys:', list(ent[0].keys()) if isinstance(ent, list) else type(ent)); shown = True
                        xs = [e for e in ent if e.get('createdAt', '') < t] if isinstance(ent, list) else []
                        if not xs: continue
                        e = max(xs, key=lambda e: e['createdAt'])
                        out.append(dict(fixtureId=r['fixtureId'], start=r['start'], team1=r['team1'], team2=r['team2'], book=bk, pid=pk,
                                        player=e.get('playerName') or '', market=nm, line=mi.get('handicap'), outcome=on, price=e.get('price')))
        print(f'  {i + 1}/{len(fx)} {r["team1"]} - {r["team2"]}: {len(out)} rows so far', flush=True)
    with open(fn, 'w', newline='') as fh:
        w = csv.DictWriter(fh, fieldnames=['fixtureId', 'start', 'team1', 'team2', 'book', 'pid', 'player', 'market', 'line', 'outcome', 'price']); w.writeheader(); w.writerows(out)
    print('props_hist.csv rows:', len(out)); sys.exit(0)

if '--props' in sys.argv:   # one-off check (3 requests): which market types bookmakers offer for EuroLeague games, player props included
    arg = sys.argv[sys.argv.index('--props') + 1].split(':')
    fids = arg[0].split(','); who = [w.lower() for w in arg[1].split(',')] if len(arg) > 1 else []
    MK = call('markets', sportId=11) or []
    names = {str(m.get('marketId')): m for m in MK} if isinstance(MK, list) else {}
    print('basketball markets on OddsPapi:', len(names))
    pm = [m for m in names.values() if 'player' in json.dumps(m).lower()]
    print('of them mention a player:', len(pm), '| e.g.', sorted({m.get('marketName') or m.get('marketType') or '' for m in pm})[:25])
    for fid in fids:
        x = call('odds', fixtureId=fid) or {}
        print('\nfixture', fid, x.get('participant1Name'), '-', x.get('participant2Name'), x.get('startTime'))
        for bk, v in sorted((x.get('bookmakerOdds') or {}).items()):
            mk = v.get('markets') or {}
            kinds, players, ex = {}, set(), []
            for mid, m in mk.items():
                info = names.get(str(mid)) or {}
                nm = info.get('marketName') or info.get('marketType') or M.get(mid, {}).get('t') or mid
                kinds[nm] = kinds.get(nm, 0) + 1
                for oid, o in (m.get('outcomes') or {}).items():
                    for pk, pv in (o.get('players') or {}).items():
                        if pk != '0' and who and isinstance(pv, dict) and any(w in str(pv.get('playerName', '')).lower() for w in who):
                            on = next((u.get('outcomeName') for u in info.get('outcomes') or [] if str(u.get('outcomeId')) == str(oid)), oid)
                            print(f'     LINE {bk} | {pv.get("playerName")} | {nm} | {info.get("handicap")} | {on} | {pv.get("price")}')
                        if pk != '0':
                            players.add(pk)
                            if len(ex) < 4: ex.append((nm, info.get('handicap'), {k: pv.get(k) for k in ('playerName', 'price', 'bookmakerOutcomeId') if isinstance(pv, dict) and k in pv}))
            print(f'  {bk}: {len(mk)} markets, {len(players)} players | ' + ', '.join(f'{k} x{n}' for k, n in sorted(kinds.items(), key=lambda z: -z[1])[:12]))
            for e in ex: print('     e.g.', e)
    sys.exit(0)

if '--diag' in sys.argv:   # 1 request: which bookmakers price one upcoming fixture now, and whether a spread is there
    fid = sys.argv[sys.argv.index('--diag') + 1]
    x = call('odds', fixtureId=fid) or {}
    print('fixture', fid, x.get('participant1Name'), '-', x.get('participant2Name'), x.get('startTime'), 'hasOdds', x.get('hasOdds'))
    for bk, v in sorted((x.get('bookmakerOdds') or {}).items()):
        ms = [M[m]['t'] for m in (v.get('markets') or {}) if m in M]
        print(f'  {bk}: {len(v.get("markets") or {})} markets, spreads {ms.count("spreads")}, moneyline {ms.count("moneyline")}')
    sys.exit(0)

if '--books' in sys.argv:   # every bookmaker's closing spread for this season's finished games (price history is free)
    fn = os.path.join(D, 'lines.csv')
    with open(fn) as fh: rows = [r for r in csv.DictReader(fh) if r['start'] >= '2026-09-01']
    out = []
    for i, r in enumerate(rows):
        H = call('historical-odds', wait=5.5, fixtureId=r['fixtureId'], bookmakers=','.join(BOOKS))
        for bk in BOOKS:
            c = closing({'bookmakers': {bk: ((H or {}).get('bookmakers') or {}).get(bk)}} if H else None, r['start'])
            if c and c.get('margin') is not None:
                out.append(dict(fixtureId=r['fixtureId'], league=r['league'], start=r['start'], team1=r['team1'], team2=r['team2'], book=bk,
                                margin=c['margin'], total=c.get('total')))
        if (i + 1) % 25 == 0: print(f'  {i + 1}/{len(rows)}', flush=True)
    with open(os.path.join(D, 'books.csv'), 'w', newline='') as fh:
        w = csv.DictWriter(fh, fieldnames=['fixtureId', 'league', 'start', 'team1', 'team2', 'book', 'margin', 'total']); w.writeheader(); w.writerows(out)
    from collections import Counter
    print('books:', len(rows), 'games,', dict(Counter(x['book'] for x in out)), flush=True); sys.exit(0)

if '--predeadline' in sys.argv:
    # the transfer deadline is 30 minutes before a round's first game: ask once, an hour before it (90 minutes before the tip).
    # Run every 15 minutes; no request unless a league is in that slot and was not asked for this round yet.
    import calendar
    ts = lambda s: calendar.timegm(time.strptime(s[:19], '%Y-%m-%dT%H:%M:%S'))
    try:
        with open(os.path.join(ROOT, 'docs', 'coach_lines.json')) as fh: done = json.load(fh).get('pre_deadline') or {}
    except Exception: done = {}
    due, pre = [], {}
    for lg, f in (('euroleague', 'docs/data.json'), ('israel', 'docs/winner/data.json')):
        Dd = json.load(open(os.path.join(ROOT, f))); R0 = Dd['meta'].get('next_round')
        tips = [ts(x['utc']) for x in Dd.get('fixtures') or [] if x.get('utc') and x.get('round') == R0]
        if not tips: continue
        first = min(tips); left = (first - time.time()) / 60
        key = f'{R0}@{time.strftime("%Y-%m-%dT%H:%M", time.gmtime(first))}'
        print(f'{lg}: round {R0} first game in {left:.0f} min (deadline in {left - 30:.0f})', flush=True)
        if 40 <= left <= 115 and done.get(lg) != key: due.append(lg); pre[lg] = key   # aim: 90 min before the tip; GitHub starts runs late
    if not due: print('nothing due'); sys.exit(0)
    upcoming_lines(only=set(due), pre=pre); sys.exit(0)

if '--upcoming' in sys.argv:
    upcoming_lines(); sys.exit(0)

COLS = ['fixtureId', 'league', 'start', 'team1', 'team2', 'margin', 'book', 'p1', 'p2', 'ml1', 'ml2', 'total', 't_over', 't_under']
fn = os.path.join(D, 'lines.csv')
have = {}
if os.path.exists(fn):
    with open(fn) as fh: have = {r['fixtureId']: r for r in csv.DictReader(fh)}
upcoming = []
now = time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())
for lg, tid in LEAGUES.items():
    F = call('fixtures', tournamentId=tid, **{'from': '2026-01-01T00:00:00Z', 'to': time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime(time.time() + 21 * 86400))}) or []
    # --totals: finished fixtures already in the file without a total are fetched again (price history is free)
    todo = [f for f in F if f.get('statusId') == 2 and (f['fixtureId'] not in have or
            ('--totals' in sys.argv and have[f['fixtureId']].get('total') in (None, '')))]
    upcoming += [dict(fixtureId=f['fixtureId'], league=lg, start=f['startTime'], team1=f.get('participant1Name'), team2=f.get('participant2Name'),
                      hasOdds=f.get('hasOdds')) for f in F if f.get('statusId') == 0]
    print(f'{lg}: {len(F)} fixtures, {len(todo)} finished without a line yet', flush=True)
    for i, f in enumerate(todo):
        H = call('historical-odds', wait=5.5, fixtureId=f['fixtureId'], bookmakers=','.join(BOOKS))
        c = closing(H, f['startTime'])
        have[f['fixtureId']] = dict(fixtureId=f['fixtureId'], league=lg, start=f['startTime'], team1=f.get('participant1Name'),
                                    team2=f.get('participant2Name'), **(c or {}))
        if (i + 1) % 25 == 0:
            print(f'  {lg}: {i + 1}/{len(todo)}', flush=True)
            with open(fn, 'w', newline='') as fh:
                w = csv.DictWriter(fh, fieldnames=COLS, extrasaction='ignore'); w.writeheader(); w.writerows(sorted(have.values(), key=lambda r: r['start']))
with open(fn, 'w', newline='') as fh:
    w = csv.DictWriter(fh, fieldnames=COLS, extrasaction='ignore'); w.writeheader(); w.writerows(sorted(have.values(), key=lambda r: r['start']))
with open(os.path.join(D, 'upcoming.csv'), 'w', newline='') as fh:
    w = csv.DictWriter(fh, fieldnames=['fixtureId', 'league', 'start', 'team1', 'team2', 'hasOdds']); w.writeheader(); w.writerows(upcoming)
print(f'lines: {len(have)} fixtures, {sum(1 for r in have.values() if r.get("margin") not in (None, ""))} with a closing spread, '
      f'{sum(1 for r in have.values() if r.get("total") not in (None, ""))} with a closing total', flush=True)
