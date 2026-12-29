"""EuroLeague injury report from basketnews.com (updated daily): docs/injuries.json.
{updated_utc, page_modified, round, players: [{team, name, pos, status, round, note}]}. Status as published:
Out / Doubtful / Game-time / Uncertain / Expected / Ready. The site marks 'Out' players as out (like the fantasy site's flag)."""
import json, os, re, html, sys, time, urllib.request
URL = 'https://basketnews.com/news-212393-euroleague-injury-report-updated.html'
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(ROOT, 'docs', 'injuries.json')
def fetch():
    req = urllib.request.Request(URL, headers={'User-Agent': 'Mozilla/5.0 (compatible; fantasy-stats)', 'Accept': 'text/html'})
    for k in range(3):
        try:
            with urllib.request.urlopen(req, timeout=60) as r: return r.read().decode('utf-8', 'ignore')
        except Exception as e: print('fetch failed:', e, flush=True); time.sleep(10)
    return None
def parse(s):
    mod = (re.findall(r'"dateModified"\s*:\s*"([^"]+)"', s) or [None])[0]
    tables = re.findall(r'<table.*?</table>', s, re.S)
    t = max(tables, key=lambda x: x.count('<tr'), default='')
    team, out = None, []
    for r in re.findall(r'<tr.*?</tr>', t, re.S):
        cells = [re.sub(r'\s+', ' ', html.unescape(re.sub(r'<[^>]+>', ' ', c))).strip() for c in re.findall(r'<t[hd][^>]*>(.*?)</t[hd]>', r, re.S)]
        cells = [c for c in cells]
        if len(cells) >= 5 and cells[2] and cells[1] and cells[1] != 'Player' and len(cells[0]) <= 3:
            if team: out.append(dict(team=team, pos=cells[0], name=cells[1], status=cells[2], round=cells[3], note=cells[4][:240]))
        else:
            txt = ' '.join(c for c in cells if c)
            if txt and len(txt) < 40 and 'Player' not in txt: team = txt
    return mod, out
import unicodedata
nrm = lambda x: re.sub(r'[^a-z ]', ' ', unicodedata.normalize('NFKD', str(x)).encode('ascii', 'ignore').decode().lower())
STOP = {'basketball', 'basket', 'istanbul', 'tel', 'aviv', 'bc', 'fc', 'kk', 'beko', 'tarfin', 'fuzul', 'rapyd', 'ibi', 'meridianbet', 'mozzart', 'bet',
        'aktor', 'athens', 'piraeus', 'kosner', 'ldlc', 'armani', 'olimpia', 'munich', 'kaunas', 'belgrade', 'villeurbanne', 'vitoria', 'gasteiz'}
toks = lambda x: {w for w in nrm(x).split() if len(w) > 2 and w not in STOP}
def match(P):
    """site player (raw name, site team) for each report row: same club, surname, then first initial"""
    D = json.load(open(os.path.join(ROOT, 'docs', 'data.json')))
    teams = sorted({q['team'] for q in D['players']})
    alias = {'barca': 'barcelona', 'zalgiris': 'zalgiris', 'crvena': 'zvezda', 'olympiacos': 'olympiacos'}
    def team_of(n):
        t = {alias.get(w, w) for w in toks(n)} | toks(n)
        best = max(teams, key=lambda c: len(t & toks(c)))
        return best if t & toks(best) else None
    for r in P:
        tm = team_of(r['team']); r['site_team'] = tm
        w = nrm(r['name']).split(); last = w[-1] if w else ''; first = w[0][0] if w else ''
        cand = [q for q in D['players'] if q['team'] == tm and last in nrm(q['raw']).replace(',', ' ').split()]
        if len(cand) > 1: cand = [q for q in cand if nrm(q['raw']).split(',')[-1].strip()[:1] == first] or cand[:1]
        if cand: r['raw'] = cand[0]['raw']
    return P

# ---- the league's official injury report (euroleaguebasketball.com, club-confirmed, published on game day) ----
OFF = 'https://www.euroleaguebasketball.com/en/news/injury-report-round-{r}-el{s}'
OUT_LONG = ('out for', 'out until', 'sidelined', 'season-ending', 'out indefinitely', 'will be out', 'will miss round', 'will not feature')
OUT_W = ('ruled out', 'will miss', "won't travel", 'not travelled', 'not traveled', 'did not travel', 'only absentee') + OUT_LONG
LONG_W = ('out until', 'sidelined for', 'season-ending', 'out indefinitely', 'surgery', ' weeks', ' months', 'extended period', 'for the season')
def off_status(c, club_line):
    c = c.lower()
    if 'game-time decision' in c or 'game-day decision' in c: return 'Game-time'
    if 'questionable' in c or 'is a doubt' in c or 'doubtful' in c: return 'Doubtful'
    if any(w in c for w in (OUT_W if club_line else OUT_LONG)): return 'Out'
    if 'available' in c and 'not available' not in c and 'unavailable' not in c: return 'Ready'
    return None
def official(D):
    """{raw: entry} from the official report of the coming round: the club's own statement (the first paragraph under
    each club, or one saying 'confirmed') decides; the other paragraphs only add long absences / availability"""
    m = D.get('meta') or {}; R = m.get('next_round'); y = str(m.get('season') or '')
    sc = (y[2:4] + y[-2:]) if re.match(r'\d{4}/\d{2}$', y) else None
    if not R or not sc: return None, None
    url = OFF.format(r=R, s=sc)
    try:
        with urllib.request.urlopen(urllib.request.Request(url, headers={'User-Agent': 'Mozilla/5.0 (compatible; fantasy-stats)'}), timeout=60) as r: s = r.read().decode('utf-8', 'ignore')
    except Exception as e: print('official injury report: not read', e, flush=True); return None, url
    mod = (re.findall(r'"dateModified"\s*:\s*"([^"]+)"', s) or [None])[0]
    teams = sorted({q['team'] for q in D['players']})
    def team_of(n):
        t = toks(n); best = max(teams, key=lambda c: len(t & toks(c)))
        return best if t & toks(best) else None
    res, club, first, longs = {}, None, False, {}
    for mt in re.finditer(r'<(h[2-4]|p)\b[^>]*>(.*?)</\1>', s, re.S):
        tag, txt = mt.group(1), re.sub(r'\s+', ' ', html.unescape(re.sub(r'<[^>]+>', '', mt.group(2)))).strip()
        if not txt: continue
        if tag == 'h2' and txt.lower().startswith('round games'): break
        if tag == 'h4': club = team_of(txt); first = True; continue
        if tag != 'p' or not club: continue
        club_line = first or 'confirmed' in txt.lower(); first = False
        if 'has not yet sent' in txt.lower(): continue
        pl = [q for q in D['players'] if q['team'] == club]
        prev = []
        for cl in re.split(r'\bwhile\b|;|(?<=\.)\s', txt):
            w = set(nrm(cl).split())
            # surname (the part before the comma) in the clause; a shared surname needs the first name too
            hit = [q for q in pl if (nrm(q['raw'].split(',')[0]).split() or [''])[-1] in w]
            hit = [q for q in hit if sum(1 for z in hit if nrm(z['raw'].split(',')[0]) == nrm(q['raw'].split(',')[0])) == 1
                   or (nrm(q['raw'].split(',')[-1]).split() or [''])[0] in w]
            if not hit and re.match(r'\s*(he|she|they|both)\b', cl, re.I): hit = prev   # "He is listed as available ..."
            prev = hit or prev
            st = off_status(cl, club_line)
            if any(w in cl.lower() for w in LONG_W) or re.search(r'\bout for (at least |about |up to )?(a|one|two|three|four|five|six|several|\d+)\b', cl.lower()):   # a long absence (weeks / months / surgery): also holds in the domestic league
                for q in hit: longs[q['raw']] = cl.strip()[:240]
            if not st or (not club_line and st not in ('Out', 'Ready')): continue
            for q in hit:
                if True:
                    k = q['raw']; old = res.get(k)
                    if old and old['_club'] and not club_line: continue   # the club's own statement wins
                    res[k] = dict(team=club, name=q['raw'], status=st, round=f'Round {R}', note=cl.strip()[:240], site_team=club, raw=k, source='official', _club=club_line)
    for v in res.values():
        v.pop('_club', None)
        if v['raw'] in longs and v['status'] == 'Out': v['long'] = longs[v['raw']]
    return (res, mod), url

if __name__ == '__main__':
    if os.path.exists(OUT) and '--force' not in sys.argv:   # at most once an hour (the report changes about daily)
        try:
            with open(OUT) as fh: age = time.time() - time.mktime(time.strptime(json.load(fh)['updated_utc'], '%Y-%m-%dT%H:%M:%SZ')) + time.timezone
            if age < 55 * 60: print('injury report: read', int(age / 60), 'minutes ago'); sys.exit(0)
        except Exception: pass
    s = fetch()
    if not s: sys.exit(0)
    mod, P = parse(s)
    try: P = match(P)
    except Exception as e: print('matching failed:', e)
    if len(P) < 20: print('injury report: unexpected page, only', len(P), 'rows - not saved'); sys.exit(0)
    old = None
    if os.path.exists(OUT):
        with open(OUT) as fh: old = json.load(fh)
    # the official report overrides basketnews for every player it names (basketnews stays for the rest)
    try: (O, omod), ourl = official(json.load(open(os.path.join(ROOT, 'docs', 'data.json'))))
    except Exception as e: O, omod, ourl = None, None, None; print('official injury report failed:', e)
    if O:
        P = [r for r in P if r.get('raw') not in O] + list(O.values())
        from collections import Counter
        print('official injury report:', len(O), 'players', dict(Counter(v['status'] for v in O.values())), '| modified', omod, flush=True)
    new = dict(updated_utc=time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()), page_modified=mod, source=URL, players=P,
               **({'official_url': ourl, 'official_modified': omod} if O else {}))
    if old and old.get('players') == P and old.get('page_modified') == mod and old.get('official_modified') == new.get('official_modified'): print('injury report: no change'); sys.exit(0)
    with open(OUT, 'w', encoding='utf-8') as fh: json.dump(new, fh, ensure_ascii=False, separators=(',', ':'))
    from collections import Counter
    print('injury report:', len(P), 'players,', dict(Counter(p['status'] for p in P)), '| matched to site players', sum(1 for p in P if p.get('raw')), '| page modified', mod)
