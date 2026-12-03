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
    new = dict(updated_utc=time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()), page_modified=mod, source=URL, players=P)
    if old and old.get('players') == P and old.get('page_modified') == mod: print('injury report: no change'); sys.exit(0)
    with open(OUT, 'w', encoding='utf-8') as fh: json.dump(new, fh, ensure_ascii=False, separators=(',', ':'))
    from collections import Counter
    print('injury report:', len(P), 'players,', dict(Counter(p['status'] for p in P)), '| matched to site players', sum(1 for p in P if p.get('raw')), '| page modified', mod)
