"""Winner League injury news: scans the basketball news of Walla, ynet and sport5 for reports on league players
(injured, out, doubtful, back in the squad, personal reasons, coach's decision, released) -> docs/winner/news_inj.json.
Each article is read once (cm/data/news/seen.json). A player is matched only if his full name is in the article; after
that his surname alone counts too (if no other player named in it shares it).
How long a report holds: a long absence (weeks / months / surgery) for the period it gives (default 6 weeks); anything
else until his team's next game after the article. A later article on the same player replaces it.
The site shows these as notes on the player card only (they do not exclude anyone)."""
import concurrent.futures as cf, html, json, os, re, sys, time, urllib.request
from datetime import datetime, timedelta, timezone
from zoneinfo import ZoneInfo
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(ROOT, 'docs', 'winner', 'news_inj.json')
SEEN = os.path.join(ROOT, 'cm', 'data', 'news', 'seen.json')
IL = ZoneInfo('Asia/Jerusalem')
UA = {'User-Agent': 'Mozilla/5.0 (Windows NT 10.0; Win64; x64)', 'Accept': 'text/html'}
KEEP_DAYS = 45

def get(u):
    for k in range(2):
        try:
            with urllib.request.urlopen(urllib.request.Request(u, headers=UA), timeout=30) as r: return r.read().decode('utf-8', 'ignore')
        except Exception as e: err = e; time.sleep(2)
    print('not read:', u, err, flush=True); return ''
clean = lambda s: re.sub(r'\s+', ' ', html.unescape(re.sub(r'<[^>]+>', ' ', s))).strip()

def article_links():
    L = {}
    w = get('https://sports.walla.co.il/category/151') + get('https://sports.walla.co.il/category/376')
    for m in set(re.findall(r'(?:sports\.walla\.co\.il)?/item/(\d{7})', w)): L['https://sports.walla.co.il/item/' + m] = 'וואלה'
    y = get('https://www.ynet.co.il/sport/israelibasketball')
    for m in set(re.findall(r'sport/israelibasketball/article/([a-z0-9]+)', y)): L['https://www.ynet.co.il/sport/israelibasketball/article/' + m] = 'ynet'
    s = get('https://www.sport5.co.il/')
    for f, d in set(re.findall(r'articles\.aspx\?FolderID=(283|405)&(?:amp;)?docID=(\d+)', s)):
        L[f'https://www.sport5.co.il/articles.aspx?FolderID={f}&docID={d}'] = 'ספורט 5'
    return L

def parse_article(u, s):
    """(published utc iso, title, body text) or None when it is not a basketball article"""
    title = clean((re.findall(r'<title>(.*?)</title>', s, re.S) or [''])[0])
    if 'walla' in u:
        crumbs = re.findall(r'"name":"([^"]+)"', (re.findall(r'"BreadcrumbList".*?\]', s, re.S) or [''])[0])
        if not any('כדורסל' in c or 'יורוליג' in c for c in crumbs): return None
        d = (re.findall(r'og:published_time" content="([^"]+)"', s) or [None])[0]
        dt = datetime.strptime(d, '%Y-%m-%d %H:%M').replace(tzinfo=IL) if d else None
        body = ' '.join(clean(p) for p in re.findall(r'<p\b[^>]*>(.*?)</p>', s, re.S))
    else:
        d = (re.findall(r'"datePublished"\s*:\s*"([^"]+)"', s) or re.findall(r'article:published_time" content="([^"]+)"', s) or [None])[0]
        dt = datetime.fromisoformat(d.replace('Z', '+00:00')) if d else None
        m = re.search(r'"articleBody"\s*:\s*"((?:[^"\\]|\\.)*)"', s)
        try: body = clean(json.loads('"' + m.group(1) + '"')) if m else ''
        except Exception: body = clean(m.group(1)) if m else ''
        desc = clean((re.findall(r'"description"\s*:\s*"((?:[^"\\]|\\.)*)"', s) or [''])[0])
        body = desc + '. ' + body
    if not dt or not body: return None
    return dt.astimezone(timezone.utc).strftime('%Y-%m-%dT%H:%M:%SZ'), title[:140], body

HB = r'(?<![א-ת])'; HE = r'(?![א-ת])'
# a Hebrew word can carry prefix letters (ש, ו, ה, ב, ל, מ, כ): שנעדר, שחזר, והפצוע
def rx(*w): return re.compile(HB + '[ושהבלמכ]{0,2}(?:' + '|'.join(w) + ')' + HE)
R_BACK = rx('ישוב\\s+(?:\\S+\\s+)?לפרקט', 'יחזור\\s+(?:\\S+\\s+)?לפרקט', 'חוזר לסגל', 'יחזור לסגל', 'חזר לסגל', 'שב לסגל', 'ישוב לסגל', 'נרשם להתמודדות', 'כשיר לשחק', 'צפוי לחזור', 'יחזור לשחק', 'חוזר לפרקט', 'שב מפציעה', 'חזר מפציעה', 'חוזר מפציעה')
R_LEFT = rx('נפרדה מ\\S*', 'נפרדה', 'שחרורו', 'שוחרר', 'עוזב', 'עזב את')
R_OUT = rx('ייעדר', 'יעדר', 'נעדר', 'לא ישחק', 'יחמיץ', 'לא נכלל', 'לא ייכלל', 'מחוץ לסגל', 'לא יעמוד לרשות\\S*', 'הושבת', 'משביתה', 'משבית', 'לא יצטרף', 'לא יצטרפו', 'לא יעלה על הפרקט', 'לא יופיע', 'נשאר בארץ', 'נשארו בארץ', 'לא יוכל', 'לא יוכלו', 'למעט', 'להסתדר (?:בלי|ללא)', 'בלעדי\\S*')
R_DOUBT = rx('בספק', 'בסימן שאלה', 'לא כשיר לחלוטין', 'לא בטוח', 'ספק אם', 'נחוש לשחק', 'יוחלט')
R_INJ = rx('נפצע', 'פציעה', 'פציעתו', 'מפציעה', 'בפציעה', 'פצוע', 'הפצוע', 'ניתוח', 'קרע', 'נקע', 'מתיחה', 'שבר', 'MRI', 'בחימום', 'נפגע')
R_LONG = rx('שבועות', 'שבועיים', 'חודש', 'חודשים', 'חודשיים', 'ניתוח', 'עד סוף העונה', 'לשארית העונה', 'לתקופה ארוכה', 'ממושכת')
R_PERS = rx('סיבות אישיות', 'מסיבות אישיות', 'משפחתיות', 'אישיים')
R_COACH = rx('החלטה מקצועית', 'מקצועית של המאמן', 'רקע מקצועי', 'החלטת המאמן')
R_PAST = rx('החמיץ', 'נעדר בחודש', 'נעדר בשבועות', 'נעדר מ\\S*', 'אחרי היעדרות', 'לאחר היעדרות', 'לא שיחק')
R_NOBACK = re.compile(r'לא\s+(?:צפוי\s+|אמור\s+)?(?:לחזור|יחזור|ישוב|חוזר|לשוב)')
def classify(c):
    """status of one sentence, or None"""
    if R_LEFT.search(c) and not R_INJ.search(c): return 'left'
    if R_NOBACK.search(c): return 'out'
    if R_BACK.search(c): return 'back'
    out = R_OUT.search(c) and not R_PAST.search(c)
    if out and R_PERS.search(c): return 'personal'
    if out and R_COACH.search(c): return 'coach'
    if R_COACH.search(c): return 'coach'
    if R_DOUBT.search(c) and (R_INJ.search(c) or 'ספק' in c or 'כשיר' in c): return 'doubtful'
    if out and R_LONG.search(c) and R_INJ.search(c): return 'out_long'
    if out: return 'out'
    if R_INJ.search(c) and not R_PAST.search(c): return 'injured'
    return None
PRI = {'left': 6, 'out_long': 5, 'back': 4, 'out': 3, 'personal': 3, 'coach': 3, 'doubtful': 2, 'injured': 1}
def weeks_of(c):
    m = re.search(r'(\d+)\s*(?:עד\s*\d+\s*)?שבועות', c)
    if m: return int(m.group(1))
    if re.search('שבועיים', c): return 2
    m = re.search(r'(\d+)\s*חודשים', c)
    if m: return 4 * int(m.group(1))
    if re.search('חודשיים', c): return 8
    if re.search('חודש וחצי', c): return 6
    if re.search(HB + 'חודש' + HE, c): return 4
    if re.search('עד סוף העונה|לשארית העונה', c): return 26
    return 6

def scan(body, players):
    """[(player, status, sentence, weeks)] for the players the article names. In a sentence that names several players,
    each one gets the status of the words right after his name (a Hebrew relative clause follows the name), or else
    right before it; players listed together ("X, Y ו-Z ייעדרו") share it."""
    named = [p for p in players if p['name'] in body]
    if not named: return []
    sur = {}
    for p in named: sur.setdefault(p['name'].split()[-1], []).append(p)
    pats = []
    for p in named:
        last = p['name'].split()[-1]
        alt = [re.escape(p['name'])] + ([re.escape(last)] if len(sur[last]) == 1 and len(last) > 2 else [])
        pats.append((p, re.compile(HB + '[ושהבלמכ]?(?:' + '|'.join(alt) + ')' + HE)))
    sents = [x.strip() for x in re.split(r'(?<=[.!?])\s+|\s+שתף ב\s', body) if 15 < len(x.strip()) < 600]
    res = {}
    for c in sents:
        occ = sorted((m.start(), m.end(), p['name'], p) for p, rg in pats for m in rg.finditer(c))
        if not occ: continue
        occ2 = []   # drop a surname hit inside a full-name hit
        for o in occ:
            if occ2 and o[0] < occ2[-1][1]: continue
            occ2.append(o)
        runs = []   # names listed together
        for o in occ2:
            if runs and re.fullmatch(r'[\s,]*(?:ו-?|-)?\s*', c[runs[-1][-1][1]:o[0]]): runs[-1].append(o)
            else: runs.append([o])
        for i, run in enumerate(runs):
            pre = c[runs[i - 1][-1][1] if i else 0:run[0][0]]
            pre = ' '.join(pre.split()[-4:])   # only the words right before his name
            post = c[run[-1][1]:runs[i + 1][0][0] if i + 1 < len(runs) else len(c)]
            post = re.split(r',?\s+(?:ואילו|בעוד|אך|אבל|לעומת זאת)\s|[;:]', post)[0]   # his own clause only
            st = classify(post)
            if st in (None, 'injured'):
                stp = classify(pre + ' ' + post) if st else classify(pre)
                st = stp or st
            if not st: continue
            for o in run:
                p = o[3]; k = (p['name'], p['team']); old = res.get(k)
                if not old or PRI[st] > PRI[old[1]]: res[k] = (p, st, c[:300], weeks_of(pre + post) if st == 'out_long' else None)
    return list(res.values())

def next_game_after(team, t, sched):
    gs = sorted(g['utc'] for g in sched if team in (g['home'], g['away']) and g['utc'] > t)
    return gs[0] if gs else None

if __name__ == '__main__':
    D = json.load(open(os.path.join(ROOT, 'docs', 'winner', 'data.json')))
    players = [dict(name=p['name'], raw=p['raw'], team=p['team']) for p in D['players'] if len(p['name'].split()) >= 2]
    sched = json.load(open(os.path.join(ROOT, 'docs', 'winner', 'live.json'))).get('schedule') or []
    seen = {}
    if os.path.exists(SEEN):
        with open(SEEN) as fh: seen = json.load(fh)
    now = datetime.now(timezone.utc); nows = now.strftime('%Y-%m-%dT%H:%M:%SZ')
    links = article_links(); new = [u for u in links if u not in seen]
    print('injury news:', len(links), 'articles listed,', len(new), 'new', flush=True)
    def one(u):
        s = get(u); a = parse_article(u, s) if s else None
        if not a: return u, dict(src=links[u], date=None, f=[])
        d, title, body = a
        return u, dict(src=links[u], date=d, title=title, f=[dict(raw=p['raw'], team=p['team'], name=p['name'], status=st, note=c, weeks=w) for p, st, c, w in scan(body, players)])
    with cf.ThreadPoolExecutor(6) as ex:
        for u, r in ex.map(one, new): r['read'] = nows; seen[u] = r
    cut = (now - timedelta(days=KEEP_DAYS)).strftime('%Y-%m-%dT%H:%M:%SZ')
    seen = {u: r for u, r in seen.items() if (r.get('date') or r['read']) >= cut}
    os.makedirs(os.path.dirname(SEEN), exist_ok=True)
    with open(SEEN, 'w', encoding='utf-8') as fh: json.dump(seen, fh, ensure_ascii=False, separators=(',', ':'))
    # the newest report on each player decides (the strongest status within one article)
    latest = {}
    for u, r in seen.items():
        for f in r['f']:
            k = (f['raw'], f['team']); o = latest.get(k)
            # a newer article replaces an older one, except a bare "injured" mention after a clearer status
            if not o or (r['date'] > o['date'] and (f['status'] != 'injured' or o['status'] in ('injured', 'back'))) \
                    or (r['date'] == o['date'] and PRI[f['status']] > PRI[o['status']]):
                latest[k] = dict(f, date=r['date'], url=u, src=r['src'], title=r.get('title', ''))
    out = []
    for f in latest.values():
        if f['status'] == 'out_long': until = (datetime.fromisoformat(f['date'].replace('Z', '+00:00')) + timedelta(weeks=f['weeks'] or 6)).strftime('%Y-%m-%dT%H:%M:%SZ')
        else:
            g = next_game_after(f['team'], f['date'], sched)
            until = (datetime.fromisoformat(g.replace('Z', '+00:00')) + timedelta(hours=3)).strftime('%Y-%m-%dT%H:%M:%SZ') if g else None
        if f['status'] == 'back': until = min(until or nows, (datetime.fromisoformat(f['date'].replace('Z', '+00:00')) + timedelta(days=4)).strftime('%Y-%m-%dT%H:%M:%SZ'))
        if until and until > nows: out.append(dict(f, until=until))
    out.sort(key=lambda f: f['date'], reverse=True)
    with open(OUT, 'w', encoding='utf-8') as fh:
        json.dump(dict(updated_utc=nows, players=out), fh, ensure_ascii=False, separators=(',', ':'))
    from collections import Counter
    print('injury news:', len(out), 'current reports', dict(Counter(f['status'] for f in out)), flush=True)
    for f in out: print(' ', f['name'], '|', f['status'], '|', f['date'][:10], f['src'], '|', f['note'][:110])
