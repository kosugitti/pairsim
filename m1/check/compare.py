# Wikipedia の各大会の「得点詳細」表と先生の M1score2024.csv を審査員×組で突き合わせる
import json, re, csv, unicodedata, os, sys
W = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'wiki')

def clean(c):
    c = re.sub(r'\{\{Display none\|[^}]*\}\}', '', c)
    c = re.sub(r'\{\{Color\|[^|}]*\|([^}]*)\}\}', r'\1', c)
    c = re.sub(r'\{\{Efn2?\|.*?\}\}', '', c)
    c = re.sub(r'<ref[^>]*/>|<ref.*?</ref>', '', c)
    c = re.sub(r'\[\[(?:[^|\]]*\|)?([^\]]*)\]\]', r'\1', c)
    c = c.replace("'''", '').replace("''", '')
    c = re.sub(r'<br\s*/?>', '', c)
    if re.match(r'^\s*(rowspan|colspan|style)[^|]*\|', c):
        c = c.split('|', 1)[1]
    return c.strip()

def num(x):
    m = re.search(r'(\d+)\s*$', x)
    if not m: raise ValueError(repr(x))
    if x.strip() != m.group(1): print('NOTE cell', repr(x), CUR, file=sys.stderr)
    return int(m.group(1))

def norm(s):
    s = s.replace('&nbsp;', ' ').replace('ゑ', 'え')
    return re.sub(r'[\s・･.\-‐－]', '', unicodedata.normalize('NFKC', s))

def tables(text, year=None):
    """(year, caption, header, rows) を返す"""
    out = []
    for m in re.finditer(r'\{\|(.*?)\n\|\}', text, re.S):
        body = m.group(1)
        cap = re.search(r'\|\+([^\n]*)', body)
        if not cap or '得点詳細' not in cap.group(1) or '得票' in cap.group(1):
            continue
        rows = re.split(r'\n\|-[^\n]*', body)
        parsed = []
        for r in rows:
            cells = []
            for line in r.split('\n'):
                line = line.strip()
                if not line or line.startswith('|+') or line.startswith('{|') or not line[0] in '|!':
                    continue
                kind = line[0]
                parts = re.split(r'\|\||!!', line[1:])
                cells += [(kind, clean(p)) for p in parts]
            if cells:
                parsed.append(cells)
        hdr = [c for row in parsed if row[0][0] == '!' and not row[0][1].isdigit() for k, c in row]
        data = [[c for k, c in row] for row in parsed if row[0][0] == '!' and row[0][1].isdigit()]
        out.append((m.start(), cap.group(1), hdr, data))
    return out

CUR = 'main'
wiki = {}  # year -> (judges, {act: [scores]}, totals)
main = json.load(open(f'{W}/main.json'))['parse']['wikitext']
secs = [(int(y), m.start()) for m in re.finditer(r'=== 第\d+回（(\d{4})年） ===', main) for y in [m.group(1)]]
for pos, cap, hdr, data in tables(main):
    y = max([yy for yy, p in secs if p < pos], default=None)
    if y is None or y > 2010: continue
    nj = 7
    judges = hdr[-nj:]
    wiki[y] = (judges, {r[1]: [num(x) for x in r[-nj:]] for r in data}, {r[1]: num(r[2]) for r in data})
for y in list(range(2015, 2026)):
    CUR = y
    t = json.load(open(f'{W}/{y}.json'))['parse']['wikitext']
    tb = [x for x in tables(t) if 'ファースト' in x[1] or '決勝' in x[1]]
    pos, cap, hdr, data = tb[0]
    judges = hdr[3:]
    nj = len(judges)
    wiki[y] = (judges, {r[1]: [num(x) for x in r[3:3 + nj]] for r in data}, {r[1]: num(r[2]) for r in data})

# 先生の CSV
src = os.path.expanduser('~/Library/CloudStorage/Dropbox/MobileTemp/M1analyse/M1score2024.csv')
rows = list(csv.reader(open(src, encoding='utf-8')))
H = rows[0]
csvd = {}  # (year, act) -> {judgecolindex: value}
for r in rows[1:]:
    y = 2000 + int(r[0])
    csvd.setdefault(y, {})[r[1]] = {k: r[k] for k in range(3, len(H)) if r[k] not in ('.', '', '999')}

FAMILY = {'小杉考司', '小杉倫世'}
issues, notes = [], []
for y in sorted(wiki):
    if y == 2025: continue
    wj, wsc, wtot = wiki[y]
    cy = csvd.get(y, {})
    # 審査員の対応: 完全一致→部分一致(唯一)
    cjs = sorted({k for a in cy.values() for k in a if H[k] not in FAMILY})
    jmap = {}
    for i, j in enumerate(wj):
        cand = [k for k in cjs if H[k] == j] or [k for k in cjs if j in H[k] or H[k] in j]
        if j == '哲夫' and y == 2015: cand = [k for k in cjs if H[k] == '哲夫']
        if j in ('佐藤',) : cand = [k for k in cjs if H[k] == '佐藤哲夫']
        if len(cand) == 1: jmap[i] = cand[0]
        else: notes.append(f'{y} 審査員の対応がつかない: Wikipedia「{j}」候補={[H[k] for k in cand]}')
    for k in cjs:
        if k not in jmap.values(): notes.append(f'{y} CSV の審査員「{H[k]}」(列{k+1})が Wikipedia の表にない')
    # 組の対応
    amap = {}
    for wa in wsc:
        cand = [ca for ca in cy if norm(ca) == norm(wa)]
        if len(cand) == 1: amap[wa] = cand[0]
        else: notes.append(f'{y} 組の対応がつかない: Wikipedia「{wa}」')
    for ca in cy:
        if ca not in amap.values(): notes.append(f'{y} CSV の組「{ca}」が Wikipedia の表にない')
    for wa, ca in amap.items():
        if sum(wsc[wa]) != wtot[wa]:
            notes.append(f'{y} Wikipedia 内で {wa} の和 {sum(wsc[wa])} と得点計 {wtot[wa]} が合わない')
        csum = sum(int(float(cy[ca][k])) for k in jmap.values() if k in cy[ca])
        if y > 2001 and csum != wtot[wa]:
            notes.append(f'{y} {ca}: CSV の9人(またはその年の人数)の和 {csum} ≠ 得点計 {wtot[wa]}(差 {csum - wtot[wa]:+d})')
        for i, k in jmap.items():
            cv = cy[ca].get(k)
            wv = wsc[wa][i]
            if cv is None or int(float(cv)) != wv:
                issues.append((y, ca, H[k], cv if cv is not None else '(空)', wv))

w = csv.writer(sys.stdout)
w.writerow(['year', 'act', 'judge', 'csv', 'wikipedia'])
for i in issues: w.writerow(i)
print('---notes')
for n in notes: print(n)
print('---checked', {y: (len(wiki[y][1]), len(wiki[y][0])) for y in sorted(wiki)})
