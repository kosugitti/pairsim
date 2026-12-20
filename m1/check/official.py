# m-1gp.com の過去大会アーカイブ(文字で点が載っている年)を読み，CSV・Wikipedia と突き合わせる
import re, csv, os, sys, json, unicodedata
sys.argv = ['x']
exec(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'compare.py')).read().split("w = csv.writer(sys.stdout)")[0])
O = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'official')
def txt(f): return open(f'{O}/{f}.txt').read()
def n2(s): return norm(s).replace('｜', 'ー').replace('|', 'ー')

official = {}  # year -> {'judges': [names] or None, 'acts': {act: [scores]}, 'tot': {act: total}}
# 形式1: 2005-2007, 2010(見出しの名前が1字ずつ空いている)
for y, f in [(2005, 'f2005'), (2006, 'f2006'), (2007, 'f2007'), (2010, 'idx2010')]:
    s = unicodedata.normalize('NFKC', txt(f))
    s = s[s.find('■決勝'):]
    s = s[:s.find('■ は最終決戦')]
    s = s[s.find('得点') + 2:] if y != 2010 else s
    cjs = sorted({k for a in csvd[y].values() for k in a})
    names = [unicodedata.normalize('NFKC', a) for a in csvd[y]]
    ms = {a: re.search(re.escape(a) + r' (\d{2,3} ){7}', s + ' ') for a in names}
    pos = sorted((m.start(), a) for a, m in ms.items() if m)
    hj = n2(s[:pos[0][0]])
    judges = [j for p, j in sorted((hj.find(n2(H[k])), H[k]) for k in cjs if hj.find(n2(H[k])) >= 0)]
    accts, tot = {}, {}
    for p, a in pos:
        v = [int(x) for x in s[p + len(a):].split()[:8]]
        if y == 2010: tot[a] = v[-1]; v = v[:-1]
        else: tot[a] = v[0]; v = v[1:]
        accts[a] = v
    official[y] = {'judges': judges, 'acts': accts, 'tot': tot}
# 形式2: 2015-2019(「組 合計 名前 点 …」)
for y, f in [(2015, '2015_schedule_final_index.html'), (2016, '2016_final_index.html'), (2017, 'idx2017'), (2018, 'idx2018'), (2019, 'idx2019'), (2020, 'idx2020')]:
    s = txt(f)
    s = s[s.find('総合得点') + 4:]
    nj = len(wiki[y][0])
    pat = r'(\S+(?: \S+)??) (\d{3}) ' + ' '.join([r'(\D+?) (\d{2,3})'] * nj)
    accts, tot, judges = {}, {}, None
    for m in re.finditer(pat, s):
        g = m.groups()
        act = g[0]; names = [g[2 + 2 * i].strip() for i in range(nj)]; sc = [int(g[3 + 2 * i]) for i in range(nj)]
        if act in accts: break
        accts[act] = sc; tot[act] = int(g[1]); judges = judges or names
    official[y] = {'judges': judges, 'acts': accts, 'tot': tot}
# 形式3: 2022-2025(「順位 組 NNN点 点…」・審査員の並びは画像)
for y, f in [(2022, 'idx2022'), (2023, 'idx2023'), (2024, 'idx2024'), (2025, 'idx2025')]:
    s = txt(f)
    s = s[s.find('ファーストラウンド'):]
    nj = len(wiki[y][0])
    accts, tot = {}, {}
    for m in re.finditer(r'\d{1,2} (\S+?) (\d{3})点 ((?:\d{2,3} ?){%d})' % nj, s):
        accts[m.group(1)] = [int(x) for x in m.group(3).split()]; tot[m.group(1)] = int(m.group(2))
    official[y] = {'judges': None, 'acts': accts, 'tot': tot}

def judge_to_csv(y, name, cjs):
    t = re.split(r'[ ・]', name)[-1]
    cand = [k for k in cjs if H[k] == t] or [k for k in cjs if H[k] == name] or [k for k in cjs if t in H[k]]
    return cand[0] if len(cand) == 1 else None

out, notes = [], []
for y in sorted(official):
    o = official[y]
    wj, wsc, wtot = wiki[y]
    # 公式の中で和と合計の検算
    for a, v in o['acts'].items():
        if sum(v) != o['tot'][a]: notes.append(f'{y} 公式 {a}: 点の和 {sum(v)} ≠ 合計 {o["tot"][a]}')
    if len(o['acts']) != len(wsc): notes.append(f'{y} 公式から読めた組数 {len(o["acts"])} / Wikipedia {len(wsc)}')
    wkey = {norm(k): k for k in wsc}
    cy = csvd.get(y, {})
    ckey = {norm(k): k for k in cy}
    cjs = sorted({k for a in cy.values() for k in a if H[k] not in FAMILY})
    for a, v in o['acts'].items():
        wa = wkey.get(norm(a)); ca = ckey.get(norm(a))
        if wa is None: notes.append(f'{y} 公式の組 {a} が Wikipedia にない'); continue
        if o['judges']:
            # 名前で対応
            wnames = wj
            for i, jn in enumerate(o['judges']):
                k = judge_to_csv(y, jn, cjs)
                # Wikipedia の列: 同じ CSV 名に対応する列
                wi = [ii for ii, wn in enumerate(wnames) if judge_to_csv(y, wn, cjs) == k] if k is not None else []
                wv = wsc[wa][wi[0]] if len(wi) == 1 else None
                cv = cy.get(ca, {}).get(k) if (ca and k is not None) else None
                cv = int(float(cv)) if cv is not None else None
                if k is None: notes.append(f'{y} 公式の審査員 {jn} を CSV に対応づけられない'); continue
                if cv != v[i] or wv != v[i]:
                    out.append((y, a, H[k], cv, wv, v[i]))
        else:
            # 並びで対応(Wikipedia の列の並びを仮定し，行が一致するかで確かめる)
            if wsc[wa] != v:
                for i, (wv, ov) in enumerate(zip(wsc[wa], v)):
                    if wv != ov: out.append((y, a, f'(列{i+1}: Wikipedia の {wj[i]})', None, wv, ov))
            # CSV は Wikipedia 経由の対応(compare.py の結果)を使う
    official[y]['n'] = len(o['acts'])

w = csv.writer(sys.stdout)
w.writerow(['year', 'act', 'judge', 'csv', 'wikipedia', 'official'])
for r in out: w.writerow(r)
print('---notes'); [print(n) for n in notes]
print('---official years', {y: (official[y]['n'], official[y]['judges']) for y in official})
