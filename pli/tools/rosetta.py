#!/usr/bin/env python3
"""Fetch Rosetta Code's PL/I solutions into ~/refs/pli/rosetta.

Each task page's ==PL/I== section (and PL/I-80, PL/M excluded) is cut
out; every <syntaxhighlight lang="pli"> (or <lang pli>) block in it
becomes TASK-N.pli.  Fetches slowly, skips pages already fetched."""
import json, os, re, sys, time, urllib.parse, urllib.request
OUT = os.path.expanduser('~/refs/pli/rosetta')
API = 'https://rosettacode.org/w/api.php'
UA = {'User-Agent': 'corpus-fetch/1.0'}

def get(params):
    params['format'] = 'json'
    url = API + '?' + urllib.parse.urlencode(params)
    for tries in range(5):
        try:
            with urllib.request.urlopen(
                    urllib.request.Request(url, headers=UA), timeout=60) as r:
                return json.load(r)
        except Exception as e:
            print('retry', e, file=sys.stderr); time.sleep(5 * (tries + 1))
    raise SystemExit('gave up on ' + url)

def titles(cat):
    p = {'action': 'query', 'list': 'categorymembers',
         'cmtitle': cat, 'cmlimit': '500', 'cmnamespace': '0'}
    while True:
        d = get(dict(p))
        for m in d['query']['categorymembers']:
            yield m['title']
        if 'continue' not in d: break
        p.update(d['continue'])

def slug(t):
    return re.sub(r'[^A-Za-z0-9]+', '_', t).strip('_')

HEAD = re.compile(r'^==\s*\{\{header\|([^}]*)\}\}.*?==\s*$', re.M)
CODE = re.compile(r'<(?:syntaxhighlight|lang)\s+(?:lang=)?"?'
                  r'(?:pli|pl/i|pl1)(?:-80)?"?[^>]*>'
                  r'(.*?)</(?:syntaxhighlight|lang)>', re.S | re.I)

def main():
    os.makedirs(OUT, exist_ok=True)
    done = os.path.join(OUT, '.done')
    seen = set(open(done).read().split('\n')) if os.path.exists(done) else set()
    ts = sorted(set(titles('Category:PL/I')) |
              set(titles('Category:PL/I-80')))
    print(len(ts), 'tasks', file=sys.stderr)
    for t in ts:
        if t in seen: continue
        d = get({'action': 'parse', 'page': t, 'prop': 'wikitext'})
        text = d.get('parse', {}).get('wikitext', {}).get('*', '')
        heads = list(HEAD.finditer(text))
        n = 0
        for i, h in enumerate(heads):
            lang = h.group(1).strip().upper()
            if lang not in ('PL/I', 'PL/I-80'): continue
            pre = '' if lang == 'PL/I' else 'pli80-'
            end = heads[i+1].start() if i + 1 < len(heads) else len(text)
            for m in CODE.finditer(text[h.end():end]):
                n += 1
                with open(os.path.join(OUT, '%s%s-%d.pli' % (pre, slug(t), n)),
                          'w') as f:
                    f.write(m.group(1).strip('\n') + '\n')
        with open(done, 'a') as f: f.write(t + '\n')
        print(n, t, file=sys.stderr)
        time.sleep(1)

main()
