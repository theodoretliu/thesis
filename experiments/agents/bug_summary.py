"""Summarize the output of bugs.py: python bug_summary.py results/bugs.jsonl"""

import json,sys,collections
rs=[json.loads(l) for l in open(sys.argv[1])]
def row(name,rs):
    bad=[r for r in rs if r['hidden']]; miss=[r for r in bad if not r['smoke']]; good=[r for r in rs if not r['hidden'] and not r['smoke']]
    shape=[r for r in miss if not r['hidden'].startswith('AssertionError')]
    print(f"{name:5} all={len(rs):3} break={len(bad):3} smoke-misses={len(miss):3} of-those-checker-rejects={sum(not r['ok'] for r in miss):3} | checker rejects of break={sum(not r['ok'] for r in bad)} | harmless={len(good)} checker-rejects={sum(not r['ok'] for r in good)}")
row('ALL',rs)
for t in dict.fromkeys(r['task'] for r in rs): row(t,[r for r in rs if r['task']==t])
print('\nmissed by both smoke and checker:')
for r in rs:
    if r['hidden'] and not r['smoke'] and r['ok']: print(' ',r['task'],r['change'],'|',r['hidden'][:90])
print('\nbreaks per run, smoke catches, checker accepts:')
for r in rs:
    if r['smoke'] and r['ok']: print(' ',r['task'],r['change'],'|',r['smoke'][:90])
print('\npass every test but rejected:')
for r in rs:
    if not r['hidden'] and not r['smoke'] and not r['ok']: print(' ',r['task'],r['change'],'|',r['error'][:130])
