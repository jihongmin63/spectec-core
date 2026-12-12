#!/usr/bin/env python3
"""Make source-<n>-unstarted: a prepared, never-run source for run_confluence_now.py.

Copies TEMPLATE (remeasure-69145b19/source-112-unstarted: slot and memory policy, the
69145b19 spec copy, manifest) and replaces its symbol list with every symbol of the jobs
feeddiff/feeds.tsv marks changed, in the paper's termination order (ORDER config.json).
Sizes come from `verify slice --list-symbols` of 69145b19 (SIZES). Paths inside the
template's config are rewritten to the new directory. Nothing is run.
"""
import csv, json, shutil, sys
from datetime import datetime, timezone, timedelta
from pathlib import Path

template, feeds, order, sizes_path, out = map(Path, sys.argv[1:6])
changed = {s for r in csv.DictReader(feeds.open(), delimiter='\t') if r['changed'] == 'yes'
           for s in r['symbols'].split(',')}
paper_order = json.loads(order.read_text())['symbols']
symbols = [s for s in paper_order if s in changed]
assert set(symbols) == changed, changed - set(symbols)
sizes = dict(line.split('\t') for line in sizes_path.read_text().splitlines() if line)
out.mkdir()
shutil.copytree(template/'spec', out/'spec')
shutil.copy2(template/'manifest.json', out/'manifest.json')
text = (template/'config.json').read_text().replace(str(template.resolve()), str(out.resolve()))
config = json.loads(text)
config['symbols'] = symbols
(out/'config.json').write_text(json.dumps(config, indent=2) + '\n')
(out/'symbols.tsv').write_text(''.join(f'{s}\t{sizes[s]}\n' for s in symbols))
now = datetime.now(timezone(timedelta(hours=9))).isoformat(timespec='seconds')
(out/'NOT-RUN.txt').write_text(
    '이 디렉터리는 실행하지 않는다. 합류성 재측정(run_confluence_now.py)의 --source로만 쓴다'
    f'(명세, {len(symbols)}심볼 목록, 슬롯 정책). {template.name}를 본떠 {now}에 만들었다.\n')
print(len(symbols), 'symbols')
