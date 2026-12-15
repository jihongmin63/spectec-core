import argparse,difflib,json,pathlib
P=pathlib.Path(__file__).resolve().parent;O=P.parent;R=O.parents[2]
s=json.loads((O/'summary.json').read_text());assert s['combined_counts']=={'TRUE':395,'FALSE':1,'UNKNOWN':2}
path=R/'paper/sections/case-study.tex';before=(O/'baseline/case-study.tex').read_text();current=path.read_text();assert current==before,'Unexpected intervening paper edit'
a='''We reviewed clause overlaps, feasible premises, and branch joinability,
then subjected the table and selected evidence to an adversarial Claude
review and addressed its nine findings through local checks.
The resulting arguments and interpreter traces are not machine-checked
proof certificates.
% SOURCE: evidence/2026-12-15-confluence-audit/{summary,results,verification}.json;
% claude-adversarial-review/{coverage,findings}.json and dispositions.md.'''
b='''We reviewed clause overlaps, feasible premises, and branch joinability.
The initial table and selected evidence underwent an adversarial Claude
review, whose nine findings were addressed through local checks.
We then reanalysed all 80 initially unresolved definitions (77 groups)
from the original rules and builtin implementations, followed by independent
local cross-review of every group. This established 78 additional
\\texttt{TRUE} judgments while retaining two \\texttt{UNKNOWN}s.
The resulting arguments and interpreter traces are not machine-checked
proof certificates.
% SOURCE: evidence/2026-12-15-confluence-unknown-reanalysis/
% {summary,results,combined-results,verification}.json and reviews/;
% initial review: evidence/2026-12-15-confluence-audit/claude-adversarial-review/.'''
assert before.count(a)==1;after=before.replace(a,b)
for a,b in [('\\texttt{YES} & 275 & 0 & 27','\\texttt{YES} & 301 & 0 & 1'),('\\texttt{MAYBE} & 42 & 1 & 53','\\texttt{MAYBE} & 94 & 1 & 1'),('Total & 317 & 1 & 80','Total & 395 & 1 & 2')]:
 assert after.count(a)==1;after=after.replace(a,b)
a='''The 80 unresolved judgments include unproved contracts for map and
numeric helpers, hidden state in fresh-name generation, and tie ordering
in priority selection.
They are not 80 detected defects.
In particular, the 27 unresolved \\texttt{YES} cases are not established
false positives: CRC success checks critical pairs, whereas this audit
must also discharge the source-call domain and helper dependencies.
Likewise, the 53 unresolved \\texttt{MAYBE} cases are not negative assertions.'''
b='''The reanalysis covers raw maps with duplicate keys and numeric values
with zero widths or out-of-range payloads; it does not restrict inputs to
values produced by accepted P4 programs. The original map conversion
retains the last binding of each key, and the numeric proofs include
partial operations and failed premises. These implementation contracts
support the source-call arguments; they do not establish preservation
by the generated rewrite helpers or global CTRS confluence.

The two unresolved definitions remain in the 398-definition denominator.
For \\texttt{\\$fresh\\_typeIds} (CRC \\texttt{YES}), the original interpreters
produce the same sequence from the same initial counter using their fixed
evaluation order, but the source-call treatment of hidden state and
reduction scheduling remains to be specified. Different initial counters
are not a same-input counterexample, and no alpha-equivalence quotient
is assumed. For \\texttt{\\$select\\_action} (CRC \\texttt{MAYBE}), the multiple-match
case calls the declared but unimplemented \\texttt{\\$sort\\_} builtin;
its intended contract, including equal-priority ordering, is unresolved.
Neither judgment asserts nonconfluence or a detected P4 defect.
% SOURCE: evidence/2026-12-15-confluence-unknown-reanalysis/batches/
% {maps,numeric,other}/evidence.md; other/runtime/{fresh,sort}-*.log.'''
assert after.count(a)==1;after=after.replace(a,b)
(P/'case-study.proposed.tex').write_text(after)
(P/'case-study.diff').write_text(''.join(difflib.unified_diff(before.splitlines(True),after.splitlines(True),fromfile='baseline/case-study.tex',tofile='paper/sections/case-study.tex')))
if '--apply' in __import__('sys').argv:path.write_text(after)
print('Applied' if '--apply' in __import__('sys').argv else 'Prepared',len(after),'characters; original scope and denominator retained')
