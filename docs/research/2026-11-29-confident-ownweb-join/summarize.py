"""Render audited raw outcomes; never promote source confluence."""
from probe import OUT
import json
v=json.loads((OUT/'validation.json').read_text()); rows=v['runs']
lines=['# 자체 웹 실행 결과','', '모든 시간은 HTTP wall time이며 서버 CPU 시간이 아니다. 예산 120초. 원시 최상위 판정만 집계한다.','', '| 입력 | 판정 | 초 | JOIN 출력 | 입력/원시 응답 |','|---|---|---:|---|---|']
for r in rows:
 name=r['case'];stem=f"{name}-{r['budget_s']}"
 lines.append(f"| {name} | {r.get('audited_verdict',r['verdict'])} | {r['wall_s']:.3f} | {'확인' if r.get('join_echo') else '미확인'} | [ARI]({name}.ari) · [COPS]({name}.cops) · [응답]({stem}.txt) |")
lines+=['','`boundaries-all-valid`의 기대 판정 NO는 정상 질의 8개의 성립을 보여주는 probe 포크다. 다른 NO와 의미가 다르다.','`boundaries-*-invalid`의 기대 판정은 YES다. MAYBE는 해당 금지 질의의 차단을 확인하지 못한 것이다.','',f"기존 파일 {v['preserved_existing_files']}개 SHA-256 동일, 입력 쌍 {len(v['input_pairs_verified'])}개 규칙 AST 동일, 실행 {len(rows)}회 직렬."]
submitted={r['case'] for r in rows};unrun=[x['name'] for x in v['input_pairs_verified'] if x['name'] not in submitted]
lines+=['','## 작성했지만 외부 미실행인 입력','', ', '.join('`'+x+'`' for x in unrun) if unrun else '없음.']
(OUT/'results.md').write_text('\n'.join(lines)+'\n')
print('Rendered',len(rows),'runs;',len(unrun),'unsubmitted inputs')
