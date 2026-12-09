# 정렬 보존 JOIN 내보내기: 현재 계약

2026-11-28 현재 `confluence --external-out DIR`은 분석 슬라이스를 ARI
`(format CTRS join)`으로 내보낸다. 기본 `confluence`는 기존 MFE 경로다.
`--external-tool PATH`는 ARI를 stdin으로 받아 마지막 줄에 단독
`YES`/`NO`/`MAYBE`를 내는 실행기를 시험하는 진단 경로다. 아직 JOIN을 실제로
지원하는 로컬 배포본으로 검증하지 못했으므로, 이 경로의 결과는 항상
`UNVERIFIED-TOOL-*`이고 종료 코드는 실패다. 출력 파일에는 완전한 `.ari`,
`.stdout`, `.stderr`, `.meta`(실행 경로와 해시, 제한 시간, 실제 시간, 종료 상태,
판정)를 남긴다. 출력 디렉터리는 새 경로나 빈 디렉터리여야 한다. 파일명은
심볼명과 해시로 정한다. `--out`의 MFE TSV와 섞지 않는다.

## 2026-11-28 재개: MFE 성공 판정 차단

미바인딩 `=` 경고가 단순한 실행 경고에 그치지 않고, CRC에서 가능한
JOIN 분기를 `unfeasible`로 제거하는 반례를 확보했다. 사용자 승인에 따라
이 경고가 있는 단일·배치 MFE 결과는 양 축 `ERROR`로 처리한다. MFE 입력
모듈은 그대로이고, 일반 JOIN을 `:=`로 바꾸지 않는다. 경고 없는 다음
배치 입력의 YES/MAYBE는 유지한다. 기존 ‘기본 MFE 경로 유지’에는 이 판정
수용 수정이 예외로 추가됐다. 원시 실험·증명·재현 명령은
[연구 기록](../../../docs/research/2026-11-28-mfe-binder-soundness.md)에 있다.
외부 도구 통합 및 좁은 바인더/kind 번역은 여전히 미완료다.

### 전체 계와 슬라이스의 정렬 관계

기존 MFE는 출력에 쓰는 연산자 서명에 Text가 있을 때만 `List < Text`를
넣는다. 전체 `sig_rules`와 슬라이스의 선언 범위가 달라 이 변이 빠질 수
있음을 작은 `bzero -> bone` 슬라이스/별도 `cat` 규칙으로 재현했다.
`Sorted_view.global_subsorts`가 전체 계의 변을 따로 보존하고, exporter는
전체 계에 있는 변이 현재 MFE 슬라이스에서 빠졌으면 `UNSUPPORTED`로 거부한다.
MFE 출력에 변을 추가하거나 외부 파일의 문제를 몰래 바꾸지 않는다.

왜 필요한지 보여주는 이론적 예는 `g:Val->Val`, `X:Text`, `nil:List`에서
`g(X)->yes; a->p if g(nil)↓yes; a->q`다. `List<Text`가 있으면 `a`는 두
정규형으로 갈라지지만 이 관계를 빼면 첫 분기가 사라질 수 있다. 이 예를
실제 IL corpus에서 발화시켰다고 주장하지 않는다. 새 테스트가 실측한 것은
기존 복원 경로의 변 누락과 exporter의 거부 동작이다. 안전한 작은 슬라이스도
보수적으로 거부될 수 있으며, 이 검사는 일반 정렬 바인더 문제를 해결하지 않는다.

## 지원하는 정렬·조건 규칙

`Sorted_view`는 MFE와 동일한 전역 `sig_rules`에서 서명, 부분정렬 변,
규칙별 변수 정렬을 얻는다. 내보내기는 심볼의 유일한 arity와 서명, 비순환
부분정렬, 모든 변수 출현의 정렬 적합성, RHS의 sort 감소를 확인한다.
도구 입력은 회수된 전체 연산자 서명을 선언한다. 이는 작은 슬라이스에서
미사용 생성자를 없애 원래 가능한 치환을 누락하는 위험을 피하는 보수적인
선택이며, MFE의 `--prune-signature`보다 문제 크기가 커질 수 있다.
MFE가 규칙 없는 `isStuckHead`에 실제로 쓰는 `Val -> Val` 기본 서명만
명시적으로 허용한다. `owise`, 미복원 서명, sort 증가와 확장 한도 초과는
규칙·정렬을 포함한 진단으로 거부한다.

각 `S<T`에 직접 주입 기호를 두고 모든 `S<B<T` 합성에
`inj_B_T(inj_S_B(x)) -> inj_S_T(x)`를 둔다. 변수 `X:S`는 가능한 각
하위 정렬 `U<=S`에 대해 **규칙 전체**의 같은 변수로 특수화한다. 따라서
LHS, RHS, 모든 JOIN 조건의 변수 동일성이 유지된다. 항은 기대 인자 정렬에
주입하며 RHS가 더 좁으면 LHS 결과 정렬로 올린다. 조건의 양쪽은 `Val`에서
JOIN을 유지한다. 도구용 식별자는 원래 이름과 분리한 `fN`/`vN`으로 인쇄한다.

조건 추가 변수는 다음 두 범위에서 허용한다.

1. 한 번만 등장하는 독립 조건 `s ↓ Y`에서 `s`가 LHS 변수만 사용하고
   `sort(s)<=sort(Y)`이며 `Y`가 RHS나 다른 조건에 없을 때. 원본에서도
   `Y=s`로 조건을 만족하므로 바인딩 값이 결과에 영향을 주지 않는다.
2. **전역 Val 인자 서명:** 내보내는 슬라이스의 선언 *전체*에서 모든 연산자의
   모든 인자가 `Val`이고, 모든 규칙 변수의 복원 정렬이 `Val`일 때. 결과
   정렬은 더 좁아도 된다. 이 경우 조건 추가 변수의 생성자 패턴, 후속 JOIN
   조건 사용, RHS 사용을 허용한다. 사용하지 않는 선언의 좁은 인자 하나도
   이 범위를 무효화한다. ARI의 전체 선언을 검사하는 이유가 바로 이것이다.

그 밖의 `s ↓ C(Y)`나 RHS/후속 조건으로 흐르는 좁은 `Y`는 거부한다.
`a -> Y:A if c ↓ Y`, `p:B->B`, `p(Z:B)->Z`에서 무정렬 치환
`Y=p(c)`가 허용될 수 있다는 예는 **잘 정렬된 항의 폐쇄성 논증이 실패한다는
증인**이다. 그것만으로 타깃 합류 `YES`가 원본의 거짓 `YES`가 되는
반례가 증명된 것은 아니다. 일반 바인더의 충실한 인코딩은 열린 의무다.

## YES 전이에 필요한 논증과 한계

지원 범위에서 원본의 잘 정렬된 항을 정렬 문맥의 직접 주입 항으로 보낸다.
한 원본 치환이 변수 `X:S`에 `U<=S`인 항을 준다면 해당 `U` 특수화 규칙이
같은 치환을 LHS, RHS, 조건 모두에서 사용한다. 원본 한 단계 축약은 해당
특수화 규칙과 필요 시 주입 합성으로 모의된다. 합성은 주입을 지울 때 항을
바꾸지 않는다. 기존의 독립 조건 일회성 추가 변수는 결과에 영향을 주지
않는다. 좁은 LHS 변수만 가진 기존 범위에서는 정렬 문맥에 의해 허용된
치환이 묶이고, RHS sort 감소가 유효한 문맥을 유지한다. 전역 Val 인자
범위에서는 더 강하게, **임의의** 타깃 항에서 주입
기호를 소거한 항이 원본의 잘 정렬된 `Val` 항이다. 모든 원본 연산자 인자가
`Val`이고 모든 규칙 변수가 `Val`이므로, 주입 내부가 원래 선언과 맞지
않는 항도 소거 후에는 합법적인 원본 치환이다. 타깃 조건 JOIN 증인의
각 단계와 규칙 적용을 유한한 조건 증명 높이에 따라 귀납하면 소거된
원본의 JOIN 증인과 규칙 단계가 된다. 주입 합성 단계는 소거 후 항등이다.
이 논증은 무정렬 타깃의 임의 치환까지 다루지만 **전역 Val 인자 검사에만**
적용된다. 따라서 **이 검사를
모두 통과한 계에 대해, JOIN을 이해하는 도구의 타깃 YES가 실제로 확보된
경우에만** 원본 분석 계의 합류성 YES를 얻는다. 현재 그런 실제 도구 판정은
없다. `NO`는 잘 정렬된 원본 증인으로 디코딩하기 전에는 원본 NO가 아니다.

이 논증은 MFE가 복원한 고유 연산자 서명과 단순 JOIN CTRS 의미를 전제로
한다. 서명 자체가 원본 의도에 충실한지, 원래 분석 표면의 `owise` 반사가
맞는지까지 새 exporter가 증명하지 않는다. 유한 축약 테스트는 위 논증의
대체물이 아니며 반례 회귀 검사다. 다중 상속 경로는 직접 주입과 합성으로
모두 보존하지만, 비용이 크다. P4 단일 규칙 `$cast_string`도 9,455줄의
ARI가 된다. `$join_text`는 현 복원 서명에서 `Text`가 `List` 위치로
들어가므로 거부된다. 이를 임의로 넓히거나 원본을 바꾸지 않는다.

### 문헌의 전제와 이 구현의 경계

[Ganzinger, *Order-sorted completion: the many-sorted way* (1991)](https://pure.mpg.de/rest/items/item_2052402_3/component/file_3557065/content)은
유한·pre-regular·coherent 서명(§2), 모든 sort의 inhabited 가정(§3.3),
잘 정렬된 치환과 조건 유도(정의 3.14), **실제 many-sorted** 타깃과
lowest-parse/injection 등식 `LP`(정리 3.15), sort-decreasing 및 수렴성
추가 가정(정리 3.17)을 구분한다. 이 구현은 정리의 many-sorted 타깃이나
`LP` 전체를 ARI 무정렬 CTRS로 구현했다고 주장하지 않는다.
[Bertram, *Confluence of Term Rewriting* §5.5.4](https://cl-informatik.uibk.ac.at/workspace/publications/bertram.pdf)의
order-sorted persistence 정리 5.65는 무조건 TRS에 대한 것이며,
compatibility와 left-linearity/bounded duplication/strong compatibility
중 하나를 요구한다. 일반 JOIN 조건 바인더에 그대로 적용할 수 없다.

`well_A(Y) ↓ true` 같은 정렬 술어를 JOIN 조건에 추가하는 것만으로도
부족하다. `p(Z:B)->Z`, `c:A`이면 `Y=p(c)`가 잘못 정렬돼도 타깃은
술어의 인자 안에서 `p(c)->c`를 먼저 수행해 `well_A(c)->true`로 만들 수
있다. 평가 전의 *구문적* 정렬을 고정하는 별도 표현과 그 표현의 JOIN
반영 논증이 필요하다.

### 기존 MFE 판정과 JOIN의 의미 차이

기본 MFE 출력은 조건을 Maude `=`로 인쇄한다. [Maude 3.5 매뉴얼
§4.3](https://maude.cs.illinois.edu/w/images/8/8e/Maude35manual.pdf)에
따르면 이 조건은 양쪽을 정규형으로 줄인 뒤 비교하며, 조건의 새 변수는
`:=` 같은 매칭 방정식으로 도입해야 한다. 따라서 MFE의 `YES`를 ARI
`(format CTRS join)`의 일반 추가 변수 의미가 검증됐다는 증거로 사용하면
안 된다. MFE 입력 출력은 유지하며, 11-28 승인된 경고 기반 판정 차단은
위 재개 절에 설명한다.

Maude 3.5.1 재현에서 `ceq a = Y if b = Y`는 `Y is used before it is
bound` 경고를 내고 `a`에 적용되지 않았지만, `ceq a = Y if Y := b`는
`a`를 `d`로 줄였다(`b=d`). impty `$lookup_id_type`의 실제 MFE 모듈을
핵심 Maude 파서에 넣어도 `V-h:Type` 및 `K-h:Id`가 조건 `=`에서 먼저
사용됐다는 경고가 나온다. 이는 핵심 Maude의 실행 가능성 검사에 관한
증거다. 같은 impty 모듈을 MFE에 직접 입력한 원시 출력에도 이 경고가
반복되면서 CRC는 `All critical pairs have been joined`와
`The specification is locally-confluent`를 출력한다. 따라서 해당
`YES`가 의도한 추가 변수 JOIN 규칙에 대한 유효한 합류성 증명인지는
검증되지 않았다. 이것은 11-25까지의 관찰이다. 11-28에는 위 절의 작은 반례에서
CRC가 가능한 임계쌍을 `unfeasible`로 제거하는 경로를 확인했다. 별도의 작은 실험에서 `b→d←c`일 때
Maude 방정식 조건 `b = c`는 성립했지만, 재작성 조건 `b => c`는
성립하지 않았다. 두 실험의 입력과 출력은 실행 기록 디렉터리에 있다.

### Text/List와 Maude kind

실제 P4 `$join_text` 분석 출력은 `List < Text`, `cat:Text Text->Text`,
`cons:Val List->List`와
`cat(cons(x,xs),ys) -> cons(x,cat(xs,ys))`를 함께 갖는다. RHS의 안쪽
`cat`은 정적 `Text`이므로 `cons`의 `List` 꼬리 위치에서 sort가 없지만
동일 연결 성분의 **kind `[Val]`** 항으로 Maude가 받아들인다.
[Maude 3.1 매뉴얼 §3.5](https://maude.lcc.uma.es/maude31-manual-html/maude-manualch3.html)은
이런 오류 kind 항도 하위항 축약 후 sort를 얻을 수 있다고 명시한다.
읽기 전용 Maude 3.5.1의 작은 모듈에서 `cons(a,cat(cons(a,nil),nil))`은
두 단계로 `List: cons(a,cons(a,nil))`이 됐지만,
`cons(a,cat(a,nil))`은 0단계 후 `[Val]`로 남았다. `cat:List List->List`
overload를 추가하면 축약되지 않는 `cons(a,cat(Z:List,nil))`의 정렬도
`[Val]`에서 `List`로 바뀐다. 따라서 현 분석 MFE에 overload를 몰래
추가하거나 exporter에서 `cat`의 결과를 List로 바꾸는 것은 원본 문제를
변경한다. kind 완료를 하려면 오류 kind 항, sort 회복, 과적재 연산자와
조건 JOIN을 함께 보존하는 별도 번역이 필요하며 현재 구현하지 않았다.

## 확인된 것과 남은 것

- `dune runtest spectec/test/rewrite` 통과.
- impty/base의 `rewrite --ctrs` 결과는 기존 `spec.ctrs`와 바이트 동일.
- 좁은 Nat/Bool 반례에서 가짜 JOIN이 생기지 않음, 다중 부모 주입 합성 뒤
  좁은 규칙에 도달함, sort 증가·좁은 조건 추가 변수 반례는 거부됨.
- 전역 Val 인자 범위에서 `b→d←c`, `a→Y if b↓Y /\ h(Y)↓ok`를
  유한 도메인 JOIN 축약기로 원본/인코딩 양쪽에서 검사했다. `Y=c`는
  JOIN에서는 성립하지만 ORIENTED `b→*c`로는 성립하지 않는다.
- impty `$lookup_id_type`은 조건 바인더 `V_h`가 RHS에 쓰이므로 거부됨.
  P4 `$cast_string`은 출력 성공, `$join_text`는 sort 부적합으로 거부됨.
- [CONFident HTTP 홈페이지](http://zenon.dsic.upv.es/confident/)와
  [CO3 홈페이지](https://www.lctrs.jp/tools/co3/)의 실제 링크,
  [CONFident 2025 참가 논문](https://iwc2025.github.io/IWC2025_proceedings.pdf),
  [CO3 2024 참가 논문](https://project-coco.uibk.ac.at/2024/participants/papers/CO3.pdf),
  저자 공개 GitHub·연구실 GitLab 프로젝트 목록,
  [ARIWeb](https://ari-web.uibk.ac.at/)의 공개 프런트엔드까지 확인했다.
  JOIN 지원 버전은 논문으로 확인됐지만 설치 가능한 공개 로컬 배포본은
  확보하지 못했다. ARIWeb 화면의 도구 선택과 결과 다운로드는 로컬
  바이너리 배포가 아니다. 사용자 소스를 외부 검사 서비스에 보내지 않았다.

후속 작업은 도구 배포본을 확보하여 JOIN 지원·입출력 규약을 실제로 시험하고,
좁은 조건 바인더의 후속 사용을 허용하는 정렬 검증 표현과 Maude kind
수준 항을 보존하는 번역을 별도로 증명하는 것이다.
