#!/usr/bin/env python3
"""Check the incremental audit's coverage, tables, provenance and preservation."""
import collections
import json
import re
import subprocess
import reconcile as r


def main():
    checks = []
    def check(name, condition):
        checks.append({'name': name, 'passed': bool(condition)})
        assert condition, name

    scope, term, crc = r.selected(r.NEW)
    summary = r.read(r.OUT / 'summary.json')
    before_hashes = r.read(r.OUT / 'baseline/protected-hashes.json')
    check('historical_audits_and_measurements_preserved',
          all(r.sha(r.ROOT / p) == digest for p, digest in before_hashes.items()))
    reconcile = r.read(r.OUT / 'reconciliation.json')
    check('reconciliation_inputs_unchanged',
          all(r.sha(r.ROOT / p) == digest for p, digest in reconcile['input_hashes'].items()))
    paper_path = r.ROOT / 'paper/sections/case-study.tex'
    paper = paper_path.read_text()
    marker = r'\subsection{Source Audit and Specification Defects}'
    check('other_case_study_sections_preserved',
          paper.split(marker)[0] == (r.OUT / 'baseline/case-study-before-edit.tex').read_text().split(marker)[0])
    audit_text = paper.split(marker)[1]
    for prop, selected in [('termination', term), ('confluence', crc)]:
        rows = r.read(r.OUT / f'{prop}-results.json')
        indexed = r.index(rows, 'definition')
        check(prop + '_exact_population', set(indexed) == set(selected))
        check(prop + '_latest_checker_results', all(
            row['tool_result'] == (selected[s] if prop == 'termination' else selected[s]['tool_result'])
            for s, row in indexed.items()))
        counts = dict(collections.Counter(row['verdict'] for row in rows))
        check(prop + '_summary_counts', summary[prop]['counts'] == counts)
        check(prop + '_previous_evidence_resolves', all(
            r.sha(r.ROOT / row['prior_evidence']['path']) == row['prior_evidence']['sha256']
            for row in rows))
        check(prop + '_incremental_evidence_resolves', all(
            (r.OUT / row['incremental_evidence']).is_file()
            for row in rows if row['incremental_evidence']))
        check(prop + '_only_supported_verdict_change', all(
            row['verdict'] == row['previous_verdict'] or
            (prop == 'confluence' and row['definition'] == '$select_action'
             and row['previous_verdict'] == 'UNKNOWN' and row['verdict'] == 'TRUE')
            for row in rows))
        unified = r'\label{tab:source-audit}' in audit_text
        label = (r'\label{tab:source-audit}' if unified
                 else r'\label{tab:' + prop + '-source-audit}')
        check(prop + '_paper_table_present', label in audit_text)
        table = audit_text.split(label)[1].split(r'\end{table}')[0]
        if unified:
            table = table.split(prop.title())[1].split(r'\midrule')[0].split(r'\bottomrule')[0]
        for tool in ['YES', 'MAYBE']:
            subset = [row for row in rows if row['tool_result'] == tool]
            current = collections.Counter(row['verdict'] for row in subset)
            check(prop + '_' + tool + '_summary', summary[prop]['by_tool'][tool] == dict(current))
            match = re.search(r'\\texttt\{' + tool + r'\}\s*&\s*(\d+)\s*&\s*(\d+)', table)
            check(prop + '_' + tool + '_paper_table', match and
                  tuple(map(int, match.groups())) == (current['TRUE'], current['FALSE']))
        if not unified:
            match = re.search(r'Total\s*&\s*(\d+)\s*&\s*(\d+)', table)
            check(prop + '_paper_total', match and
                  tuple(map(int, match.groups())) == (counts.get('TRUE', 0), counts.get('FALSE', 0)))
    check('fresh_original_scope_preserved', summary['confluence']['unresolved'] == ['$fresh_typeIds'])
    fresh = r.read(r.OUT / 'fresh-typeids/result.json')
    check('fresh_supplementary_results_separate', fresh['verdict'] == 'UNKNOWN'
          and fresh['operational_verdict'] == 'TRUE'
          and fresh['unrestricted_stateful_rhs_verdict'] == 'FALSE')
    check('fresh_static_validation_passed', r.read(r.OUT / 'fresh-typeids/validation.json')['all_pass'])
    before_fresh = r.index(r.read(r.OUT / 'fresh-typeids/baseline/confluence-results.json'), 'definition')
    after_fresh = r.index(r.read(r.OUT / 'confluence-results.json'), 'definition')
    check('fresh_reanalysis_updates_only_one_evidence_row',
          [s for s in sorted(after_fresh) if after_fresh[s] != before_fresh[s]] == ['$fresh_typeIds'])
    check('fresh_correction_preserves_termination_results',
          (r.OUT / 'termination-results.json').read_bytes()
          == (r.OUT / 'fresh-typeids/baseline/termination-results.json').read_bytes())
    check('no_new_termination_counterexample_claim', summary['termination']['changed_source_judgments'] == [])
    boundary = r.read(r.OUT / 'confluence/results.json')['boundary_checks']
    check('boundary_checks_present', bool(boundary))
    check('confluence_preservation_checks_passed', r.read(r.OUT / 'confluence/validation.json')['all_pass'])
    runtime = r.read(r.OUT / 'select-action/runtime/results.json')
    check('select_action_runtime_coverage', len(runtime) == 30 and
          len({(v['case'], v['mode']) for v in runtime}) == 30 and
          {v['mode'] for v in runtime} == {'IL', 'SL'})
    check('select_action_runtime_passed', all(v['passed'] and v['process_status'] == 0 for v in runtime))
    check('select_action_full_clause_determinism_enabled',
          all(v['command'][-2:] == ['all', 'true'] for v in runtime))
    build = r.read(r.OUT / 'paper-build.json')
    pdf = r.ROOT / build['pdf']
    check('paper_build_passed', build['exit_code'] == 0 and r.sha(pdf) == build['pdf_sha256'])
    check('paper_build_matches_current_inputs', all(
        r.sha(r.ROOT / path) == digest for path, digest in build['input_hashes'].items()))
    subprocess.run(['pdftotext', '-layout', str(pdf), str(r.OUT / 'paper-text.txt')], check=True)
    pdf_text = (r.OUT / 'paper-text.txt').read_text()
    check('pdf_contains_updated_section', 'Source Audit and Specification Defects' in pdf_text
          and 'select_action' in pdf_text
          and re.search(r'397\s+resolved(?:\s+confluence)?\s+judgments', pdf_text))
    result = dict(all_pass=True, checks=checks, protected_files=len(before_hashes),
                  paper_sha256=r.sha(paper_path), pdf_sha256=r.sha(pdf),
                  summary_sha256=r.sha(r.OUT / 'summary.json'))
    r.dump('verification.json', result)
    print(json.dumps({'all_pass': True, 'checks': len(checks),
                      'protected_files': len(before_hashes)}, indent=2))


if __name__ == '__main__':
    main()
