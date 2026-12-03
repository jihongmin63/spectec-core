"""Separate-process integration and persisted-artifact attacks."""
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def audit(exe, root):
    results = []

    def run(*args, error=None):
        completed = subprocess.run([str(exe), *map(str, args)], capture_output=True, text=True, timeout=20)
        if error is None:
            assert completed.returncode == 0, completed.stderr
        else:
            assert completed.returncode != 0, args
            assert error in completed.stderr, (error, completed.stderr)
        return completed

    export, proof = root/'export', root/'proof'
    run('toy', export)
    run('construct', export, proof, 2, 'on')
    run('replay-raw', export, proof)
    run('replay-sorted', export, proof)
    run('compare', export, proof)
    comparisons = json.loads((proof/'comparison.json').read_text())
    assert all(comparisons[k] is True for k in ['interpreter_raw', 'interpreter_sorted', 'sorted_raw'])
    results.append(dict(case='same-record-dual-success', passed=True))

    def attack(name, mutate, command, error):
        directory=root/name
        directory.mkdir()
        ex, pr=directory/'export', directory/'proof'
        shutil.copytree(export, ex)
        shutil.copytree(proof, pr)
        for suffix in ['raw-replay.json', 'sorted-replay.json', 'comparison.json']:
            if command != 'compare' or suffix == 'comparison.json':
                (pr/suffix).unlink(missing_ok=True)
        mutate(ex, pr)
        if command == 'construct':
            shutil.rmtree(pr)
            completed=run(command, ex, pr, 2, 'on', error=error)
        else:
            completed=run(command, ex, pr, error=error)
        (directory/'stderr.log').write_text(completed.stderr)
        results.append(dict(case=name, passed=True, rejection=completed.stderr.strip()))

    def raw_change(old, new):
        def change(_, pr):
            p=pr/'raw.trace'
            text=p.read_text()
            assert old in text
            p.write_text(text.replace(old, new, 1))
        return change

    attack('raw-outside-rule', raw_change('step\t30\t', 'step\t999999\t'), 'replay-raw', 'rule')
    attack('raw-wrong-start', raw_change('start\tPair(bd0(bone))', 'start\tPair(bone)'),
           'replay-raw', 'raw saved start mismatch')
    attack('raw-missing-step', raw_change('step\t30\t\n', ''), 'replay-raw', 'match')

    def changed_compare(_, pr):
        raw_change('start\tPair(bd0(bone))', 'start\tPair(bone)')(None, pr)
        p=pr/'raw-replay.json'
        report=json.loads(p.read_text())
        report['proof_digest']=hashlib.md5((pr/'raw.trace').read_bytes()).hexdigest()
        p.write_text(json.dumps(report))
    attack('compare-rejects-foreign-start-even-with-matching-report', changed_compare,
           'compare', 'raw saved start mismatch')

    def reseal_manifest(ex, name):
        p=ex/'manifest.json'; data=json.loads(p.read_text())
        for row in data['files']:
            if row[0] == name:
                row[1]=hashlib.md5((ex/name).read_bytes()).hexdigest()
        p.write_text(json.dumps(data))

    def metadata_change(key, value):
        def change(ex, _):
            p=ex/'manifest.json'; data=json.loads(p.read_text()); data[key]=value
            p.write_text(json.dumps(data))
        return change
    attack('collection-settings-bound', metadata_change('collection_settings', {}),
           'replay-raw', 'collection settings changed')
    attack('include-content-bound', metadata_change('includes', [['foreign.h', 'changed']]),
           'replay-raw', 'include content changed')

    def guide_change(change):
        def mutate(ex, _):
            p=ex/'guide.json'; doc=json.loads(p.read_text()); change(doc)
            p.write_text(json.dumps(doc)); reseal_manifest(ex, 'guide.json')
        return mutate
    attack('guide-missing-child', guide_change(lambda d:d['scopes'][0].__setitem__('children',[999999])),
           'construct', 'invalid guide child')
    attack('guide-cache-cycle', guide_change(lambda d:d['scopes'][-1].__setitem__('origin', d['scopes'][0]['id'])),
           'construct', 'cyclic guide subtrace')

    def spec_swap(ex, _):
        p=ex/'derivation.json'; doc=json.loads(p.read_text())
        def visit(obj):
            if isinstance(obj, dict):
                return {key: ('foreign-spec' if key == 'spec_digest' else visit(value)) for key,value in obj.items()}
            if isinstance(obj, list):
                return list(map(visit, obj))
            return obj
        doc['payload']=visit(doc['payload'])
        encoded=json.dumps(doc['payload'], sort_keys=True, separators=(',', ':'), ensure_ascii=False).encode()
        doc['content_digest']=hashlib.md5(encoded).hexdigest()
        p.write_text(json.dumps(doc, ensure_ascii=False))
        reseal_manifest(ex, 'derivation.json')
    attack('record-foreign-spec-resealed', spec_swap, 'replay-raw', 'record spec differs')

    def rules_swap(ex, _):
        p=ex/'rules.tsv'; p.write_text(p.read_text().replace('add', 'foreign', 1))
        reseal_manifest(ex, 'rules.tsv')
    attack('raw-rules-changed-resealed', rules_swap, 'replay-raw', 'exact prepared rules differ')

    def decode(data, at=0):
        tag=data[at:at+1]; colon=data.index(b':', at+1)
        count=int(data[at+1:colon]); at=colon+1
        if tag == b'A':
            return data[at:at+count], at+count
        assert tag == b'L'
        values=[]
        for _ in range(count):
            value, at=decode(data, at); values.append(value)
        return values, at

    def encode(value):
        if isinstance(value, bytes):
            return b'A'+str(len(value)).encode()+b':'+value
        return b'L'+str(len(value)).encode()+b':'+b''.join(map(encode, value))

    def sorted_change(mutate):
        def change(_, pr):
            p=pr/'sorted.cert'; data=p.read_bytes(); cert,end=decode(data)
            assert end == len(data)
            mutate(cert)
            p.write_bytes(encode(cert))
        return change

    attack('sorted-outside-rule', sorted_change(lambda c:c[7][1][0].__setitem__(0,b'999999')),
           'replay-sorted','OUTSIDE_RULE')
    attack('sorted-wrong-guide', sorted_change(lambda c:c.__setitem__(4,b'foreign')),
           'replay-sorted','GUIDE_DIGEST')
    attack('sorted-condition-injection', sorted_change(lambda c:c[7][1][0][3].append(
           [[c[7][0],[],c[7][0]],[c[7][0],[],c[7][0]]])),
           'replay-sorted','CONDITION_COUNT')
    (root/'assessment.json').write_text(json.dumps(dict(passed=len(results), cases=results), indent=2)+'\n')
    print(f'interp_guided_driver: {len(results)} separate-process checks passed')


if __name__ == '__main__':
    executable=Path(sys.argv[1]).resolve()
    if len(sys.argv) == 3:
        destination=Path(sys.argv[2]).resolve();destination.mkdir(exist_ok=False)
        audit(executable,destination)
    else:
        with tempfile.TemporaryDirectory(prefix='interp-guided-audit-') as directory:
            audit(executable,Path(directory))
