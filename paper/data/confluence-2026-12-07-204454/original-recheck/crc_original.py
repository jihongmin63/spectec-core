#!/usr/bin/env python3
"""Run MFE CRC+ChC once on the original analysis slice of one symbol (no normalization
ladder), reproducing the frozen bridge's feed (mfe.ml at 2b913d6c)."""
import hashlib, json, os, subprocess, sys, time
RUN = '/root/spectec-core/sweeps/confluence-full-30m-20261205-153147'
CPUS = '6,7,14,15,22,23,30,31'
symbol, out = sys.argv[1], sys.argv[2]
cmd = json.load(open(f'{RUN}/config.json'))['tools']['mfe']['command']
specs = cmd[cmd.index('--all') + 1:]
env = json.load(open(f'{RUN}/config.json'))['tools']['mfe']['environment']
emitted = subprocess.run(['nice', '-n', '10', 'taskset', '-c', CPUS, f'{RUN}/bin/spectec', 'rewrite',
                          '--ctrs', '--symbol', symbol, *specs], stdin=subprocess.DEVNULL,
                         capture_output=True, check=True).stdout
digest = hashlib.sha256(emitted).hexdigest()
expected = dict(l.split('\t')[::2] for l in open(f'{RUN}/slices.tsv').read().splitlines())[symbol]
print('slice sha256', digest, 'matches slices.tsv:', digest == expected, flush=True)
assert digest == expected
open(f'{out}/module.maude', 'wb').write(emitted)
maude = env['SPECTEC_MAUDE_BIN']
mfe = os.path.join(env['SPECTEC_MFE_DIR'], 'src/mfe.maude')
checks = ['(select tool CRC .)', '(check Church-Rosser SPEC .)', '(select tool ChC .)', '(check coherence SPEC .)']
feed = f'load {mfe}\n' + emitted.decode() + '\n'.join(checks) + '\n'
open(f'{out}/feed.maude', 'w').write(feed)
child_env = dict(os.environ, MAUDE_LIB=os.path.dirname(maude), TZ='Asia/Seoul')
started = time.time()
with open(f'{out}/feed.maude') as stdin, open(f'{out}/output.txt', 'w') as log:
    p = subprocess.Popen(['bash', '-c', f'ulimit -s unlimited; exec nice -n 10 taskset -c {CPUS} {maude} -no-banner'],
                         stdin=stdin, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, env=child_env)
    os.set_blocking(p.stdout.fileno(), False)
    raw, loaded, verdict_at = '', None, None
    while True:
        chunk = p.stdout.read()
        if chunk:
            text = chunk.decode(errors='replace'); raw += text; log.write(text); log.flush()
        if loaded is None and 'MFE> ' in raw:
            loaded = time.time()
        tail = raw.rstrip('> \n\r\t')
        if 'Coherence checking of ' in raw and len(raw) - len(tail) >= 200:
            break
        if (loaded is None and time.time() - started > 240) or (loaded and time.time() - loaded > 1800):
            print('deadline reached'); break
        if p.poll() is not None and not chunk:
            break
        time.sleep(0.2)
    p.kill(); p.wait()
norm = ' '.join(raw.split())
crc = ('YES' if 'The specification is confluent.' in norm or 'The specification is locally-confluent.' in norm
       else 'MAYBE' if 'The following critical pairs must be proved joinable' in norm else 'TIMEOUT/ERROR')
print(f'load {loaded - started if loaded else None:.1f}s, check {time.time() - (loaded or started):.1f}s; CRC original: {crc}')
