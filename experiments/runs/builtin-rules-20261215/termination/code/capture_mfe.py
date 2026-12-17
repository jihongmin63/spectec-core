#!/usr/bin/env python3
"""Transparent Maude bridge capture; killed with the bridge's process group."""
import datetime
import json
import os
from pathlib import Path
import subprocess
import sys
import threading

os.environ['TZ']='Asia/Seoul'
root=Path(os.environ['MFE_CAPTURE_DIR'])
root.mkdir(parents=True,exist_ok=True)
run=root/str(os.getpid())
run.mkdir()
real=Path(os.environ['MFE_REAL_MAUDE'])
feed=sys.stdin.buffer.read()
(run/'input.maude').write_bytes(feed)
(run/'run.json').write_text(json.dumps(dict(argv=[str(real),*sys.argv[1:]],
    started_kst=datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=9))).isoformat()),indent=2)+'\n')
os.environ['MAUDE_LIB']=str(real.parent)
# Keep at most 128 MiB per output file, while still forwarding all bytes.
# The runner has its own wall/RSS limits. MFE's EOF prompt flood is not evidence.
def forward(source, destination, path):
    count=0
    with path.open('wb',buffering=0) as saved:
        while True:
            data=os.read(source.fileno(),65536)
            if not data:break
            if count<128*2**20:saved.write(data[:128*2**20-count])
            count+=len(data)
            destination.write(data);destination.flush()
        if count>128*2**20:path.with_suffix('.truncated').write_text(str(count)+'\n')
with (run/'input.maude').open('rb') as stdin:
    child=subprocess.Popen([str(real),*sys.argv[1:]],stdin=stdin,stdout=subprocess.PIPE,stderr=subprocess.PIPE)
    stderr=threading.Thread(target=forward,args=(child.stderr,sys.stderr.buffer,run/'stderr.log'),daemon=True)
    stderr.start()
    forward(child.stdout,sys.stdout.buffer,run/'stdout.log')
    stderr.join()
    sys.exit(child.wait())
