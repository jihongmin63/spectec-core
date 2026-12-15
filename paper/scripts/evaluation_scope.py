"""The paper's fixed exclusion policy; raw measurement snapshots stay intact."""
import json
from pathlib import Path

SCOPE_PATH = Path(__file__).resolve().parents[1] / 'data/p4-evaluation-scope.json'


def excluded_symbols(definitions):
    scope = json.loads(SCOPE_PATH.read_text())
    symbols = {d['symbol'] for d in definitions}
    empty = {d['symbol'] for d in definitions if int(d['ctrs_rules']) == 0}
    extern = symbols & set(scope['excluded_extern_definitions'])
    return empty, extern
