"""Shared reporting rules; original measurement verdicts remain in raw archives."""
MEMORY_LIMIT_GIB = 32
MEMORY_LIMIT_BYTES = MEMORY_LIMIT_GIB * 2**30


def reported_verdict(row):
    peak = row.get('peak_rss_bytes')
    peak = int(peak) if peak not in (None, '', 'None') else 0
    if peak >= MEMORY_LIMIT_BYTES or row['verdict'] in {'RESOURCE_LIMIT', 'MEMORY_LIMIT'}:
        return 'MEMORY_LIMIT'
    return row['verdict']


def merge_results(baseline, updates):
    """Replace complete (symbol, tool) rows without adding or duplicating pairs."""
    key = lambda row: (row['symbol'], row['tool'])
    original = {key(row): row for row in baseline}
    replacements = {key(row): row for row in updates}
    if len(original) != len(baseline) or len(replacements) != len(updates):
        raise ValueError('Duplicate measurement pair')
    if not replacements.keys() <= original.keys():
        raise ValueError('Replacement contains an unknown measurement pair')
    return [dict(replacements.get(key(row), row)) for row in baseline]
