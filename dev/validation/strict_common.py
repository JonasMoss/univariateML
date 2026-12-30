"""Shared pieces of the strict layer (dev/design/consolidation.md, step 6).

Every strict check judges stored fit snapshots (fit-snapshot.py) and compares
its failures with one tracked list, dev/validation/strict-known.json. A known
entry is keyed 'check|mode|family|source|case' and names a card. Each script
owns some checks: it reports new failures of those checks, and only those
checks' listed entries can be pruned by it.
"""
import argparse, gzip, hashlib, importlib.util, json, math, os, re, sqlite3, sys
from concurrent.futures import ProcessPoolExecutor
from contextlib import closing, contextmanager
from multiprocessing import get_context
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
ARCHIVE = ROOT/'dev/research/evaluations/2026-11-07-fit-audit-data/cases.json.gz'
KNOWN = HERE/'strict-known.json'
NOTE = ('Known failures of the strict layer (fit-judge.py, fit-density.py, fit-consistency.py, '
        'fit-refine.py, cert-replay.py, strict-seam.py), keyed check|mode|family|source|case. Entries leave when '
        'fixed (--prune); adding one (--add) is a reviewed decision with a card.')


def positive_jobs(value):
    jobs = int(value)
    if jobs < 1:
        raise argparse.ArgumentTypeError('jobs must be at least 1')
    return jobs


def pin_threads():
    """Call before importing numerical libraries or starting workers."""
    for key in ('OPENBLAS_NUM_THREADS', 'OMP_NUM_THREADS', 'MKL_NUM_THREADS',
                'BLIS_NUM_THREADS', 'VECLIB_MAXIMUM_THREADS', 'NUMEXPR_NUM_THREADS'):
        os.environ[key] = '1'


def ordered_map(function, tasks, jobs):
    if jobs == 1:
        yield from map(function, tasks)
    elif tasks:
        with ProcessPoolExecutor(max_workers=jobs, mp_context=get_context('spawn')) as pool:
            yield from pool.map(function, tasks)


def fingerprint(*parts):
    return hashlib.sha256(json.dumps(parts, separators=(',', ':')).encode()).hexdigest()


def file_fingerprint(paths):
    return fingerprint([(str(path.relative_to(ROOT)), hashlib.sha256(path.read_bytes()).hexdigest())
                        for path in sorted(set(paths))])


@contextmanager
def result_cache(path):
    """Share complete results across runs. Only the driver opens the database."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with closing(sqlite3.connect(path, timeout=60)) as db:
        db.execute('CREATE TABLE IF NOT EXISTS results (key TEXT PRIMARY KEY, value TEXT NOT NULL)')
        yield db


def cached_map(function, items, jobs, cache_path, *, cacheable=lambda result: True,
               prepare=lambda: None):
    """Yield (cache hit, result) in input order. Workers only evaluate misses."""
    if cache_path is None:
        if items:
            prepare()
        for result in ordered_map(function, [task for _, task in items], jobs):
            yield False, result
        return
    with result_cache(cache_path) as db:
        hits = [db.execute('SELECT value FROM results WHERE key = ?', (key,)).fetchone()
                for key, _ in items]
        misses = [task for (_, task), hit in zip(items, hits) if hit is None]
        if misses:
            prepare()
        pending = []
        with closing(ordered_map(function, misses, jobs)) as results:
            for (key, _), hit in zip(items, hits):
                if hit is not None:
                    yield True, json.loads(hit[0])
                    continue
                result = next(results)
                if cacheable(result):
                    pending.append((key, json.dumps(result)))
                    if len(pending) == 128:
                        with db:
                            db.executemany('INSERT OR REPLACE INTO results VALUES (?, ?)', pending)
                        pending.clear()
                yield False, result
        with db:
            db.executemany('INSERT OR REPLACE INTO results VALUES (?, ?)', pending)

_snapshot = None
def snapshot_module():
    """fit-snapshot.py as a module: its cases(), classes(), read() and line() rebuild every input."""
    global _snapshot
    if _snapshot is None:
        spec = importlib.util.spec_from_file_location('fit_snapshot', HERE/'fit-snapshot.py')
        _snapshot = importlib.util.module_from_spec(spec); spec.loader.exec_module(_snapshot)
    return _snapshot

def number(text):
    return float(text) if text in ('nan', 'inf', '-inf') else float.fromhex(text)

def read_snapshot(path, rows, expected_mode):
    """Read every supplied shard exactly once. A directory also has a merged
    .jsonl.gz on full runs, so only the per-family .jsonl files count there."""
    if path.is_dir():
        parts = sorted(path.glob('*.jsonl'))
        if not parts:
            raise ValueError(f'{path}: no snapshot shards')
    elif path.is_file():
        parts = [path]
    else:
        raise ValueError(f'{path}: missing snapshot')
    if expected_mode and provenance_path(path).is_file():
        double = provenance(path)['no_long_double']
        if not isinstance(double, bool):
            raise ValueError(f'{path}: invalid no_long_double flag')
        mode = 'double' if double else 'native'
        if mode != expected_mode:
            raise ValueError(f'{path}: expected {expected_mode} snapshot, got {mode}')
    for part in parts:
        before = len(rows)
        opener = gzip.open if part.suffix == '.gz' else open
        with opener(part, 'rt', encoding='utf-8') as source:
            for line, text in enumerate(source, 1):
                if line == 1 and text.startswith('#'):
                    fields = text.split()
                    if expected_mode and len(fields) >= 3 and fields[2] in ('native', 'double'):
                        if fields[2] != expected_mode:
                            raise ValueError(f'{part}: expected {expected_mode} snapshot, got {fields[2]}')
                    continue
                try:
                    row = json.loads(text)
                    key = row['family'], row['source'], row['case']
                    if not all(isinstance(k, str) and k for k in key):
                        raise ValueError('invalid case key')
                    if key in rows:
                        raise ValueError(f'duplicate snapshot case {key}')
                    rows[key] = row
                except (ValueError, KeyError, TypeError) as error:
                    raise ValueError(f'{part}:{line}: {error}') from error
        if len(rows) == before:
            raise ValueError(f'{part}: empty snapshot')
    return parts

def load_one(path):
    rows = {}
    read_snapshot(Path(path), rows, None)
    return rows

def load(paths, expected_mode=None, seen_files=None):
    rows = {}
    for path in str(paths).split(','):
        if not path:
            raise ValueError('empty snapshot path')
        parts = read_snapshot(Path(path), rows, expected_mode)
        if seen_files is not None:
            for part in parts:
                info = part.stat()
                identity = info.st_dev, info.st_ino
                if identity in seen_files:
                    raise ValueError(f'{part}: same snapshot file used for both precision modes')
                seen_files.add(identity)
    return rows

def provenance_path(path):
    path = Path(path)
    if path.is_dir(): return path/'provenance.json'
    name = re.sub(r'\.jsonl(\.gz)?$', '', path.name)
    sidecar = path.parent/(name+'.provenance.json')
    if path.name == 'snapshot.jsonl.gz' and not sidecar.exists():
        return path.parent/'provenance.json'
    return sidecar

def provenance(path):
    return json.loads(provenance_path(path).read_text())

def mode_of(paths):
    """'native' or 'double', from the snapshots' provenance; all parts must agree."""
    modes = {'double' if provenance(p).get('no_long_double') else 'native' for p in str(paths).split(',')}
    if len(modes) != 1: raise SystemExit('snapshots %s mix precision modes' % paths)
    return modes.pop()

def archive_data():
    with gzip.open(ARCHIVE, 'rt') as source:
        return {c['index']: tuple(c['data']) for c in json.load(source)}

def add_arguments(ap):
    ap.add_argument('--known', type=Path, default=KNOWN)
    ap.add_argument('--prune', action='store_true', help='drop listed failures of these checks that no longer occur')
    ap.add_argument('--add', metavar='REF', help='list the new failures under this card (deliberate, reviewed)')
    ap.add_argument('--match', metavar='REGEX', help='with --add: list only the new failures whose key matches')
    ap.add_argument('--finding', metavar='SLUG', help='with --add: a short name grouping the entries (for a NEW card)')

def ratchet(failures, judged, owns, args, label):
    """Compare failures with the known list; return the exit code.

    failures: {key: detail}; judged: set of (mode, family, source, case) this run
    judged; owns(check) says whether a check name belongs to the caller."""
    known = json.loads(args.known.read_text())['known'] if args.known.exists() else {}
    mine = {k: v for k, v in known.items() if owns(k.split('|')[0])}
    seen = lambda key: tuple(key.split('|')[1:5]) in judged
    new = sorted(set(failures)-set(mine)); fixed = sorted(k for k in mine if k not in failures and seen(k))
    counts = {}
    for key in failures: counts[key.split('|')[0]] = counts.get(key.split('|')[0], 0)+1
    print('%s: failures by check: %s' % (label, dict(sorted(counts.items())) or 'none'))
    print('%s: %d listed as known, %d new, %d listed but passing' % (label, len(set(failures) & set(mine)), len(new), len(fixed)))
    for key in new: print('  NEW   %s: %s' % (key, failures[key]))
    for key in fixed: print('  FIXED %s (%s)' % (key, mine[key]['ref']))
    added = [k for k in new if args.add and (not args.match or re.search(args.match, k))]
    for key in added: known[key] = dict(ref=args.add, detail=failures[key], **({'finding': args.finding} if args.finding else {}))
    if args.prune:
        for key in fixed: del known[key]
    if added or (args.prune and fixed):
        args.known.write_text(json.dumps(dict(note=NOTE, known=dict(sorted(known.items()))), indent=1)+'\n')
    return 1 if set(new)-set(added) else 0

def relative(a, b):
    """|a-b| / max(1, |b|); 0 for equal values (including equal infinities)."""
    if a == b: return 0.0
    if not (math.isfinite(a) and math.isfinite(b)): return math.inf
    return abs(a-b)/max(1.0, abs(b))
