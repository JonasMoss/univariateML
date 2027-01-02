#!/usr/bin/env python3
"""Strict layer, first part: judge stored fit snapshots without refitting.

fit-snapshot.py records what every fitter returns and judges nothing. This
script applies checks that need only those records, and compares the failures
with a tracked list of known ones (the ratchet): a failure that is not on the
list makes the run fail, and a listed failure that no longer occurs is
reported so the list can shrink. See dev/design/consolidation.md, step 6.

Checks:
  terminates     no case ends in the snapshot's CPU guard or a crash
  finite         an estimate returns finite coefficients and a finite log
                 likelihood; an infinite coefficient is allowed only where the
                 caller held it at that value
  held           an estimate returns every held coefficient unchanged
  invalid-input  empty, NaN and infinite samples end in an invalid-input stop
  nesting        on the same data, a fit with fewer held coefficients has a
                 log likelihood at least that of a fit that holds more (same
                 values). The larger fit may be an estimate or a limit stop
                 with a stated supremum; fits on a restriction boundary are
                 skipped, since their parameter space is smaller
  mode           native and double-only builds end in the same kind, except that
                 the double-only build may refuse for conditioning when its
                 candidate matches the native estimate

Usage:
  fit-judge.py NATIVE [DOUBLE]            judge; exit 1 on a failure not listed
  fit-judge.py NATIVE [DOUBLE] --prune    also drop listed failures that pass
  fit-judge.py NATIVE [DOUBLE] --add REF  list the new failures under REF
                                          (a card id; deliberate, reviewed);
                                          --match REGEX restricts which ones
NATIVE and DOUBLE are snapshot directories or stored snapshot.jsonl.gz files;
several can be given separated by commas (families and modifier routes).
"""
import argparse, json, math, sys
from strict_common import add_arguments, archive_data, load, number, ratchet

INVALID = ('empty', 'nan', 'inf', 'neginf')
NEST_TOL = 1e-8   # relative to max(1, |logLik|); far above rounding, far below any real gap
CHECKS = ('terminates', 'finite', 'held', 'invalid-input', 'nesting', 'mode')

def judge_one(mode, rows, data):
    failures = {}
    def fail(check, key, detail): failures['|'.join((check, mode)+key)] = detail
    groups = {}
    for key, r in rows.items():
        res = r['result']; kind = res['kind']
        if kind in ('timeout', 'crash'): fail('terminates', key, kind)
        if kind == 'ok':
            bad = [n for n, v in res['estimates'].items()
                   if not math.isfinite(number(v)) and not (n in r['held'] and r['held'][n] == number(v))]
            if bad or not math.isfinite(number(res['logLik'])):
                fail('finite', key, 'non-finite: '+', '.join(bad or ['logLik']))
            # A modifier route ('base +modifier=kernel') takes its inputs in the retired
            # family's coordinates; a held name that is not a coefficient of the base
            # family (a window bound) is not an estimate there.
            route = '+' in key[0]
            moved = [n for n, v in r['held'].items()
                     if (n not in res['estimates'] and not route) or (n in res['estimates'] and number(res['estimates'][n]) != v)]
            if moved: fail('held', key, 'held changed: '+', '.join(moved))
        if r['source'] == 'class' and key[2] in INVALID and not (kind == 'error' or kind == 'invalid' and res.get('reason') in ('invalid-input','invalid-argument')):
            fail('invalid-input', key, 'ends in '+kind)
        if r['source'] == 'archive' and int(key[2]) in data:
            groups.setdefault((key[0], data[int(key[2])]), []).append((key, r))
    for members in groups.values():
        for key, larger in members:
            res = larger['result']
            if res['kind'] in ('timeout', 'crash') or res['restricted']: continue
            if res['kind'] == 'ok': top = number(res['logLik'])
            elif res['kind'] == 'limit' and res['limit_loglik'] != 'nan': top = number(res['limit_loglik'])
            else: continue
            worst = None
            for other, nested in members:
                inner = nested['result']
                if inner['kind'] != 'ok' or not set(larger['held']) < set(nested['held']): continue
                if any(nested['held'][n] != v for n, v in larger['held'].items()): continue
                value = number(inner['logLik'])
                if math.isfinite(value) and value-top > NEST_TOL*max(1, abs(value)) and (worst is None or value-top > worst[0]):
                    worst = (value-top, other[2])
            if worst:
                flag = res.get('certified')
                if flag is None:
                    legacy = res['extra'].get('certified')
                    flag = None if legacy is None else bool(number(legacy))
                fail('nesting', key, 'case %s holds more and is higher by %.4g; this fit is %s' % (
                    worst[1], worst[0], 'unflagged' if flag is None else 'certified' if flag else 'uncertified'))
    return failures

def check_pair(native, double):
    """An unmatched case must never pass the mode check or prune its known failure."""
    problems = []
    for mode, other, rows in [('native', double, native), ('double', native, double)]:
        missing = other.keys() - rows.keys()
        if missing:
            problems.append(f'{len(missing)} missing from {mode}, e.g. {min(missing)}')
    for key in sorted(native.keys() & double.keys()):
        a, b = native[key], double[key]
        if not all(isinstance(r.get('input_sha256'), str) and r['input_sha256'] for r in (a, b)):
            problems.append(f'missing input_sha256 for {key}')
            break
        # Compare the stored input fields as well, including NaN observations.
        if any(json.dumps(a.get(k), sort_keys=True) != json.dumps(b.get(k), sort_keys=True)
               for k in ('input_sha256', 'held', 'mask', 'n', 'controls', 'data')):
            problems.append(f'conflicting inputs for {key}')
            break
    if problems:
        raise ValueError(f'native {len(native)}, double {len(double)}: ' + '; '.join(problems))


def declined(native, double):
    """The double-only build finds the native estimate but cannot promise its accuracy.

    Less precision may cost the promise, never the answer: the candidate it
    reports must agree with the native estimate to 1e-8 in every coefficient
    and in the log likelihood."""
    if native['kind'] != 'ok' or double['kind'] != 'conditioning' or not double.get('candidates'):
        return False
    c = double['candidates'][0]
    a, b = native['estimates'], c['estimates']
    near = lambda u, v: abs(number(u)-number(v)) <= 1e-8*max(1, abs(number(u)))
    return a.keys() == b.keys() and all(near(a[k], b[k]) for k in a) and near(native['logLik'], c['loglik_lower'])


def judge(native, double, data):
    if double is not None:
        check_pair(native, double)
    failures = judge_one('native', native, data)
    if double is not None:
        failures.update(judge_one('double', double, data))
        for key in sorted(native):
            a, b = native[key]['result']['kind'], double[key]['result']['kind']
            if a != b and 'timeout' not in (a, b) and not declined(native[key]['result'], double[key]['result']):
                failures['|'.join(('mode', 'both')+key)] = 'native %s, double-only %s' % (a, b)
    return failures

def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('native'); ap.add_argument('double', nargs='?')
    add_arguments(ap)
    args = ap.parse_args()
    try:
        seen_files = set()
        native = load(args.native, 'native', seen_files)
        double = load(args.double, 'double', seen_files) if args.double is not None else None
        failures = judge(native, double, archive_data())
    except (OSError, EOFError, ValueError, KeyError, TypeError) as error:
        ap.error(f'invalid snapshot: {error}')
    # A listed failure counts as fixed only if its case was judged in this run.
    judged = {('native',)+k for k in native}
    if double is not None: judged |= {('double',)+k for k in double} | {('both',)+k for k in native}
    print(f'Cases judged: native {len(native)}' +
          (f', double {len(double)}' if double is not None else ''))
    sys.exit(ratchet(failures, judged, lambda check: check in CHECKS, args, 'fit-judge'))

if __name__ == '__main__': main()
