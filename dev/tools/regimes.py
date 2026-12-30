#!/usr/bin/env python3
"""Show finite-sample results and declared package support for every base hold set."""
import argparse
from collections import Counter
import csv
from itertools import combinations, groupby
import sys

import yaml

from existence_atlas import DIST, ROOT, check_supplement, read_csv

PAGE = ROOT / 'dev/REGIMES.md'
AUDIT = ROOT / 'dev/research/evaluations/2026-12-21-uniqueness-audit/regimes.csv'
STARS = {'yes': 3, 'part': 2, 'no': 2, 'open': 1}
VERDICT = {'exact': 'exact criterion', 'null': 'a.e.', 'tie': 'tie + finite search',
           'proved here': 'settled by audit', 'earlier proof': 'settled by earlier proof',
           'open': 'open'}


def stars(n):
    return '★' * n + '☆' * (3 - n)


def inputs():
    metadata = {}
    for path in sorted(DIST.glob('*/README.md')):
        family = path.parent.name
        meta = yaml.safe_load(path.read_text(encoding='utf-8').split('---', 2)[1])
        stage = meta.get('stage', 'fit')
        if (meta['id'] != family or stage not in ('fit', 'dpqr') or
                path.with_name('mle.hpp').exists() != (stage == 'fit')):
            raise ValueError(f'{family}: inconsistent id, stage or mle.hpp')
        metadata[family] = meta
    base = [r for r in read_csv(ROOT / 'dev/validation/capabilities.csv') if r['modifier'] == 'none']
    return metadata, read_csv('atlas.csv'), read_csv(AUDIT), read_csv('supplement.csv'), base


def held_key(names):
    return '+'.join(sorted(names)) or 'all free'


def index(rows, source):
    result = {}
    for row in rows:
        held = row['held']
        if source == 'capabilities':
            held = held_key(held.split(';') if held else [])
        key = row['family'], held
        if key in result:
            raise ValueError(f'{source}: duplicate {key}')
        result[key] = row
    return result


def software(family, meta, params, caps):
    """Check base declarations independently of the fixture and escape columns."""
    if meta.get('stage') == 'dpqr':
        return {held: ('probability only', '') for held in params}
    fit = meta['fit']
    declared = {held: 'implemented' for held in params}
    for rule in meta.get('holds', []):
        held = held_key(rule['held'])
        if (declared.get(held) != 'implemented' or not params[held] or
                rule['status'] not in ('no-mle', 'not-implemented')):
            raise ValueError(f'{family}: invalid or duplicate hold exception {held}')
        declared[held] = rule['status']
    conditions = {}
    for rule in fit.get('sample_restrictions', []):
        held = held_key(rule['held'])
        if (declared.get(held) != 'implemented' or not params[held] or
                held in conditions or not rule['condition'].strip()):
            raise ValueError(f'{family}: invalid or duplicate sample restriction {held}')
        conditions[held] = rule['condition'].strip()

    result = {}
    for held, free in params.items():
        cap = caps.pop((family, held), None)
        status = declared[held]
        cert = 'unknown' if status == 'not-implemented' else fit['certified']
        if not cap or (cap['status'], cap['certified'], cap['eligible']) != (status, cert, 'true'):
            raise ValueError(f'capabilities: missing or inconsistent row for {family} / {held}')
        result[held] = (status if free else 'evaluation', conditions.get(held, ''))
    return result


def collect(metadata, atlas, audit, supplement, capabilities):
    graded, verdicts = index(atlas, 'atlas'), index(audit, 'audit')
    written, caps = index(supplement, 'supplement'), index(capabilities, 'capabilities')
    if graded.keys() != verdicts.keys():
        raise ValueError(f'atlas and audit differ at {min(graded.keys() ^ verdicts.keys())}')
    eligible = {f: m for f, m in metadata.items() if m.get('stage') != 'dpqr' or 'existence' in m}
    check_supplement(eligible, {f for f, _ in graded}, supplement)
    rows = []
    for family, meta in sorted(metadata.items()):
        names = sorted(p['name'] for p in meta['params'])
        if not names or len(set(names)) != len(names):
            raise ValueError(f'{family}: missing or duplicate parameters')
        params = {held_key(held): '+'.join(sorted(set(names) - set(held)))
                  for n in range(len(names) + 1) for held in combinations(names, n)}
        support = software(family, meta, params, caps)
        for held, free in params.items():
            key = family, held
            record = graded.pop(key, None) or written.pop(key, None)
            if record and record['free'] != free:
                raise ValueError(f'{key}: expected free parameters {free}')
            lean = evidence = attainment = failure = uniqueness = ''
            if key in verdicts:
                if (record['criterion_status'], record['criterion_direction'],
                        record['failure_status'], record['failure_direction']) != ('lean', 'iff', 'lean', 'exact'):
                    raise ValueError(f'{key}: review existence grades before rendering')
                source = 'graded'
                attainment, failure = 'iff (Lean)', 'exact (Lean)'
                verdict = verdicts[key]
                uniqueness = VERDICT[verdict['met_by']]
                lean = verdict['rule_in_lean']
                evidence = verdict['extra_evidence']
            elif record:
                source = 'supplement'
                attainment, failure = record['attainment'], record['failure']
                uniqueness, evidence = record['uniqueness'], record['evidence']
            else:
                source = 'ungraded'
            status, condition = support[held]
            rows.append(dict(family=family, held=held, free=free, source=source,
                             attainment=attainment, failure=failure, uniqueness=uniqueness,
                             uniqueness_rule_in_lean=lean, package=status, restriction=condition,
                             family_certified=meta['fit']['certified'] if status == 'implemented' else '',
                             extra_evidence=evidence))
    for name, unused in [('atlas', graded), ('supplement', written), ('capabilities', caps)]:
        if unused:
            raise ValueError(f'{name}: unexpected {min(unused)}')
    return rows


def render(metadata, rows):
    packages = Counter(r['package'] for r in rows)
    sources = Counter(r['source'] for r in rows)
    omitted = sum(r['source'] == 'ungraded' and bool(r['free']) for r in rows)
    out = ['# Results and package support by hold set', '',
           f'**{len(metadata)} families · {len(rows)} base regimes.** '
           f'{sources["graded"]} have [board grades](BOARD.md), '
           f'{sources["supplement"]} have [written reviews](research/existence-atlas/supplement.csv) '
           f'and {sources["ungraded"]} have no entry in either inventory. '
           f'The last group includes {omitted} with free parameters and '
           f'{sources["ungraded"] - omitted} fully held. '
           'The [law-closure results](research/law-closure/extra.csv) for additional hold sets '
           'address a separate question.', '',
           '| Declared package support | Hold sets |', '|---|---:|']
    for status, count in packages.most_common():
        out.append(f'| {status} | {count} |')
    out += ['', '## Reading a row', '',
            '- **Mathematics.** Read the [atlas](research/existence-atlas/atlas.csv) for exact conditions '
            'and the [uniqueness audit](research/evaluations/2026-12-21-uniqueness-audit/regimes.csv) '
            'for the verdict given attainment. “iff” means necessary and sufficient. '
            '“a.e.” means almost everywhere under the stated sample conditions. '
            'An exact criterion can allow several maximizers.',
            '- **Grade.** Stars apply to [uniqueness](COMPLETION.md#lean-and-board-grades). '
            'A count tie can have three stars with a separately checked witness. '
            '“Written” reports the supplement without assigning a Lean grade. '
            '“Ungraded” means neither inventory lists this hold set. Only “open” identifies an open question.',
            '- **Package.** These are [declarations](validation/capabilities.csv) for base models. '
            'A “no-mle” declaration concerns the entire regime. A binding may still return '
            'an unsupported call. “not-implemented” makes no claim about existence. '
            'Evaluation holds every parameter fixed. Probability only means the family has no fitter. '
            'See the dossier for domains, held values, exceptions and defaults. '
            'Check [modifiers](research/existence-atlas/modifier-overview.md) separately.',
            '- **Certification.** The dossier rates the family method across its supported fits. '
            'Read the [outcome of each call](COMPLETION.md#what-a-call-can-claim) for its guarantee. '
            'This table records no numerical test verdicts.', '',
            'Regenerate with `just regimes`, export with `just regimes --csv` and check the '
            'sources and generated pages with `just board --check`.', '', '## Families', '']
    for letter, families in groupby(sorted(metadata), key=lambda f: f[0]):
        out.append(f'- **{letter.upper()}** ' + ' · '.join(f'[{f}](#{f})' for f in families))
    for family, group in groupby(rows, key=lambda r: r['family']):
        cases = list(group)
        meta = metadata[family]
        dossier = (DIST / family / 'README.md').relative_to(ROOT)
        summary = f'[{meta["name"]}](../{dossier})'
        if meta.get('stage') == 'dpqr':
            summary += ' · Probability functions only'
        else:
            summary += f' · Method certification **{meta["fit"]["certified"]}**'
        if cases[0]['source'] == 'supplement':
            notes = dict.fromkeys(note for r in cases if r['source'] == 'supplement'
                                  for note in r['extra_evidence'].split(';'))
            summary += ' · ' + ' · '.join(f'[Review {i}](research/evaluations/{note})'
                                          for i, note in enumerate(notes, 1))
        out += ['', f'### {family}', '', summary, '',
                '| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |',
                '|---|---|---|---|---|---|---|']
        for row in cases:
            verdict = row['uniqueness']
            grade = 'ungraded'
            if row['source'] == 'graded':
                grade = stars(STARS[row['uniqueness_rule_in_lean']])
                if row['extra_evidence']:
                    verdict = f'[{verdict}](research/evaluations/{row["extra_evidence"]})'
            if row['source'] == 'supplement':
                grade = 'written'
            package = row['package']
            if row['restriction']:
                package += ' · ' + row['restriction']
            cells = [row['held'], row['free'], row['attainment'], row['failure'], verdict, grade, package]
            out.append('| ' + ' | '.join((s or '—').replace('|', r'\|') for s in cells) + ' |')
        if meta.get('fit', {}).get('certified') == 'partial':
            out += ['', '<details>', '<summary>Certification scope from the dossier</summary>', '',
                    meta['fit']['note'].strip(), '', '</details>']
    return '\n'.join(out) + '\n'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--check', action='store_true', help='check the saved table against current inputs')
    mode.add_argument('--csv', action='store_true', help='write filterable rows to stdout')
    args = parser.parse_args()
    data = inputs()
    rows = collect(*data)
    if args.csv:
        writer = csv.DictWriter(sys.stdout, fieldnames=rows[0], lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
        return
    text = render(data[0], rows)
    if args.check:
        if not PAGE.is_file() or PAGE.read_text(encoding='utf-8') != text:
            sys.exit('dev/REGIMES.md is out of date. Run just regimes')
        print(f'regimes ok ({len(rows)} hold sets)')
    else:
        PAGE.write_text(text, encoding='utf-8')


if __name__ == '__main__':
    try:
        main()
    except ValueError as exc:
        sys.exit(str(exc))
