"""Reproduce a source audit. No Lean declaration is changed or assumed dead."""
from collections import Counter, defaultdict
from pathlib import Path
import csv
import io
import re
import sys
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1] / "lean" / "Asymptotics"

# Inclusive physical source lines at ea2a97166. Only code lines are charged.
# Each cohort is a proposed joint migration, not a family-by-family guarantee.
BLOCKS = {
    "StudentRegular": ("Student", "36-44 51-124 189-234 626-636 641-657 717-752 768-824 879-910"),
    "StudentHeavy": ("Student", "140-187 415-434 450-506 558-589"),
    "StudentSmallDf": ("Student", "298-308 385-403 418-472 524-551"),
    "SlashMoments": ("Smooth", "38-48 80-90 95-109 169-204 220-276 383-410"),
    "SkewStudentMoments": ("Smooth", "42-52 84-94 99-113 173-208 224-278 334-361"),
    "SkewNormalInteriorMoments": ("Smooth", "47-56 87-97 102-116 174-207 222-276 417-444"),
    "EMGLocal": ("Smooth", "81-82 99-107 111-113 117-120 140-153 159-175 294-317 359-361 364-365 373-395 420-422 431-438 444-454 463-484 490-495 501-505 534-560 714-781"),
    "BurrLocal": ("Smooth", "135-180 344-451 464-488 565-606"),
    "LomaxRegular": ("Smooth", "70-72 95-127 230-425"),
    "DiscreteWeibullMoments": ("Smooth", "156-161 212-278 317-355"),
    "HuberLocal": ("Join", "396-429"),
    "HuberExpectation": ("Join", "70-177 196-279 299-344 368-432"),
    "HuberLimit": ("Join", "35-78"),
    "TwoPieceNormalLocal": ("Join", "145-155 366-401"),
    "TwoPieceNormalExpectation": ("Join", "90-178 197-323 347-411"),
    "TwoPieceNormalLimit": ("Join", "39-82"),
    "TwoPieceStudentLocal": ("Join", "223-233"),
    "TwoPieceStudentExpectation": ("Join", "50-139 158-243"),
    "TwoPieceStudentLimit": ("Join", "22-46"),
    "Laplace": ("Laplace", "33-34 40-162 229-265 271-336 611-812"),
}
# Tags are a search aid only. Never extrapolate tag counts to lines saved.
TAG = re.compile(r'hess|^localLikelihood|^(score_deriv|gradient_deriv|hasFDerivAt_score)$', re.I)
DECL = re.compile(r"^(?:@\[.*?\]\s*)?(?:(?:private|public|protected|noncomputable)\s+)*(?:theorem|lemma|def|abbrev|structure|instance)\s+([^\s:({\[]+)")
IMP = re.compile(r'^(?:public )?import (?:all )?Asymptotics\.([\w.]+)')
CONTROL = ["LocScale/Normal", "LogLocScale/Weibull", "ExpFamily/Families/Beta",
           "ExpFamily/Families/Gamma", "Families/Beta", "Families/Gamma"]


def strip(source):
    """Drop nested Lean comments, keep physical indices. Strings stay on a line."""
    level = 0
    for line in source.splitlines():
        out, quote = "", False
        i = 0
        while i < len(line):
            if not quote and line.startswith("/-", i):
                level += 1
                i += 2
            elif level and line.startswith("-/", i):
                level -= 1
                i += 2
            elif level:
                i += 1
            elif not quote and line.startswith("--", i):
                break
            else:
                if line[i] == '"' and (not i or line[i-1] != "\\"):
                    quote = not quote
                out += line[i]
                i += 1
        yield out.rstrip()
    assert level == 0


# Keep the original candidate ranges and dependency counts reproducible.
# Compare the complete edited modules separately, including the shared proof.
PAIR = {f"Families/{family}{part}" for family in ("Huber", "TwoPieceNormal")
        for part in ("Local", "Expectation", "Limit")}
SHARED = "Chaining/DominatedC1"
SMOOTH = {"Families/SlashMoments", "Families/SkewNormalInteriorMoments",
          "Families/SkewStudentMoments", "Families/GedRegularMoments"}
STUDENT = {f"Families/Student{part}" for part in ("Regular", "Heavy", "SmallDf")}
STUDENT_CONSUMERS = {f"Families/Student{part}" for part in (
    "Reported", "HeavyReported", "Near", "Held", "SmallDfConfine", "HeldSmallDf", "Nuisance")}
SCORE = "Basic/DominatedScore"
HELD = {"LocScale/Gumbel", "Families/GumbelHeld",
        "Families/CauchyLocScale", "Families/CauchyHeld"}
RATIOS = {f"Families/{family}Moments" for family in (
    "DiscreteWeibull", "ShiftedGompertz", "Bhatt")}
INDEPENDENT = {"Intrinsic/ScoreChart", "Intrinsic/Frame", "Intrinsic/RegularChart", "Intrinsic/PointwiseChart",
               "Intrinsic/ParameterChart", "Intrinsic/PowerFeature", "Intrinsic/Efficiency"}
ADDED = {"Intrinsic/Affinity", "Basic/LipschitzScore", "Intrinsic/Centering"}


def headers(source):
    """Public theorem signatures, including all hypotheses and the conclusion."""
    declarations = dict(re.findall(r'^theorem (\w+)(.*?)(?= :=(?: by)?$)', source, re.M | re.S))
    assert len(declarations) == len(re.findall(r"^theorem ", source, re.M))
    return declarations



GED_BASE = 'ea2a97166'
GED_ADDED = 'GedCuspCoordinates'
GED_ORIGINAL = ('GedCuspLocationLimit', 'GedCuspScalarTail', 'GedFixedShapeMoments',
            'GedFixedShapeMean', 'GedFixedShapeTail', 'GedFixedShapeJoint',
            'GedFixedShapeReported', 'SgedFixedShapeTail')


def original_module(module):
    return subprocess.check_output(
        ['git', 'show', f'{GED_BASE}:dev/lean/Asymptotics/{module}.lean'],
        cwd=ROOT, text=True)


def ged_original(name):
    return original_module('Families/' + name)


def check_ged():
    before = after = 0
    old_headers, new_headers = {}, {}
    old_names, new_names = set(), set()
    for name in (*GED_ORIGINAL, GED_ADDED):
        src = (ROOT / 'Families' / (name + '.lean')).read_text()
        old = '' if name == GED_ADDED else ged_original(name)
        a, b = (sum(map(bool, strip(t))) for t in (old, src))
        before += a
        after += b
        print(name, a, b, a-b)
        for text, headers, names in [(old, old_headers, old_names), (src, new_headers, new_names)]:
            names.update(m[1] for m in map(DECL.match, strip(text)) if m)
            for m in re.finditer(r'^theorem (\w+)\b(.*?)(?= :=(?: by)?\s*$)', text, re.M | re.S):
                headers[m[1]] = m[2]
        if name in ('GedFixedShapeReported', 'GedFixedShapeMoments', 'SgedFixedShapeTail'):
            assert old.split('set_option', 1)[1] == src.split('set_option', 1)[1]
    for endpoint in ('location_mle_limit', 'held_reported_mle_limit', 'joint_consistent',
                     'joint_rate_mle_limit', 'held_shape_reported_mle_limit',
                     'held_reported_finLogLikelihood_eq', 'reported_information'):
        assert old_headers[endpoint] == new_headers[endpoint], endpoint
    for name in old_headers.keys() & new_headers.keys():
        assert old_headers[name] == new_headers[name], name
    retired = set("""scoreError scoreError_bound radiusError radius_bdd radius_nonempty
        radius_nonneg Lmod Lmod_sq Lmod_bounded Lmod_vanish location_shell_tail
        locContrast locContrast_integrable joint_residual_eq joint_residual_integral
        log_quadratic loc_quadratic_bound joint_mean_expansion project localMod
        localMod_bounded localMod_vanish joint_shell_decompose joint_shell_tail""".split())
    assert old_names - new_names == retired
    print("Retired auxiliary declarations", sorted(retired))
    umbrella = (ROOT.parent / 'Asymptotics.lean').read_text().splitlines()
    for name in (*GED_ORIGINAL, GED_ADDED):
        assert umbrella.count(f'public import Asymptotics.Families.{name}') == 1
    after += 1
    print('Including new umbrella import', before, after, before-after)
    return before, after, before-after


TRANSFERS = {
    'Families/BurrRegular': set(),
    'Families/BurrMargins': set(),
    'Families/BurrAffine': set(),
    'Families/Ged': set(),
    'ExpFamily/DataTransform': {'isMaxOn_pullback_iff', 'maximizes_pullback_iff', 'maximizes_shift_iff'},
    'ExpFamily/Basic': set(),
    'Families/InvPareto': set(),
    'Families/BurrTransfer': set(),
}


INCLUSIONS = {
    'Families/LomaxConfine': {'burrChart_mem','burrChart_inj','burr_logDensity','burr_map_exp'},
    'Families/GedUnitShape': set(),
    'Families/LomaxHeld': set(),
    'Families/GPDPositiveJoint': {'positive_lomax_slice'},
    'Families/GPDHeldPositive': set(),
    'Held/Coordinates': {'mean_curve_second'},
    'Held/CoordinateGeneral': {'consistent_near_isometry', 'coordinate_mle_limit_of_consistent'},
    'Families/GedRegularLimit': set(),
    'Families/SgedRegularLimit': set(),
    'Families/SgedLocalMoments': {'scoreIdentities'},
    'Families/GedUnitReportedLimit': {'symmetricScore', 'symmetricInformation', 'symmetricMaximizes'},
}


def check_inclusions():
    before = after = 0
    for name, added in (INCLUSIONS | TRANSFERS).items():
        old = original_module(name)
        src = (ROOT / (name + '.lean')).read_text()
        a, b = (sum(map(bool, strip(t))) for t in (old, src))
        before += a
        after += b
        print(name, a, b, a-b)

        def headers(text):
            matches = re.findall(r'^theorem (\w+)\b(.*?)(?= :=(?: by| rfl| \([^\n]*\)\.\w+| ⟨[^⟩]*⟩)?\s*$)', text, re.M | re.S)
            assert len(matches) == len(re.findall('^theorem ', text, re.M)), name
            return matches

        current = headers(src)
        assert Counter(headers(old)) == Counter(h for h in current if h[0] not in added), name
        assert len(current) == len(headers(old)) + len(added), name
        assert added <= {h[0] for h in current}, name
        if name == 'Families/LomaxConfine':
            check = (HERE / 'frame/CheckLomaxBurr.lean').read_text()
            original = original_module('Families/LomaxRegular')
            assert dict(headers(check))['via_burr'] == dict(headers(original))['mle_limit']
        if name == 'Families/GedRegularLimit':
            check = (HERE / 'frame/CheckSmoothSymmetry.lean').read_text()
            assert dict(headers(check))['smooth_via_sged'] == dict(current)['held_mle_limit_smooth']
    with (HERE / 'frame/settings.csv').open() as f:
        families = {r['family'] for r in csv.DictReader(f)}
    with (HERE / 'frame/inclusions.csv').open() as f:
        routes = list(csv.DictReader(f))
    for r in routes:
        assert {r['child'], r['parent']} <= families, r
        src = (ROOT / 'Families' / (r['module'] + '.lean')).read_text()
        assert re.search(r'\b(?:theorem|def) ' + re.escape(r['declaration']) + r'\b', src), r
    assert {r['module'] for r in routes if r['decision'] == 'implemented'} == {
        name.split('/')[1] for name in INCLUSIONS if name.startswith('Families/')}
    pullback = (ROOT / 'Confine/Pullback.lean').read_text()
    assert (ROOT.parent / 'Asymptotics.lean').read_text().splitlines().count(
        'public import Asymptotics.Confine.Pullback') == 1
    cost = sum(map(bool, strip(pullback))) + 1
    after += cost
    print('Confine/Pullback with import', 0, cost, -cost)
    print('Model inclusions', Counter(r['decision'] for r in routes))
    return before, after, before - after


def main():
    print("GED location and scale / baseline / current / saved")
    ged = check_ged()
    inclusions = check_inclusions()
    umbrella = (ROOT.parent / 'Asymptotics.lean').read_text().splitlines()
    assert umbrella.count('public import Asymptotics.Chaining.DominatedC1') == 1
    assert umbrella.count('public import Asymptotics.Basic.DominatedScore') == 1
    for module in ADDED | INDEPENDENT:
        assert umbrella.count("public import Asymptotics." + module.replace("/", ".")) == 1
    for module in STUDENT_CONSUMERS | {"Families/DiscreteWeibullHeld"}:
        assert (ROOT / (module + ".lean")).read_bytes() == subprocess.check_output(
            ["git", "show", f"ea2a97166:dev/lean/Asymptotics/{module}.lean"], cwd=ROOT)
    changes = [('Umbrella import', 0, 1, -1)]
    smooth = changes.copy()
    reuse = []

    data, edges, refs = {}, {}, defaultdict(set)
    for path in sorted(ROOT.rglob("*.lean")):
        name = str(path.relative_to(ROOT).with_suffix(""))
        # The inventory is frozen at the original source revision.
        if name in {'Families/' + GED_ADDED, 'Confine/Pullback'}:
            continue
        if name in INCLUSIONS or name in TRANSFERS or name in {'Families/' + item for item in GED_ORIGINAL}:
            lines = list(strip(original_module(name)))
        else:
            lines = list(strip(path.read_text()))
        if name in INDEPENDENT:
            print(name, "separate intrinsic addition with import", sum(map(bool, lines)) + 1)
            continue
        if name in ADDED:
            reuse.append((name + " with import", 0, sum(map(bool, lines)) + 1, -sum(map(bool, lines)) - 1))
            continue
        if name in PAIR | SMOOTH | STUDENT | HELD | RATIOS | {SHARED, SCORE}:
            report = smooth if name in SMOOTH | STUDENT or name == SCORE else changes
            if name in HELD | RATIOS:
                report = reuse
            current = sum(map(bool, lines))
            if name in {SHARED, SCORE}:
                report.append((name, 0, current, -current))
                continue
            old = subprocess.check_output(
                ["git", "show", f"ea2a97166:dev/lean/Asymptotics/{name}.lean"],
                cwd=ROOT, text=True)
            if name in HELD:
                pattern = r'^theorem (\S+)(.*?)(?= :=(?: by(?: [^\n]*)?)?$)'
                def held_headers(src):
                    rows = dict(re.findall(pattern, src, re.M | re.S))
                    assert len(rows) == len(re.findall(r'^theorem ', src, re.M))
                    return rows
                assert held_headers(old).items() <= held_headers(path.read_text()).items(), name
            if name in SMOOTH | STUDENT | RATIOS:
                assert headers(old).items() <= headers(path.read_text()).items(), name
            if name in SMOOTH | RATIOS:
                limit = name.removesuffix("Moments") + "Limit.lean"
                original = subprocess.check_output(
                    ["git", "show", f"ea2a97166:dev/lean/Asymptotics/{limit}"], cwd=ROOT)
                # Migrated limits are charged and checked by check_inclusions above.
                if limit.removesuffix('.lean') not in INCLUSIONS:
                    assert original == (ROOT / limit).read_bytes()
                if name == "Families/SkewStudentMoments":
                    bound = "Families/SkewStudentBound.lean"
                    assert (ROOT / bound).read_bytes() == subprocess.check_output(
                        ["git", "show", f"ea2a97166:dev/lean/Asymptotics/{bound}"], cwd=ROOT)
            if name.endswith('Limit'):
                # Only the proof term for localLikelihood can change.
                start = old.index(':= by', old.index('theorem localLikelihood'))
                now = path.read_text()
                assert now.startswith(old[:start] + ':='), name
                assert now.endswith(old[old.index('variable {Ω'):]), name
            lines = list(strip(old))
            before = sum(map(bool, lines))
            report.append((name, before, current, before - current))
        edges[name] = {m[1].replace(".", "/") for l in lines if (m := IMP.match(l))}
        for dep in edges[name]:
            refs[dep].add(name)
        data[name] = lines
    assert {r[0] for r in changes} == PAIR | {SHARED, 'Umbrella import'}
    print("Pair replacement / baseline / current / saved")
    for row in changes:
        print(*row)
    print("Net", *(sum(row[i] for row in changes) for i in (1, 2, 3)))
    assert {r[0] for r in smooth} == SMOOTH | STUDENT | {SCORE, 'Umbrella import'}
    print("Smooth replacement / baseline / current / saved")
    for row in smooth:
        print(*row)
    print("Net", *(sum(row[i] for row in smooth) for i in (1, 2, 3)))
    print("Reuse and new proofs / baseline / current / saved")
    assert len(reuse) == len(HELD | RATIOS | ADDED)
    for row in reuse:
        print(*row)
    combined = changes + smooth + reuse
    print("Combined", *(sum(row[i] for row in combined) for i in (1, 2, 3)))
    print("Including model inclusions", *(inclusions[i-1] + ged[i-1] + sum(row[i] for row in combined)
                                            for i in (1, 2, 3)))
    print("Including GED", *(ged[i-1] + sum(row[i] for row in combined) for i in (1, 2, 3)))
    previous = (HERE / "parallel/counts.txt").read_text()
    prior = int(re.search(r'^Combined \d+ \d+ (\d+)$', previous, re.M)[1])
    print("Increment since first parallel review", sum(row[3] for row in combined) - prior)
    print("Original source audit")
    assert not set(refs).difference(data), set(refs).difference(data)

    def closure(start, graph):
        seen, queue = set(), list(start)
        while queue:
            node = queue.pop()
            if node not in seen:
                seen.add(node)
                queue.extend(graph[node])
        return seen

    def size(modules):
        return len(modules), sum(len(data[k]) for k in modules), sum(
            sum(bool(l) for l in data[k]) for k in modules)

    allmods = set(data)
    intrinsic = {k for k in data if k.startswith('Intrinsic/')}
    families = {k for k in data if k.startswith('Families/')}
    raw = closure(['Intrinsic/RawKernel'], edges)
    print("modules / physical / nonblank code")
    for name, mods in [('all', allmods), ('legacy', allmods-intrinsic),
                       ('Families', families), ('Intrinsic', intrinsic),
                       ('RawKernel intrinsic dependencies incl self', raw & intrinsic),
                       ('legacy importing Intrinsic', closure(intrinsic, refs)-intrinsic)]:
        print(name, *size(mods))
    for name in CONTROL:
        print(name, *size([name]))

    rows, groups, tags = [], defaultdict(set), Counter()
    huber, pair = set(), set()
    selected, seen_runs, duplicated = defaultdict(list), {}, set()
    for name, lines in data.items():
        module = name.split('/')[-1]
        declarations = [(i, m[1]) for i, line in enumerate(lines, 1) if (m := DECL.match(line))]
        hits = [ident for _, ident in declarations if TAG.search(ident)]
        if name in families:
            tags.update(hits)
        # Approximate declaration span to the next nonindented source line.
        screened = 0
        for i, ident in declarations:
            if TAG.search(ident):
                screened += 1
                while i < len(lines) and (not lines[i] or lines[i][0].isspace()):
                    screened += bool(lines[i])
                    i += 1
        cohort, ranges = "", ""
        if name in families or name == 'NonSmooth/Laplace':
            cohort, ranges = BLOCKS.get(module, ("", ""))
        for block in ranges.split():
            lo, hi = map(int, block.split('-'))
            assert lo <= hi <= len(lines), (name, block)
            assert any(lo <= i <= hi for i, _ in declarations), (name, block)
            chunk = [(i, lines[i-1].strip()) for i in range(lo, hi+1) if lines[i-1].strip()]
            selected[name].extend(i for i, _ in chunk)
            # Mark later occurrences of exact 6-line runs across different modules.
            for j in range(len(chunk)-5):
                key = tuple(v for _, v in chunk[j:j+6])
                if module.startswith("Huber"):
                    huber.add(key)
                if module.startswith("TwoPieceNormal") and key in huber:
                    pair.update((name, i) for i, _ in chunk[j:j+6])
                if seen_runs.setdefault(key, name) != name:
                    duplicated.update((name, i) for i, _ in chunk[j:j+6])
            groups[cohort].add(name)
        assert len(selected[name]) == len(set(selected[name]))
        rows.append([name, len(lines), sum(map(bool,lines)), len(refs[name]),
                     len(hits), cohort, ranges, len(selected[name]),
                     sum((name,i) in duplicated for i in selected[name]),
                     ' '.join(sorted(refs[name])), screened])
    assert sum(map(len,groups.values())) == len(BLOCKS)
    print("Family name screen", sum(bool(row[4]) for row in rows if row[0] in families),
          sum(tags.values()),tags.most_common(5))
    print("Family screen code", sum(row[-1] for row in rows if row[0] in families))
    print("Direct old importers of existing shared layers")
    for mod in ['Local/Gaussian', 'Families/LocalDensity', 'Convex/Gaussian', 'Held/CoordinateGeneral']:
        print(mod, len(refs[mod]), len(closure([mod], refs) & families))
    for group, mods in [*groups.items(), ('all selected', set.union(*groups.values()))]:
        print(group, *size(mods), "examined blocks", sum(len(selected[m]) for m in mods),
              "repeated", sum(m in mods for m,_ in duplicated))
    print("Huber runs in two-piece normal", Counter(name for name, _ in pair))
    print("Selected modules with downstream importers outside cohort",
          sum(bool(refs[m]-g) for g in groups.values() for m in g))
    with (HERE/'coverage.csv').open() as f:
        print("Rows by comparison", Counter(r["comparison"] for r in csv.DictReader(f)))
    buf = io.StringIO()
    writer = csv.writer(buf, lineterminator='\n')
    writer.writerow("module physical code direct_importers name_hits cohort inclusive_spans candidate_code repeated_code imported_by screened_code".split())
    writer.writerows(rows)
    out = HERE / 'lean_compression.csv'
    if '--check' in sys.argv:
        assert out.read_text() == buf.getvalue(), 'stale source audit'
    else:
        out.write_text(buf.getvalue())


if __name__ == "__main__":
    main()
