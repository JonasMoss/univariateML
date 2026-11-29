#!/usr/bin/env python3
"""Check completed chunks, independently replay the map, and draw its PNG."""
import argparse
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
import csv
from fractions import Fraction
import hashlib
import itertools
import json
from math import comb
from pathlib import Path
from time import perf_counter

from mpmath import mp

from certify import SCALE, bounds_sum, exact_height, increment, log_sum, sign
from run_search import FRONTIER, jobs


def read_chunk(path):
    for line in path.read_text().splitlines():
        yield line.split('\t')


def map_rows(root, panel):
    kind = 'bimodal' if panel == 'map' else 'continuous'
    for path in sorted((root/panel).glob('*.tsv')):
        for row in read_chunk(path):
            if row[0] != kind:
                continue
            n,m = map(int,row[1:3])
            data = sorted(tuple(map(int,v.split(':'))) for v in row[3].split(','))
            (a,k),(b,multiplicity) = data
            assert b == m and k+multiplicity == n
            if panel == 'map':
                left,right = map(int,row[4:6])
                assert left == m
                values = (left,right)
            else:
                values = row[4:6]
            yield (n,a,b,k,*values,int(row[6]))


def verified_integer(row):
    n,a,b,k,left,right,order = row
    sample = {a:k,b:n-k}
    assert left==b and right>=left+2
    directions = [sign(increment(sample,z)) for z in (left,right-1,right)]
    assert directions == [-1,1,-1]
    if order in (-1,1):
        gap = bounds_sum(increment(sample,z) for z in range(left,right))
        assert sign(gap) == order
    elif order == 0:
        assert exact_height(sample,right) == exact_height(sample,left)
    else:
        assert order == 2


def verified_continuous(row):
    n,a,b,k,lo,hi,order = row
    mp.dps = 42
    mean = mp.mpf(k*a+(n-k)*b)/n
    x = b+mp.mpf(lo)
    y = b+mp.mpf(hi)

    def score(z):
        return (n*(mp.digamma(z+1)+mp.log1p(-mean/z))
                -k*mp.digamma(z-a+1)-(n-k)*mp.digamma(z-b+1))

    def height(z):
        return (n*(mp.loggamma(z+1)+(z-mean)*mp.log(z-mean)-z*mp.log(z))
                -k*mp.loggamma(z-a+1)-(n-k)*mp.loggamma(z-b+1))

    assert score(b) < 0 < score(x) and score(y) < 0, row
    midpoint = (x+y)/2
    assert mp.sign(height(midpoint)-height(b)) == order, row


def verify_batch(item):
    path, panel, rows = item
    if path.exists():
        saved = json.loads(path.read_text())
        assert saved["rows"] == len(rows)
        assert saved["sha256"] == hashlib.sha256(repr(rows).encode()).hexdigest()
        return saved["rows"]
    check = verified_integer if panel == 'map' else verified_continuous
    for row in rows:
        check(row)
    result = dict(rows=len(rows), sha256=hashlib.sha256(repr(rows).encode()).hexdigest())
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(result)+"\n")
    tmp.replace(path)
    return len(rows)


def check_map(rows, panel, root, workers):
    target = root/panel
    target.mkdir(parents=True,exist_ok=True)
    items = [(target/f'{n:03d}.json',panel,list(same))
             for n,same in itertools.groupby(rows,lambda row: row[0])]
    start = perf_counter()
    def tally(results):
        checked = 0
        for i,count in enumerate(results,1):
            checked += count
            if i % 25 == 0:
                print(f"{panel} replay: {i} n-strata, {checked} rows",flush=True)
        return checked

    if workers == 1:
        checked = tally(map(verify_batch,items))
    else:
        with ProcessPoolExecutor(max_workers=workers) as pool:
            checked = tally(pool.map(verify_batch,items))
    assert checked == len(rows)
    return dict(rows=checked, seconds=perf_counter()-start, workers=workers)


def collect(root,panel):
    cols = ('underdispersed','variation_0','variation_1','variation_2','variation_3',
            'inspected','evaluations','ties','unresolved','bimodal')
    timing = json.loads((root/panel/'timing.json').read_text())
    all_summaries = []
    detail = []
    open_rows = []
    expected = set()
    chunk_seconds = 0
    for mode,n,maxima in jobs(panel):
        key = f'{mode}-{n:03d}-{maxima[0]:04d}'
        summaries = []
        expected.add(key)
        for row in read_chunk(root/panel/(key+'.tsv')):
            if row[0] == 'summary':
                found, m = map(int,row[1:3])
                assert found == n
                columns = tuple(map(int,row[3:]))
                assert len(columns) == len(cols)
                all_summaries.append((n,m,*columns))
                summaries.append(m)
            elif row[0] in ['bimodal','continuous']:
                detail.append(row)
            elif row[0].startswith('open') or row[0] == 'increment_tie':
                open_rows.append(row)
            elif row[0] == 'seconds':
                chunk_seconds += float(row[1])
        assert tuple(summaries) == ((0,) if panel == 'two-minimum' else maxima)
    assert expected == {p.stem for p in (root/panel).glob('*.tsv')}
    totals = {key:sum(row[i+2] for row in all_summaries)
              for i,key in enumerate(cols)}
    assert totals['bimodal'] == len(detail)
    return dict(totals=totals,timing=timing,chunk_seconds=chunk_seconds,rows=all_summaries,
                witnesses=detail if panel not in ('map','continuous-map') else [],
                unresolved_details=open_rows)


def resolve_continuous_shifts(data):
    """Audit any first-negative shift beyond the finite search window."""
    zeta_lower = sum(Fraction(1,j*j) for j in range(1,65))
    resolved = []
    pending = []
    for row in data["unresolved_details"]:
        if row[0] != "open_continuous_shift":
            pending.append(row)
            continue
        counts = dict(tuple(map(int,pair.split(':'))) for pair in row[1].split(','))
        m = max(counts)
        n = sum(counts.values())
        delta = Fraction(sum((m-x)*c for x,c in counts.items()),n)
        e_harmonic_two = sum(Fraction(c,n)*sum(Fraction(1,j*j) for j in range(1,m-x+1))
                             for x,c in counts.items())
        upper = 1/delta+e_harmonic_two-zeta_lower
        if upper < 0:
            resolved.append(dict(n=n, deficits=sorted((m-x,c) for x,c in counts.items()),
                                 slope_limit_upper=str(upper)))
        else:
            pending.append(row)
    data["totals"]["unresolved"] -= len(resolved)
    data["unresolved_details"] = pending
    data["slope_limit_resolutions"] = resolved


def resolve_integer_shifts(data):
    """Check the limiting initial derivative of the interpolated increment."""
    resolved = []
    pending = []
    for row in data["unresolved_details"]:
        if row[0] != "open_shift" or len(row) != 2:
            pending.append(row)
            continue
        counts = dict(tuple(map(int,pair.split(':'))) for pair in row[1].split(','))
        m = max(counts)
        n = sum(counts.values())
        deficit = sum((m-x)*c for x,c in counts.items())
        _,upper_log = log_sum([(deficit+n,1),(deficit,-1)])
        upper = Fraction(upper_log,SCALE)-sum(Fraction(c,n*(m-x+1)) for x,c in counts.items())
        if upper < 0:
            resolved.append(dict(n=n, deficits=sorted((m-x,c) for x,c in counts.items()),
                                 slope_limit_upper=str(upper)))
        else:
            pending.append(row)
    data["totals"]["unresolved"] -= len(resolved)
    data["unresolved_details"] = pending
    data["slope_limit_resolutions"] = resolved


def prior_counts(root, data):
    rows = data["rows"]
    prior = root.parent/'2026-11-29-binom-unimodal-data'
    for filename,limit in [('exhaustive.json',20),('n9.json',12)]:
        previous = json.loads((prior/filename).read_text())
        for region in previous['strata']:
            current = sum(row[2] for row in rows if row[0] == region['n'] and row[1] <= limit)
            assert current == region['underdispersed'], (region, current)


def raw_count(frontier):
    # Number of multisets in each stated region, including constants.
    return sum(comb(n+m,n) for n,m in frontier.items())


def plot(data, output):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from matplotlib.lines import Line2D

    fig,axes = plt.subplots(2,3,figsize=(11.5,7.4),sharex=True,sharey=True)
    colors = {1:'#007b83', -1:'#b55420'}
    markers = {1:'o', 2:'^', 3:'s'}
    for i,panel in enumerate(('map','continuous-map')):
        for j,a in enumerate((0,25,100)):
            ax = axes[i,j]
            present = [row for row in data[panel] if row[1] == a]
            if i==0:
                ax.set_title(f'Low value $a={a}$')
            if j==0:
                label = 'Integer profile' if i==0 else 'Continuous profile'
                ax.set_ylabel(label+'\nGap $b-a$')
            for order in (-1,1):
                for count in (1,2,3):
                    points = [(n,b-x) for n,x,b,k,*_,o in present
                              if min(k,3)==count and o==order]
                    if points:
                        n,gap = zip(*points)
                        ax.scatter(n,gap,color=colors[order],marker=markers[count],
                                   s=12,linewidths=0,alpha=.88)
            ax.set_xlim(18,243)
            ax.set_ylim(0,151)
            ax.set_xticks([75,125,175,225])
            ax.grid(alpha=.18,linewidth=.7)
            ax.set_axisbelow(True)
            ax.spines[['top','right']].set_visible(False)
            if i==1:
                ax.set_xlabel('Sample length $n$')
    winner = [Line2D([],[],linestyle='none',marker='o',color=colors[o],label=label)
              for o,label in [(-1,'Endpoint higher'),(1,'Interior higher')]]
    classes = [Line2D([],[],linestyle='none',marker=m,color='#47525c',label=label)
               for m,label in [('o','$k=1$'),('^','$k=2$'),('s',r'$k\geq3$')]]
    if not any(r[3]>=3 for rows in data.values() for r in rows):
        classes.pop()
    fig.legend(handles=winner+classes,loc='lower center',ncol=len(winner+classes),
               frameon=False,bbox_to_anchor=(.5,.015))
    fig.suptitle('Certified bimodality of the two-valued binomial size profile',
                 y=.97,fontsize=16)
    fig.subplots_adjust(left=.10,right=.98,bottom=.12,top=.86,wspace=.12,hspace=.20)
    fig.savefig(output,dpi=170)
    plt.close(fig)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('data',type=Path)
    parser.add_argument('--workers',type=int,default=4,choices=range(1,5))
    parser.add_argument('--prepare-replay',action='store_true')
    args = parser.parse_args()
    root = args.data
    inputs = ('exhaustive','deficits','unrestricted-deficits','continuous-deficits',
              'two-minimum','map','continuous-map')
    if args.prepare_replay:
        for panel in inputs[-2:]:
            rows = list(map_rows(root/'chunks',panel))
            print(panel,check_map(rows,panel,root/'replay',args.workers),flush=True)
        return
    summary = {panel:collect(root/'chunks',panel) for panel in inputs}
    prior_counts(root,summary['exhaustive'])
    resolve_continuous_shifts(summary['continuous-deficits'])
    for panel in ('deficits','unrestricted-deficits','two-minimum'):
        resolve_integer_shifts(summary[panel])
    summary['exhaustive']['raw_multisets'] = raw_count(FRONTIER)
    summary['small_shapes'] = {'strata':json.loads((root/'small-shapes.json').read_text()),
                              'tightened':json.loads((root/'small-shapes-tightened.json').read_text())}
    shape_data = summary['small_shapes']
    assert [r['n'] for r in shape_data['tightened']] == list(range(2,46))
    remaining = {(row['n'],i):parts for row in shape_data['tightened']
                 for i,parts in enumerate(row['remaining'])}
    final_shapes = []
    for path in sorted((root/'larger-deficit-replay').glob('*.json')):
        n,i = map(int,path.stem.split('-'))
        result = json.loads(path.read_text())
        assert remaining.pop((n,i)) == result['deficits'] and result['n'] == n
        assert any(row[0] == 'shift_tail' for row in result['rows'])
        assert all(result['summary'][key] == 0 for key in ('unresolved','ties','bimodal'))
        final_shapes.append(result)
    assert not remaining
    shape_data['direct_replays'] = final_shapes
    for key in ('strata','tightened'):
        for row in shape_data[key]:
            row['remaining_count'] = len(row.pop('remaining'))
    clusters = [json.loads(path.read_text()) for path in sorted((root/'cluster-final').glob('*.json'))]
    assert [row['n'] for row in clusters] == list(range(2,95))
    assert not any(item['margin'] > 0 for row in clusters for item in row['float_nominations'])
    summary['cluster_screen'] = dict(shapes=sum(row['shapes'] for row in clusters),
                                     shifts=sum(row['shifts_tested'] for row in clusters),
                                     seconds=sum(row['seconds'] for row in clusters))
    summary['map']['raw_pairs'] = sum((n-1)*250*251//2 for n in range(2,241))
    maps = {}
    for panel in inputs[-2:]:
        rows = list(map_rows(root/'chunks',panel))
        assert len(rows)==len({row[:4] for row in rows})
        assert len(rows)==summary[panel]['totals']['bimodal']
        summary[panel]['independent_checks'] = check_map(rows,panel,root/'replay',args.workers)
        rows.sort(key=lambda row:(row[0],row[2],row[1],row[3]))
        summary[panel]['first'] = rows[0]
        summary[panel]['by_k'] = [dict(k=k,endpoint=end,interior=inside)
            for k in sorted({row[3] for row in rows})
            for end,inside in [(sum(row[3]==k and row[-1]<0 for row in rows),
                                sum(row[3]==k and row[-1]>0 for row in rows))]]
        filename = ('two-valued-integer.csv' if panel=='map' else 'two-valued-continuous.csv')
        with (root/filename).open('w',newline='') as f:
            writer = csv.writer(f,lineterminator='\n')
            positions = (('endpoint_N','interior_N') if panel=='map'
                         else ('interior_offset_lower','interior_offset_upper'))
            writer.writerow(('n','a','b','k',*positions,'winner'))
            winner = {1:'interior',-1:'endpoint',0:'tie',2:'unresolved'}
            writer.writerows((*row[:-1],winner[row[-1]]) for row in rows)
        maps[panel] = rows
        print(panel,summary[panel]['independent_checks'],flush=True)
    continuous_order = {row[:4]:row[-1] for row in maps['continuous-map']}
    flips = 0
    for row in maps['map']:
        order = row[-1]
        other = continuous_order[row[:4]]
        if order == 1:
            assert other == 1
        flips += (order == -1 and other == 1)
    summary['map_comparison'] = dict(all_integer_bimodal_also_continuous=True,
                                     endpoint_to_interior=flips)
    plot(maps,root/'two-valued-peaks.png')
    # Leave the chunk-level summary rows in the TSVs.
    for section in summary.values():
        section.pop('rows',None)
    (root/'summary.json').write_text(json.dumps(summary,indent=2)+'\n')


if __name__ == '__main__':
    main()
