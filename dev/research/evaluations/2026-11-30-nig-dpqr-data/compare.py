"""Replay density, CDF, quantile and Bessel comparisons under one CPU slot."""
from collections import defaultdict
import argparse
from functools import cache
from itertools import combinations
import json
import math
import os
from pathlib import Path
import statistics
import subprocess
import sys

import mpmath as mp

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
INCLUDE = ROOT/'univariateML-cpp/include'
FAMILY = INCLUDE/'cppunivariate/distributions/nig'
sys.path.insert(0,str(FAMILY))
from truth import GRID, build


@cache
def bessel_reference(n, z):
    if z < mp.mpf('1e12'):
        with mp.extradps(15):
            return mp.besselk(n,z)*mp.exp(z)
    term = total = mp.mpf(1)
    for k in range(1,9):
        term *= (4*n*n-(2*k-1)**2)/(8*k*z)
        total += term
    return mp.sqrt(mp.pi/(2*z))*total


def probes():
    result = {float(mp.power(10, mp.mpf(i)/4)) for i in range(-1292,1233)}
    result.update([math.nextafter(0.,1.),sys.float_info.max])
    for switch in (float.fromhex('0x1p-1024'),1e-5,32.):
        result.add(switch)
        for d in (0.,math.inf):
            x=switch
            for _ in range(20):
                x=math.nextafter(x,d)
                result.add(x)
    for i in range(1,100):
        result.add(10**(-5+7*i/100))
    return sorted(x for x in result if x>0 and math.isfinite(x))


def compile_probe(double_only):
    scratch = ROOT/'build/scratch'
    scratch.mkdir(parents=True,exist_ok=True)
    target = scratch/('nig-compare-double' if double_only else 'nig-compare-native')
    command = [os.getenv('CXX','g++'),'-O2','-std=c++17',f'-I{INCLUDE}']
    boost = subprocess.check_output(['Rscript','-e','cat(system.file("include", package="BH"))'],text=True)
    if boost:
        command.append(f'-I{boost}')
    if double_only:
        command.append('-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS')
    subprocess.run([*command,str(HERE/'compare.cpp'),'-o',target],check=True)
    return target


def tail_error(actual, expected):
    if actual==expected:
        return 0.
    if not math.isfinite(actual):
        return math.inf
    return abs(actual-expected)/abs(expected) if expected else abs(actual)


def compare(target, data):
    points, densities = [], []
    for index,x,ld,ll,lu in data['values']:
        if isinstance(x,str):
            continue
        ll,lu = float(ll),float(lu)
        left = ll < lu
        points.append((index,x,left,min(ll,lu), max(ll,lu)))
        densities.append((index,x,float(ld)))
    k_points = [(order,z) for order in (0,1) for z in probes()]
    commands = [f'k {order} {z!r}' for order,z in k_points]
    for index,x,lower,_,_ in points:
        commands.extend('p '+' '.join(map(str,[*data['parameters'][index],x,int(side)]))
                        for side in [lower,not lower])
    quantiles = [(i,lower,logp,p,q) for i,lower,logp,p,q,*_ in data['quantiles']
                 if not isinstance(p,str) and not isinstance(q,str)]
    commands.extend('q '+' '.join(map(str,[*data['parameters'][i],p,lower,logp]))
                    for i,lower,logp,p,_ in quantiles)
    commands.extend('d '+' '.join(map(str,[*data['parameters'][i],x,0])) for i,x,_ in densities)
    output = iter(subprocess.check_output([target],input='\n'.join(commands)+'\n',text=True).splitlines())
    bessel = {}
    for order,z in k_points:
        scaled, log_scaled = map(float,next(output).split())
        ref = bessel_reference(order,mp.mpf(z))
        if ref>mp.mpf(sys.float_info.max):
            value, rounded, metric = log_scaled, float(mp.log(ref)), 'log'
        else:
            value, rounded, metric = scaled, float(ref), 'scaled'
        error = float(abs(mp.mpf(value)-ref)/math.ulp(rounded)) if metric=='scaled' else abs(value-rounded)/math.ulp(rounded)
        key = f'K{order} {metric}'
        record = bessel.setdefault(key,dict(count=0,max_ulp=0))
        record['count']+=1
        if error>record['max_ulp']:
            record.update(max_ulp=error,z=z)

    routes = ('shipped','density','IG mixture','Temme','Temme asymptotic')
    blocks, agreement = defaultdict(list), defaultdict(list)
    for index, x, lower, small, large in points:
        for direct, expected in [(True,small),(False,large)]:
            cells=list(map(float,next(output).split()))
            region=GRID[index][0]
            for route,value,time in zip(routes,cells[::2],cells[1::2]):
                blocks[region,route].append((x,direct,value,time,expected))
            if direct:
                for (name,a),(other,b) in combinations(zip(routes,cells[::2]),2):
                    if a<=0 and b<=0 and math.isfinite(a) and math.isfinite(b):
                        agreement[region,name,other].append(abs(a-b)/abs(expected))

    table = []
    for (region,route),rows in blocks.items():
        finite = [r for r in rows if math.isfinite(r[2]) and r[2]<=0]
        small = [r for r in finite if r[1]]
        natural = [abs(math.expm1(v-e)) if abs(v-e)<700 else math.inf
                   for _,_,v,_,e in small if e>=math.log(sys.float_info.min)]
        logs = [tail_error(v,e) for _,_,v,_,e in small]
        table.append(dict(region=region,route=route,values=len(rows),
                          failures=len(rows)-len(finite),small_values=len(small),
                          max_relative_probability=max(natural,default=None),
                          max_scaled_log=max(logs,default=None),
                          max_scaled_complement_log=max((tail_error(v,e) for _,is_small,v,_,e in finite
                                                        if not is_small),default=None),
                          median_us=statistics.median(t for _,_,_,t,_ in finite) if finite else None))
    inverses = defaultdict(list)
    for i,lower,logp,p,expected in quantiles:
        cells = list(map(float,next(output).split()))
        for route,value,time in zip(routes,cells[::2],cells[1::2]):
            error = (abs((value-expected)/expected) if expected else abs(value))
            inverses[GRID[i][0],route].append((error,time))
    inverse_table = []
    for (region,route),samples in inverses.items():
        finite = [(e,t) for e,t in samples if math.isfinite(e)]
        inverse_table.append(dict(region=region,route=route,values=len(samples),
                                  failures=len(samples)-len(finite),
                                  max_relative_x=max((e for e,_ in finite),default=None),
                                  median_us=statistics.median(t for _,t in finite) if finite else None))
    density = defaultdict(list)
    for i,x,expected in densities:
        value = float(next(output))
        error = abs(value-expected)/max(1.,abs(expected)) if value!=expected else 0.
        density[GRID[i][0]].append((error,x))
    return dict(bessel=bessel,table=table,inverse_table=inverse_table,
                density_table=[dict(region=r,scaled_log_error=max(samples)[0],x=max(samples)[1])
                               for r,samples in density.items()],
                pairwise_table=[dict(region=region,route=route,other=other,
                                     common_rows=len(rows),max_relative_log=max(rows))
                                for (region,route,other),rows in agreement.items()])


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--refresh-reference',action='store_true',
                   help='recompute both tails with 70-digit mpmath before comparing')
    opts=p.parse_args()
    mp.mp.dps=70
    reference=json.loads((FAMILY/'truth.json').read_text())
    if opts.refresh_reference:
        for i,theta in enumerate(reference["parameters"]):
            ref=build(dict(zip(reference['parameter_names'],map(mp.mpf,theta))),None)
            for row in reference['values']:
                if row[0]==i and not isinstance(row[1],str):
                    row[3:]=map(float,ref.tails(mp.mpf(row[1])))
    for tag,double_only in [('native',False),('double',True)]:
        result=compare(compile_probe(double_only),reference)
        (HERE/f'comparison-{tag}.json').write_text(json.dumps(result,indent=2,allow_nan=False)+'\n')


if __name__=='__main__':
    main()
