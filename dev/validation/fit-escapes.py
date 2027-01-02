#!/usr/bin/env python3
"""Strict layer: no finite member of the family beats a reported fit.

A supremum that is not attained is approached only while some free
coefficient leaves its domain. So for every case with an estimate, or with
a limit that states its log likelihood, this pushes each free coefficient
out in both directions, refits the others at every step, and compares the
shipped log density there with the reported value. Limits need no formulas
of their own: a limit that beats the fit is beaten already by a member of
the family close to it. Listed and unlisted limits are treated alike.

With every coefficient free, the fit is also compared with the fits of the
families that its dossier names as limits (`limits: model`). Those values
also measure the walk: with --power, the report lists model limits that the
walk did not come within POWER of.

Samples are small on purpose. Each family gets distinct draws from its
golden sample and, on the real line and the half line, normal or lognormal
samples with the same median and spread. Hold sets: every proper subset of
the coefficients, held at the golden estimates.

A member that beats the fit is evaluated again with the independent density
in seam_reference.py. Only a confirmed one is a failure ('escape'). If the
reference disagrees, the shipped density is at fault ('escape:density').
If there is no reference, the case fails as 'escape:unconfirmed'.

This is a search. A pass says that the walk found nothing better, which is
not a proof of a global maximum.

Usage:
  fit-escapes.py [family ...] [--double] [--samples N] [--jobs 4] [--power]
                 [--records FILE] [--prune | --add REF [--match RE]]
"""
import argparse, collections, hashlib, itertools, json, math, os, random, re, shutil, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from density_adapters import density_adapters
from strict_common import ROOT, add_arguments, number, pin_threads, ratchet, snapshot_module

TOL = 1e-7                  # a member must win by TOL*max(1, |logLik|)
POWER = .05
CPU_LIMIT = 90              # CPU seconds per fit and per walk
CHECK = 'escape'
WORK = ROOT/'build/strict/escapes'
fs = snapshot_module()

# Model limits that do not contain the whole free fit of the named family.
PARTIAL_MODELS = {
    ('dweibull', 'binom'): 'the limit has one trial',
    ('dgamma', 'binom'): 'the limit is a shifted Bernoulli law',
    ('dnorm', 'binom'): 'the limit is a shifted Bernoulli law',
    ('genbeta', 'lgamma'): 'the limit law is that of scale / x',
}
MOVED = re.compile(r'shift|reflect|translat|endpoint|point mass|scale / x', re.I)

WALK = r'''#include "cppunivariate/distributions/@ID@/dpqr.hpp"
#include <algorithm>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <iostream>
#include <string>
#include <vector>
using Vec=std::vector<double>;
static constexpr int K=@K@;
static double density(double x,const double* p){const bool log=true;(void)log;return @CALL@;}
// Coordinate types: 0 real (asinh around c with scale s), 1 above lo (log),
// 2 between lo and hi (logit), 3 within plus or minus coefficient `of`.
struct Axis{int type;double lo,hi;int of;bool whole;double flo,fhi;double c,s;bool free;};
static Axis ax[K];static Vec xs;static long evals;
static void decode(const double*u,const double*held,double*p){
  for(int pass=0;pass<2;++pass)for(int i=0;i<K;++i){
    const Axis&a=ax[i];if((a.type==3)!=(pass==1))continue;
    if(!a.free){p[i]=held[i];continue;}
    if(a.type==0)p[i]=a.c+a.s*std::sinh(u[i]);
    else if(a.type==1)p[i]=a.lo+std::exp(u[i]);
    else if(a.type==2)p[i]=u[i]<0?a.lo+(a.hi-a.lo)*(std::exp(u[i])/(1+std::exp(u[i]))):a.hi-(a.hi-a.lo)*(std::exp(-u[i])/(1+std::exp(-u[i])));
    else{const double m=p[a.of];p[i]=u[i]>0?m-2*m/(1+std::exp(2*u[i])):-m+2*m/(1+std::exp(-2*u[i]));}
    if(a.whole)p[i]=std::floor(p[i]+.5);
  }
}
static double encode(int i,double v,const double*p){
  const Axis&a=ax[i];
  if(a.type==0)return std::asinh((v-a.c)/a.s);
  if(a.type==1)return std::log(std::max(v-a.lo,1e-300));
  if(a.type==2){const double t=std::min(std::max((v-a.lo)/(a.hi-a.lo),1e-15),1-1e-15);return std::log(t/(1-t));}
  const double r=std::min(std::max(v/p[a.of],-1+1e-15),1-1e-15);return std::atanh(r);
}
static double value(const double*p){
  ++evals;
  for(int i=0;i<K;++i){if(!std::isfinite(p[i]))return -INFINITY;if(ax[i].free){
    const Axis&a=ax[i];if(p[i]<a.flo||p[i]>a.fhi)return -INFINITY;
    if((a.type==1&&!(a.whole?p[i]>=a.lo:p[i]>a.lo))||(a.type==2&&(p[i]<=a.lo||p[i]>=a.hi))||(a.type==3&&std::fabs(p[i])>=p[a.of]))return -INFINITY;}}
  double t=0;for(double x:xs){const double d=density(x,p);if(d!=d||d==-INFINITY)return -INFINITY;t+=d;}
  return t;
}
struct Point{Vec u;double f;};
static Vec held,best;static double top;
static double at(const Vec&u){double p[K];decode(u.data(),held.data(),p);const double f=value(p);
  if(f>top){top=f;best.assign(p,p+K);}return f;}
static Point climb(Point start,const std::vector<int>&free,int cap,double step){
  const int d=int(free.size());if(d==0)return start;
  std::vector<Point> s(d+1,start);
  for(int j=0;j<d;++j){s[j+1].u[free[j]]+=step;s[j+1].f=at(s[j+1].u);
    if(s[j+1].f==-INFINITY){s[j+1].u[free[j]]-=2*step;s[j+1].f=at(s[j+1].u);}}
  auto order=[&]{std::sort(s.begin(),s.end(),[](const Point&a,const Point&b){return a.f>b.f;});};
  for(int it=0;it<cap;++it){
    order();if(s[0].f==INFINITY)break;
    if(s[d].f>-INFINITY&&s[0].f-s[d].f<1e-10*std::max(1.,std::fabs(s[0].f)))break;
    Vec c(K,0.);for(int j=0;j<d;++j)for(int k:free)c[k]+=s[j].u[k]/d;
    auto go=[&](double t){Point q=s[0];for(int k:free)q.u[k]=c[k]+t*(s[d].u[k]-c[k]);q.f=at(q.u);return q;};
    Point r=go(-1);
    if(r.f>s[0].f){Point e=go(-2);s[d]=e.f>r.f?e:r;}
    else if(r.f>s[d-1].f)s[d]=r;
    else{Point q=go(r.f>s[d].f?-.5:.5);
      if(q.f>std::max(r.f,s[d].f))s[d]=q;
      else for(int j=1;j<=d;++j){for(int k:free)s[j].u[k]=.5*(s[j].u[k]+s[0].u[k]);s[j].f=at(s[j].u);}}
  }
  order();return s[0];
}
static std::string num(double v){if(v!=v)return "\"nan\"";if(v==INFINITY)return "\"inf\"";if(v==-INFINITY)return "\"-inf\"";char b[64];std::snprintf(b,sizeof b,"\"%a\"",v);return b;}
static double rd(){std::string t;std::cin>>t;return std::strtod(t.c_str(),nullptr);}
int main(){
  std::size_t n;
  while(std::cin>>n){
    for(Axis&a:ax){std::cin>>a.type;a.lo=rd();a.hi=rd();std::cin>>a.of>>a.whole;a.flo=rd();a.fhi=rd();a.c=rd();a.s=rd();std::cin>>a.free;}
    held.assign(K,0.);for(double&v:held)v=rd();
    int starts;std::cin>>starts;std::vector<Vec> begin(starts,Vec(K));for(Vec&b:begin)for(double&v:b)v=rd();
    xs.assign(n,0.);for(double&v:xs)v=rd();
    top=-INFINITY;best=begin[0];evals=0;
    std::vector<int> free;for(int i=0;i<K;++i)if(ax[i].free)free.push_back(i);
    Vec sorted=xs;std::sort(sorted.begin(),sorted.end());
    const double range=std::max(sorted.back()-sorted[0],1e-300);
    std::vector<Point> base;
    for(const Vec&b:begin){Point q{Vec(K,0.),0};for(int i=0;i<K;++i)if(ax[i].free)q.u[i]=encode(i,b[i],b.data());
      q.f=at(q.u);base.push_back(climb(q,free,200*int(free.size()),.3));}
    // Starts with every location next to an observation or outside the sample.
    std::vector<int> places;for(int i:free)if(ax[i].type==0&&ax[i].hi==1)places.push_back(i);
    std::string edges="{";
    for(int i:free){
      std::vector<int> rest;for(int j:free)if(j!=i)rest.push_back(j);
      for(int sign=-1;sign<=1;sign+=2){
        double edge=-INFINITY;
        for(const Point&b:base){
          Point q=b;const double origin=ax[i].type==0?0:b.u[i];
          for(double far:{.5,1.5,3.,5.,8.,12.,16.}){
            if(ax[i].type==3&&far>12)break;   // the ratio is one beyond here
            q.u[i]=origin+sign*far;q.f=at(q.u);
            Point w=climb(q,rest,90*int(rest.size()),.5);
            if(far==8||far==16)for(int l:places)if(l!=i)for(double y:{sorted[0]-.1*range,sorted[0],sorted[sorted.size()/2],sorted.back(),sorted.back()+.1*range}){
              Point z=w;z.u[l]=encode(l,y,nullptr);z.f=at(z.u);z=climb(z,rest,60*int(rest.size()),.5);if(z.f>w.f)w=z;}
            if(w.f>-INFINITY)q=w;
            if(far>=8)edge=std::max(edge,w.f);
          }
        }
        edges+=std::string(edges.size()>1?",":"")+"\""+std::to_string(i)+(sign<0?"-":"+")+"\":"+num(edge);
      }
      // A location may stop next to an observation instead.
      if(ax[i].type==0&&ax[i].hi==1)for(std::size_t j=0;j<sorted.size();++j)for(double gap:{-1e-3,-1e-9,0.,1e-9,1e-3}){
        if(gap!=0&&j!=0&&j+1!=sorted.size())continue;
        Point q=base[0];q.u[i]=encode(i,sorted[j]+gap*range,nullptr);q.f=at(q.u);climb(q,rest,60*int(rest.size()),.5);}
    }
    if(std::isfinite(top)){Point q{Vec(K,0.),0};for(int i=0;i<K;++i)if(ax[i].free)q.u[i]=encode(i,best[i],best.data());
      q.f=at(q.u);climb(q,free,200*int(free.size()),.1);}
    std::string o="{\"top\":"+num(top)+",\"evals\":"+std::to_string(evals)+",\"at\":[";
    for(int i=0;i<K;++i)o+=(i?",":"")+num(best[i]);
    std::cout<<o+"],\"edges\":"+edges+"}}"<<std::endl;
  }
}
'''


def compile_walk(ident, call, k, double):
    text = WALK.replace('@ID@', ident).replace('@K@', str(k)).replace('@CALL@', call)
    WORK.mkdir(parents=True, exist_ok=True)
    name = '%s-%s%s' % (ident, hashlib.sha256(text.encode()).hexdigest()[:10], '-double' if double else '')
    source, exe = WORK/(name+'.cpp'), WORK/name
    source.write_text(text)
    env = dict(os.environ)
    env.setdefault('CCACHE_DIR', str(Path.home()/'.cache/ccache/univariateML'))
    env.setdefault('CCACHE_BASEDIR', str(ROOT)); env.setdefault('CCACHE_NOHASHDIR', '1')
    compiler = (['ccache'] if shutil.which('ccache') else [])+[os.environ.get('CXX', 'c++')]
    # Two steps, so that ccache can keep the object file.
    flags = [*fs.FLAGS, *(['-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS'] if double else []),
             '-I'+str(ROOT/'univariateML-cpp/include'), '-I'+fs.boost_include()]
    subprocess.run([*compiler, *flags, '-c', str(source), '-o', str(exe)+'.o'], check=True, env=env, cwd=ROOT)
    subprocess.run([compiler[-1], str(exe)+'.o', '-o', str(exe)], check=True)
    return exe


def axes(meta, held, data):
    """One coordinate per coefficient; held ones keep their place."""
    names = [p['name'] for p in meta['params']]
    data = sorted(data); mid = data[len(data)//2]; spread = (data[-1]-data[0]) or 1.
    out = []
    for p in meta['params']:
        text = str(p['domain']); lo, hi = (v.strip() for v in text[1:-1].split(','))
        placed = p['role'] in ('location', 'threshold', 'endpoint') or p.get('kind') in ('threshold', 'endpoint')
        kind, a, b, of = 0, 0., 1. if placed else 0., -1
        try: low = float(lo)
        except ValueError: low = None
        try: high = float(hi)
        except ValueError: high = None
        if lo.startswith('-') and lo[1:] in names and lo[1:] == hi: kind, of = 3, names.index(hi)
        elif low is not None and math.isfinite(low):
            if high is not None and math.isfinite(high) and high <= 1: kind, a, b = 2, low, high
            else: kind, a, b = 1, low, 0.
        flo, fhi = -math.inf, math.inf
        rules = p.get('fit_domain') or []
        for rule in rules if isinstance(rules, list) else [rules]:
            exempt = rule.get('restriction', {}).get('exempt_when_held') or []
            if any(set(e) <= set(held) for e in exempt): continue
            flo = max(flo, float(rule.get('lower', -math.inf))); fhi = min(fhi, float(rule.get('upper', math.inf)))
        out.append(dict(name=p['name'], type=kind, lo=a, hi=b, of=of, whole=bool(p.get('integer')), flo=flo, fhi=fhi,
                        c=mid if placed else 0., s=spread if placed else 1., free=p['name'] not in held))
    return out


def samples(ident, meta, golden, count):
    """Deterministic small samples without ties where the support allows it."""
    integer = meta['support']['type'] == 'integer'
    data = golden['data']; ordered = sorted(data); n = len(ordered)
    q25, q50, q75 = (ordered[int(f*(n-1))] for f in (.25, .5, .75))
    kind = fs.domain(meta, data)
    for seed in range(count):
        size = (10, 6, 15)[seed % 3]
        rng = random.Random(7000+seed)
        draw = []
        while len(draw) < size:
            v = data[int(rng.random()*n)]
            if integer or v not in draw or len(set(data)) < size: draw.append(v)
        yield 'golden-n%d-s%d' % (size, seed), [int(v) if integer else v for v in draw]
        if integer or kind == 'unit': continue
        normal = [math.sqrt(-2*math.log(1-rng.random()))*math.cos(2*math.pi*rng.random()) for _ in range(size)]
        if kind == 'positive' and q25 > 0:
            s = math.log(q75/q25)/1.35 or 1.
            yield 'lognormal-n%d-s%d' % (size, seed), [q50*math.exp(s*z) for z in normal]
        elif kind == 'real':
            s = (q75-q25)/1.35 or 1.
            yield 'normal-n%d-s%d' % (size, seed), [q50+s*z for z in normal]


def confirm(ident, meta, values, data, reported):
    """Independent value at a winning member: 'escape', 'escape:density' or 'escape:unconfirmed'."""
    from importlib import util
    spec = util.spec_from_file_location('fit_density', Path(__file__).with_name('fit-density.py'))
    module = util.module_from_spec(spec); spec.loader.exec_module(module)
    reference, reason = module.attribute(ident, values, data)
    if reference is None: return CHECK+':unconfirmed', reason
    if reference > reported+.5*TOL*max(1, abs(reported)): return CHECK, 'reference %.10g' % reference
    return CHECK+':density', 'reference %.10g' % reference


def model_limits(meta):
    for entry in meta.get('limits') or []:
        model = entry.get('model')
        if (model and not entry.get('fixed') and entry.get('kind') != 'nonexistence'
                and (meta['id'], model) not in PARTIAL_MODELS and not MOVED.search(str(entry.get('name') or ''))):
            yield model


def compile_all(idents, args, calls):
    """Executables for every fit (the named model limits too) and every walk."""
    boost = fs.boost_include()
    models = {m for i in idents for m in model_limits(fs.read(i)[0]) if m in calls}
    fits = sorted(models | set(idents))
    with ThreadPoolExecutor(args.jobs) as pool:
        built = {i: pool.submit(fs.build, i, WORK/args.mode, args.double, boost) for i in fits}
        walks = {i: pool.submit(compile_walk, i, calls[i], len(fs.read(i)[0]['params']), args.double) for i in idents}
        return {i: f.result() for i, f in built.items()}, {i: f.result() for i, f in walks.items()}


def run_sample(ident, label, data, fits, walks, args):
    """Every hold set of one sample."""
    meta, golden = fs.read(ident); names = [p['name'] for p in meta['params']]
    fit, walk = fs.Probe(fits[ident]), fs.Probe(walks[ident])
    models = {m: fs.Probe(fits[m]) for m in dict.fromkeys(model_limits(meta)) if m in fits}
    estimates = {k: float(v) for k, v in golden['estimates'].items()}
    counts = collections.Counter(); records = []; judged = set()
    rivals = {}
    for model, probe in models.items():
        other, _ = fs.read(model)
        r = probe.ask(fs.line(dict(held={}, mask=0, data=data), [p['name'] for p in other['params']]), CPU_LIMIT)
        if isinstance(r, dict) and r['kind'] == 'ok': rivals[model] = number(r['logLik'])
    for size in range(len(names)):
        for chosen in itertools.combinations(names, size):
            held = {k: estimates[k] for k in chosen}
            mask = sum(1 << i for i, k in enumerate(names) if k in held)
            case = '%s-held:%s' % (label, '+'.join(chosen) or 'none')
            r = fit.ask(fs.line(dict(held=held, mask=mask, data=data), names), CPU_LIMIT)
            if isinstance(r, str): counts['fit '+r] += 1; continue
            kind = (r.get('outcome') or {}).get('kind') or r['kind']
            reported = number(r['logLik']) if r['kind'] == 'ok' else number(r['limit_loglik'])
            if reported is None or not math.isfinite(reported): counts['no value: '+kind] += 1; continue
            coords = axes(meta, held, data)
            starts = [estimates]
            if r['kind'] == 'ok': starts.insert(0, {**estimates, **{k: number(v) for k, v in r['estimates'].items() if k in names}})
            text = [str(len(data))]
            for a in coords:
                text += [str(a['type']), float(a['lo']).hex(), float(a['hi']).hex(), str(a['of']), str(int(a['whole'])), float(a['flo']).hex(),
                         float(a['fhi']).hex(), float(a['c']).hex(), float(a['s']).hex(), str(int(a['free']))]
            text += [float(held.get(k, 0.)).hex() for k in names]+[str(len(starts))]
            for s in starts: text += [float(s[k]).hex() for k in names]
            text += [float(v).hex() for v in data]
            w = walk.ask(' '.join(text)+'\n', CPU_LIMIT)
            if isinstance(w, str): counts['walk '+w] += 1; continue
            judged.add((args.mode, ident, label, case)); counts['judged '+kind] += 1
            top = number(w['top']); margin = TOL*max(1, abs(reported)); at = dict(zip(names, map(number, w['at'])))
            record = dict(family=ident, source=label, case=case, data=data, held=held, kind=kind, certified=r.get('certified'),
                          model=r.get('model'), reported=reported, top=top, at=at, evals=w['evals'], failure=None)
            if not chosen:
                edge = max([number(v) for v in w['edges'].values()], default=-math.inf)
                record['models'] = rivals; record['missed'] = {m: v-edge for m, v in rivals.items() if edge < v-POWER}
                for m, v in rivals.items():
                    if v > reported+margin: record.update(failure=CHECK, detail='the %s limit has %.10g, reported %.10g (%s)' % (m, v, reported, kind))
            if top > reported+margin:
                record.update(failure=CHECK+':unconfirmed', detail='%s reports %.10g%s; %.10g at %s' % (
                    kind, reported, ' (certified)' if r.get('certified') else '', top, {k: float('%.6g' % v) for k, v in at.items()}))
            records.append(record)
    for probe in (fit, walk, *models.values()): probe.close()
    return counts, records, judged


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('families', nargs='*')
    ap.add_argument('--double', action='store_true', help='build without the long double Boost policy')
    ap.add_argument('--samples', type=int, default=3, help='seeds per family')
    ap.add_argument('--jobs', type=int, default=4)
    ap.add_argument('--power', action='store_true', help='list model limits that the walk missed')
    ap.add_argument('--records', type=Path)
    add_arguments(ap)
    args = ap.parse_args(); args.mode = 'double' if args.double else 'native'
    pin_threads()
    for folder in (WORK/args.mode,): folder.mkdir(parents=True, exist_ok=True)
    calls = density_adapters(fs.DISTS)
    chosen = args.families or fs.families()
    unknown = sorted(set(chosen)-set(calls))
    if unknown: ap.error('no density for '+', '.join(unknown))
    failures, judged, counts, broken = {}, set(), collections.Counter(), []
    out = args.records.open('w') if args.records else None
    fits, walks = compile_all(chosen, args, calls)
    tasks = [(i, label, data) for i in chosen for label, data in samples(i, *fs.read(i), args.samples)]
    def one(task):
        try: return task[0], *run_sample(*task, fits, walks, args)
        except Exception as e: return task[0], '%s: %s' % (type(e).__name__, e), [], set()
    with ThreadPoolExecutor(args.jobs) as pool:
        for ident, group in itertools.groupby(pool.map(one, tasks), key=lambda r: r[0]):
            total = beaten = 0
            for _, c, records, seen in group:
                if isinstance(c, str): broken.append(ident); print('  BROKEN %s: %s' % (ident, c)); continue
                counts.update(c); judged |= seen; total += len(seen)
                for r in records:
                    if r['failure'] and r['top'] > r['reported']+TOL*max(1, abs(r['reported'])):   # here, since its guard needs the main thread
                        r['failure'], note = confirm(ident, fs.read(ident)[0], r['at'], r['data'], r['reported'])
                        r['detail'] += '; '+str(note)
                    if r['failure']:
                        beaten += 1; failures['|'.join((r['failure'], args.mode, ident, r['source'], r['case']))] = r['detail']
                    if args.power:
                        for m, gap in r.get('missed', {}).items(): print('  MISSED %s %s: the walk ends %.3g below the %s limit' % (ident, r['source'], gap, m))
                    if out: out.write(json.dumps(r)+'\n')
            if out: out.flush()
            print('%-12s %d judged, %d beaten' % (ident, total, beaten), flush=True)
    for name, value in sorted(counts.items()): print('  %6d %s' % (value, name))
    status = ratchet(failures, judged, lambda check: check.split(':')[0] == CHECK, args, 'fit-escapes')
    return 1 if broken else status


if __name__ == '__main__':
    sys.exit(main())
