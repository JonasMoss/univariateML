# Joint negative hypergeometric fits and the held-subset census

[Issue #123](https://github.com/JonasMoss/univariateML/issues/123) asked which
fits still take seconds. The standard sample understates the cost of the joint
negative hypergeometric search. Fitting one observation at each integer from
500 through 550 took over a minute on the original code.

## Sharing work across urns

Here $h$ counts observations including repeats, $N$ is the population, $m$ the
number of successes in the urn, and $r$ the stopping count. With $N,m$ free,
the fitter considers many $(N,r)$ pairs. Each pair gives a log-concave
composition profile on $r\le m\le N-\max_i x_i+r$. The old implementation
sorted and counted the sample again for each pair, evaluated the adjacent
log ratio observation by observation at every bisection step, then computed
the stable log mass for every distinct observation at each peak.

Put $s=N-m+r$. Only three sums depend on the observations.

$$
 A(r)=\sum_i\log \binom{x_i-1}{r-1},\quad
 U(s)=\sum_i\log(s-x_i+1),\quad V(s)=\sum_i\log((s-x_i)!).
$$

Expanding the mass $\binom{x_i-1}{r-1}\binom{N-x_i}{m-r}/\binom{N}{m}$
gives the profile height and, for $m>r$, the step from $m-1$.

$$
\begin{aligned}
 \ell(m)&=A(r)+V(N)-V(s)-h\left[\log((m-r)!)+\log\binom{N}{m}\right],\\
 \ell(m)-\ell(m-1)&=U(s)+h\log\frac{m}{(m-r)(N-m+1)}.
\end{aligned}
$$

The face calculation already visits the terms of $A$. Tabulate them there.
Store $U,V$ together in a cache indexed by $(s-\max x)\bmod 65536$, checking
the full key on every access. A collision costs one recalculation. The cache
grows as needed up to 1.5 MiB of entries, independently of the tail cutoff.
The existing large-count preflight still applies before this search.

The identities are exact. Their floating-point use has two safeguards.

- Each log in the step has magnitude at most $2\log N$. Within
  $g=1024\,\epsilon_{64}\,h(1+\log N)$ of zero, use the scalar compensated
  product difference and `log1p`, including the original scale for tie detection.
- Each log factorial has magnitude at most $N\log N$. Skip the full height
  calculation only if the separated value lies more than $Ng$ below the
  incumbent and more than $Ng$ outside the face overlap band. Every incumbent,
  face overlap and tail comparison thus uses the stable mass calculation.
  The winning line is refitted once to recover its scalar tie evidence.

These are conservative numerical margins for ordinary library rounding.
They do not constitute directed-rounding bounds on all implementations of
`log` and `lgamma`. The computation retains the original bisections, work
charges, population order and tail test. The second pass counts its overlap
with the first 256 populations using cumulative work totals. Replaying that
prefix cannot improve its own best point or add a face overlap.

## Paired fits

The [driver](2026-12-29-nhyper-speed.cpp) compares `bde100374` with
`3776739f7`. Times below are seconds of wall time for one call on Linux
x86-64, Intel Xeon Platinum 8573C, GCC 14.2, `-O2`. Other jobs shared the
four-core cloud environment. Small timing differences can be noise.

| Sample | Native before | Native after | Double before | Double after |
|---|---:|---:|---:|---:|
| Frozen 500 observations | 1.728153 | 0.011433 | 0.221719 | 0.013508 |
| Same, holding $r=3$ | 0.647927 | 0.008558 | 0.081642 | 0.003198 |
| Shifted limit regression | 0.026890 | 0.000776 | 0.003080 | 0.005262 |
| Distant urn regression | 1.877255 | 0.087538 | 0.229628 | 0.119859 |
| 50 through 67 | 1.715998 | 0.043811 | 0.209198 | 0.082179 |
| 180 through 220 | 16.581782 | 0.072031 | 1.138975 | 0.138932 |
| 500 through 550 | 65.846295 | 0.145183 | 5.450813 | 0.316537 |

Within each arithmetic mode all 110 rows matched byte for byte in all 17
non-timing columns. These include the fitted coordinates, likelihood, tie,
status, certification, iteration count, limit, bounds and candidate records.
There are ten fixed cases and 50 seeded samples each fitted twice, with $r$
free and held, at `maxit=1`. This tests preservation of the original results.
The independent small-grid tests in [test.cpp](../../../univariateML-cpp/include/cppunivariate/distributions/nhyper/test.cpp)
check the objective. For 500 through 550 the fit still reports $(179,629,150)$
as uncertified with exhausted budget. The golden joint fit is certified at
$(19,47,3)$ and still charges 117631 evaluations.

To repeat from the repository root, set `CPPFLAGS` if Boost is outside the
compiler's search path.

```bash
set -eu
b=build/nhyper-paired
mkdir -p "$b/base"
git archive bde100374 univariateML-cpp/include | tar -x -C "$b/base"
for mode in native narrow; do
  flags=()
  if [ "$mode" = narrow ]; then
    flags+=(-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS -DCPPUNIV_NO_INT128)
  fi
  for side in base current; do
    src=.
    if [ "$side" = base ]; then src="$b/base"; fi
    g++ -std=c++17 -O2 "${flags[@]}" -I"$src/univariateML-cpp/include" \
      -IunivariateML-cpp/tests ${CPPFLAGS:-} \
      dev/research/evaluations/2026-12-29-nhyper-speed.cpp -o "$b/$side"
    "$b/$side" > "$b/$side-$mode.tsv"
    cut -f1-17 "$b/$side-$mode.tsv" > "$b/$side-$mode.txt"
  done
  diff -u "$b/base-$mode.txt" "$b/current-$mode.txt"
done
```

WebAssembly also matched across all 110 comparisons using Emscripten 3.1.69
and Node. For that run, compile the same driver against each include tree
with `em++ -std=c++17 -O2 -sALLOW_MEMORY_GROWTH=1 -sENVIRONMENT=node`, add
`--embed-file univariateML-cpp/include/cppunivariate/distributions/nhyper/golden.json`,
use a `.cjs` output and run it with `node`. Both builds emitted the same
existing warning about a 32-bit size comparison in `hyper/mle.hpp`.

## Held-subset census

The [complete census](2026-12-29-nhyper-speed-data/census.tsv) covers all 97
families with shared fit bindings at `bde100374`. For every family, pass its
500 frozen observations and hold each subset of coefficients at the frozen
estimates. Bit zero of `mask` denotes the first coefficient in the binding
signature. This includes the empty subset and the fully held call. Integer
samples use the integer binding. The
[driver](../../validation/held-census.py) uses the default controls, times
calls serially and excludes loading and compilation. A dash denotes an empty
diagnostic. Each call is timed once, so the figures are for triage. Hardware,
compiler and load differ from [November](2026-11-06-slow-held-report.md).

Of 688 calls, 622 returned estimates, including 145 uncertified ones. The
other 66 returned diagnostics, including unsupported combinations and
unbounded likelihoods. The table lists all 15 calls taking at least five
seconds, in descending wall time. All returned estimates.

| Family | Held | Seconds | Certified |
|---|---|---:|---|
| tlambda | mu, sigma | 171.24 | yes |
| std | sd | 39.67 | no |
| st | none | 28.54 | no |
| st | omega | 27.15 | no |
| slash | none | 25.69 | yes |
| st | xi | 23.14 | no |
| bnbinom | none | 18.87 | yes |
| lst | sigma | 15.44 | yes |
| st | xi, omega | 15.19 | no |
| bhatt | none | 13.91 | yes |
| bhatt | mu | 7.04 | yes |
| hyperbolic | none | 6.87 | yes |
| st | nu | 5.94 | no |
| sstd | nu, xi | 5.88 | no |
| gev | mu | 5.21 | yes |

The [eight nhyper calls after the change](2026-12-29-nhyper-speed-data/nhyper-after.tsv)
matched the baseline in every non-timing field. The fully free call went
from 2.896 s to 0.0135 s and the call holding only `r` from 1.116 s to
0.0049 s. The other six calls use different paths. The direct C++ timings
above are from a separate pair of runs.

### Priorities

1. [Tukey lambda with only shape free](https://github.com/JonasMoss/univariateML/issues/160)
   took 30% of the entire 567 s census. The free fit took just 0.14 s.
   The scalar certificate repeatedly inverts the quantile at endpoints of
   adjacent shape intervals.
2. [Skew-t](https://github.com/JonasMoss/univariateML/issues/161) accounted
   for 120.80 s over 16 calls. Four calls with both shape and degrees of
   freedom free accounted for 94.02 s.
3. [Student fits with scale held](https://github.com/JonasMoss/univariateML/issues/162)
   share the `held_profile::certify` routine. A [second run](2026-12-29-nhyper-speed-data/student-repeat.tsv)
   measured 20.13 s for `std` and 11.46 s for `lst`. All 16 results agreed
   in every non-timing field, despite substantial variation in elapsed time.

These priorities target the dominant single call, the largest remaining
family total and two expensive cases with a shared implementation. The
remaining slow calls have lower individual costs or less evidence of a
common cause. In particular `gh` took 52.88 s over 32 masks, each below 5 s.

### Reproduction

Use the current script on a checkout of the corresponding source revision.
The commands below leave the current source tree untouched. Set `CPPFLAGS`
if needed. Each run writes its own TSV.

```bash
mkdir -p build/held-base
git archive bde100374 bindings/common univariateML-cpp/include univariateML-cpp/tests |
  tar -x -C build/held-base
mkdir -p build/held-base/dev/validation
cp dev/validation/held-census.py build/held-base/dev/validation/
(cd build/held-base && python3 dev/validation/held-census.py --jobs 3) > build/census.tsv
python3 dev/validation/held-census.py nhyper > build/nhyper-after.tsv
python3 dev/validation/held-census.py std lst > build/student-repeat.tsv
```
