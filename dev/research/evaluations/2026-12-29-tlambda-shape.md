# Bounding the Tukey lambda likelihood with location and scale held

[Issue #160](https://github.com/JonasMoss/univariateML/issues/160) concerns
the scalar shape certificate in [certificate.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/certificate.hpp).
Only the shape is free. Its upper endpoint is one, and the incumbent
determines a finite negative cutoff. The original search gave a valid
upper bound by separately favoring the density at each observation.
Around a stationary point, those separate gains can be substantial even
when the total score vanishes. Summing **signed score bounds** before
bounding the gain accounts for that cancellation.

## One inverse bracket controls the interval

Let $z$ be a nonnegative standardized distance. Fix a shape interval
$[l,h]$ with $h\le1$ and $1-hz>0$. Write $u=e^{-t}\le1/2$ for the smaller
tail probability, $v=1-u$, $a=-\log v$, $d=t-a$. The quantile equation,
including its continuous extension at zero shape, is

$$
 z=F(t,\lambda)=\int_a^t e^{-\lambda x}\,dx,\qquad
 D=u^{\lambda-1}+v^{\lambda-1},\qquad F_t=uD.
$$

The standardized density is $1/D$. Let $M$ be the mean on $[a,t]$
with weight $e^{-\lambda x}$. Differentiating at fixed $z>0$ gives

$$
 t'=\frac{zM}{uD}\ge0,\qquad
 uD-(1-\lambda z)=v^{\lambda-1}-1\ge0.
$$

Since $M\le t$, we have $(1-\lambda z)t'\le zt$. Thus
$t(1-\lambda z)$ is nonincreasing. From any bracket $L\le t(l)\le U$
we obtain the following enclosure on the entire interval,

$$
 L\le t(\lambda)\le R=U\left(1+\frac{(h-l)z}{1-hz}\right).
$$

The bound uses the inverse at $l$ already needed for the original
certificate. For $z=0$, $t=\log 2$ throughout and the shape score is
$\log 2$.

## An upper bound on the shape score

Put $w=u^{\lambda-1}/D=1/(1+e^{-(1-\lambda)d})$.
Then $1/(uD)=w e^{\lambda t}$. Differentiating $-\log D$, including
the change of $t$, yields

$$
 S=a+wd-
 (1-\lambda) w^2 (1-e^{-(2-\lambda)d})\,z e^{\lambda t} M.
$$

Indeed, $a' (t)=-u/v$ and $w-(1-w)u/v=w(1-e^{-(2-\lambda)d})$.
For $d_L=d(L)$ and $d_R=d(R)$ use
$w_-=w(L,h)$ and $w_+=w(R,l)$. The direct term $a+wd$ increases
with $t$ at fixed $\lambda$, because its derivative is
$w-(1-w)u/v+d\,\partial_t w\ge0$. It decreases with $\lambda$ at
fixed $t$. Its upper bound is therefore $a(R)+w_+ d_R$.

All factors of the subtracted term are nonnegative. Use $1-h$, $w_-^2$,
$1-e^{-(2-h)d_L}$ and $\exp(\min(lL,lR))$ as lower bounds on the
corresponding factors, keeping $z$ unchanged. For the remaining factor,

$$
 M=a+d\,B(\lambda d),\qquad
 B(b)=\frac1b-\frac1{\exp(b)-1},\qquad B(0)=1/2.
$$

Here $B$ is the mean of the exponential tilt on $[0,1]$ and has derivative
equal to minus its variance. Consequently
$M\ge a(R)+d_L B(\max(hd_L,hd_R))$. The implementation evaluates $B$
for $|b|<0.05$ as $1/2-b/12+b^3/720-b^5/30240$. The next term at the
switch has magnitude below $7\times10^{-16}$.

## Applying the bound

The original certificate decreases each standardized magnitude by its
geometry margin, clipping at zero. This gives a common surrogate sample
whose log likelihood dominates the true one throughout the fitted range.
Indeed $D$ is nondecreasing in $t$ for $\lambda\le1$, and $t$ increases
with distance. Write $\bar\ell$ for the surrogate log likelihood and
$S_i^+$ for each score upper bound above. Integration gives

$$
 \sup_{\lambda\in[l,h]}\ell(\lambda)
 \le \bar\ell(l)+(h-l)\max\left(0,\sum_i S_i^+\right).
$$

The lower inverse endpoints bound $\bar\ell(l)$ from above. If a support
edge lies in or too near the interval, or an optional score bound is
nonfinite, the original bound stands. If an exponential lower bound would
underflow, its nonnegative contribution can be dropped. An inverse failure
still stops the search. As elsewhere in this fitter the proof is conditional
on the computed comparisons. The code pads the bracket, the score by the
magnitudes of its two terms, and the compensated likelihood by its
uncancelled magnitudes using $512\epsilon(1+|x|)$. The padding is a
floating-point safeguard and does not provide directed rounding.

Only an upper bound **strictly below the incumbent lower bound** can prune
a box early. Every other box keeps its original priority and subdivision
rule. Proposals use the original data, support residuals and likelihood
checks. The work limit still counts one evaluation for each proposal or
box, with a separate inverse iteration cap. The new bound needs constant
extra storage. It makes no assumption about the number of modes. As before,
a completed cover controls the log-likelihood gap at
$n\max(\texttt{tol},10^{-7})$ with arithmetic padding. It does not certify
a unique maximizer or give a shape-coordinate error bound.

## Evidence for #160

The [comparison driver](2026-12-29-tlambda-shape.cpp) takes the 500-point
golden and holds its recorded location and scale. On a profiling run of
`24feaec43` with `tol=1e-5`, the original search used 3,600 evaluations.
Counting calls to `inverse` and timing the two original lambdas with
`std::clock` gave 1,197,777 inversions in box bounds (7.88 CPU seconds)
and 598,000 in proposal enclosures (3.91 s). Scoring those proposals with
the public density took another 1.01 s. Tightening the bound reduces all
three costs without keeping an array of inverses per queued interval.

The paired runs below used GCC 14.2, `-O2`, Linux x86-64, with default
`tol=1e-10` and `maxit=1000` unless indicated. See the full
[baseline](2026-12-29-tlambda-shape-data/old.tsv) and
[updated results](2026-12-29-tlambda-shape-data/new.tsv), including
work counts, certificate endpoints and failure payloads. The timings
are individual measurements on a shared cloud machine. The evaluation
counts reproduce independently of clock speed.

| Sample | Evaluations before | After | Wall s before | After |
|---|---:|---:|---:|---:|
| Golden | 33,987 | 318 | 136.137 | 2.154 |
| Interior | 54,388 | 463 | 1.957 | 0.019 |
| Symmetric | 46,989 | 453 | 1.278 | 0.023 |
| Tail | 108,084 | 795 | 3.337 | 0.029 |
| Negative shape below −1 | 128,000 | 1,029 | 4.155 | 0.040 |
| Shifted and rescaled | 80,098 | 550 | 2.403 | 0.018 |

- All nine previously certified fits retained their shape, log likelihood
  and lower bound exactly, with unchanged or tighter upper bounds. The
  golden shape was 0.18447846174240112 and its log likelihood was
  −911.409911423067. The upper gap fell from 0.000049998 to 0.000043351.
- Two cases exhausted the original budget and now finish. The negative
  example kept its witness. The interior sample with `maxit=64` now
  returns the same shape as with the default limit. Its shape differs
  from the former partial result by about $2.1\times10^{-8}$.
- With `maxit=1` the numerical failure and witness were unchanged.
  For the single observation 110000 and `maxit=24`, both runs spent
  3,072 evaluations and reported an exhausted budget with infinite
  global upper bound. The new witness improved by $5.55\times10^{-9}$
  in log likelihood.
- The [SciPy check](2026-12-29-tlambda-shape.py) independently inverts
  the quantile using Brent's method in probability coordinates or in
  $p^\lambda$ near an endpoint. It checks the actual witness, samples a
  shape grid with extra points around the incumbent and support cutoff,
  and refines sampled local maxima. All tested values were covered.
  For the sample one binary64 step outside uniform support, refinement
  gained about $3.02\times10^{-7}$ over the witness, within the allowed
  $4\times10^{-7}$ gap. This illustrates the distinction between a
  likelihood certificate and exact maximization.
- All 18 non-timing columns agreed between the new native and
  [WebAssembly](2026-12-29-tlambda-shape-data/wasm.tsv) runs on all
  13 cases. The [binding run](2026-12-29-tlambda-shape-data/binding.tsv)
  agreed with the [#123 census](https://github.com/JonasMoss/univariateML/blob/b03038c95/dev/research/evaluations/2026-12-29-nhyper-speed-data/census.tsv)
  in every non-timing column for all eight masks. The call with both
  nuisances held took 1.18 s in this run and 171.24 s in that census.

### Reproduction

From the repository root, set `CPPFLAGS` for a nonstandard Boost location.
Python needs SciPy. The baseline and new executable use the same driver.

```bash
set -eu
b=build/tlambda-compare
src=dev/research/evaluations/2026-12-29-tlambda-shape
mkdir -p "$b/base"
git archive 24feaec43 univariateML-cpp/include | tar -x -C "$b/base"
for side in old new; do
  root=.
  if [ "$side" = old ]; then root="$b/base"; fi
  g++ -std=c++17 -O2 -I"$root/univariateML-cpp/include" -IunivariateML-cpp/tests \
    ${CPPFLAGS:-} "$src.cpp" -o "$b/$side"
  "$b/$side" > "$b/$side.tsv"
  python3 "$src.py" "$b/$side.tsv"
done
```

The WebAssembly run used Emscripten 3.1.69 and Node, with
`-sENVIRONMENT=node -sALLOW_MEMORY_GROWTH=1` and
`--embed-file univariateML-cpp/include/cppunivariate/distributions/tlambda/golden.json`.
For the binding comparison run `python3 dev/validation/held-census.py tlambda`
with the [driver from #123](https://github.com/JonasMoss/univariateML/blob/b03038c95/dev/validation/held-census.py).
