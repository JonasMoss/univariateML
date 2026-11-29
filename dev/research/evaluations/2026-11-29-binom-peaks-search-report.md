# Sharp peak bound for the all-free binomial size profile

TASK-592 · 29 November 2026 · baseline 81175ddbb49f45c9d179c9327cfdebf38772d616

| Target | Result |
|---|---|
| Three peaks | **Impossible.** The continuous profile and the integer profile each have at most two separated peaks for every strictly underdispersed sample. |
| Two strict interior peaks | One 0, 28,096 copies of 14,999 and 1,698 copies of 15,000. The integer peaks are 15,001 and 15,008. The continuous peaks are near 15,001.287568 and 15,008.200783. The larger size wins on the integers and the smaller size wins on the continuous ray. |
| Smallest bimodal sample | **On the integers**, one 0 and 93 copies of 54 is the smallest found and is minimal among two-valued samples. All samples with $n\le45$ are excluded at arbitrary count sizes. **On the continuous ray**, one 1 and 23 copies of 16 is minimal over all samples, first by $n$ and then by $m=\max x_i$. |
| Two-valued class | The full grid $2\le n\le240$, $0\le a<b\le250$, $1\le k<n$ contains 17,578 integer and 101,909 continuous bimodal profiles. Their peak positions and winners are tabulated. |

Here an integer peak is a strict local maximum or a flat-topped block with strictly lower feasible neighbors. The count is of separate peaks. The witnesses all have strict maxima. Underdispersion is $0<v<\mu$, with $v$ computed using divisor $n$. All likelihood differences quoted in the witness section are on the total log-likelihood scale. [Witness intervals](2026-11-29-binom-peaks-search-data/witnesses.json) · [Run summary](2026-11-29-binom-peaks-search-data/summary.json)

## Uniform peak bound

Let $X$ have the empirical distribution of the counts. Put $m=\max X$, $Y=m-X$, $\delta=E Y=m-\mu$, and $g=\mu-v>0$. For real $z=m+s$ with $s\ge0$, extend the binomial coefficient through its falling factorial. Profiling over $p$ gives $p=\mu/z$. The score $f(s)=\ell'(m+s)/n$ and the interpolated forward increment $D(s)=[\ell(m+s+1)-\ell(m+s)]/n$ satisfy
$$
 f(s)=\sum_{j=1}^m\frac{\Pr(Y<j)}{s+j}
               -\int_\delta^m\frac{du}{s+u},
 \qquad D(s)=\int_0^1 f(s+u)\,du.
$$
The large-size expansion gives $f(s)\sim-g/(2s^2)$ and $f'(s)\sim g/s^3$. The same expansions hold for $D$ and $D'$. In particular the score and the forward increment are eventually strictly negative. The earlier profile certificate uses a Poisson height comparison for the global argmax and a signed derivative bound for tail shape. [Profile identities and signed tail](2026-11-29-binom-unimodal-report.md#profile-identities-and-certified-search-bounds) · [Fitter certificate](2026-11-29-binom-scan-report.md) · [Lean finite comparison](../../lean/UnivariateML/Family/MC2Binomial.lean#L53) · [Historical coefficient-sign gap](2026-11-29-prior-findings-report.md#1-unknown-size-binomial)

### Two Laplace transforms

For $t>0$, write
$$
 K(t)=\frac{E e^{-tY}-e^{-tm}}{e^t-1}
              -\frac{e^{-t\delta}-e^{-tm}}{t}.
$$
The reciprocal-integral representation gives $f(s)=\int_0^\infty e^{-st}K(t)\,dt$. The corresponding kernel for $D$ is $K(t)(1-e^{-t})/t$. Differentiating in $s$ multiplies either kernel by $-t$.

Define
$$
 W(u)=\mathrm{length}\bigl([u,u+1]\cap[\delta,m]\bigr),\qquad
 B(u)=\int_{-\infty}^u
     [\,\Pr(Y\le v)-\mathbf 1_{\{v\ge m\}}-W(v)\,]\,dv.
$$
The two parts of the signed integrand each have integral $\mu$, so $B$ has bounded support. The Laplace transform of $\Pr(Y\le u)-\mathbf 1_{\{u\ge m\}}$ is $(E e^{-tY}-e^{-tm})/t$. The transform of $W$, obtained by convolving the indicators of $[-1,0]$ and $[\delta,m]$, is $(e^t-1)(e^{-t\delta}-e^{-tm})/t^2$. Integration by parts therefore gives
$$
 K(t)=\frac{t^2}{e^t-1}\int_{\mathbb R} e^{-tu}B(u)\,du.
$$

The Laplace rule of signs bounds the number of distinct zeros of a transform by the number of sign changes of its integrand. To see this, select a sign-change point $a$ and differentiate $e^{as}$ times the transform. The new integrand is multiplied by $a-u$, removing one sign change. Rolle's theorem gives the bound by induction, starting with a one-sign integrand. Here an exponential moment exists in a neighborhood of every transform argument used, including a small interval to the left of $s=0$ for $f$ and $D$. Thus a zero at the feasible endpoint counts as well. Applying the rule twice bounds the zeros of $f,D,f',D'$ by the sign changes of $B$. [Tokarev, Theorem 7 and Remark 8](https://doi.org/10.1017/S144678871100156X)

### The sign changes of $B$

Let $p_+=\Pr(X>0)$. Cauchy–Schwarz and $v<\mu$ give $p_+>\mu/(1+\mu)$. For $\mu\ge1$ the shape of $B$ is as follows.

- Before $\delta-1$, $B(u)=E[(u-Y)_+]$.
- On $[\delta-1,\delta]$, $B(u)=E[(u-Y)_+]-(u-\delta+1)^2/2$. Its curvature is $-1$ between integer breakpoints, and the interval contains at most one interior integer.
- On $[\delta,m-1]$, $B(u)=E[(Y-u)_+]-1/2$, a nonincreasing function.
- On $[m-1,m]$, $B(u)=(m-u)((m-u)/2-p_+)$, which is strictly negative in the interior.

For $\delta\ge1$, $B$ begins nonnegative and the signs can change at most three times. A sharper screen uses $j=\lfloor\delta\rfloor$, $\rho=\delta-j$, $P=E[(j-Y)_+]$ and $Q=\Pr(Y>j)$. When $\rho>0$, the value at the breakpoint is $P-(1-\rho)^2/2$ and the maximum on $[j,\delta]$ adds $(\rho-Q)_+^2/2$ to that value. Three sign changes require a strictly negative breakpoint and a strictly positive right maximum. An integer $\delta$ leaves no interior breakpoint and gives at most one sign change.

For $0<\delta<1$, $B$ begins negative on $(\delta-1,0)$, is concave on $[0,\delta]$, and has at most two sign changes. If $q=\Pr(Y>0)$, its maximum on $[0,\delta]$ is $(1-q)(\delta-(1+q)/2)$. In particular $f$ and $D$ are strictly negative everywhere when $\delta\le(1+q)/2$.

For $0<\mu<1$ and $m\ge2$, the left ramp ends at $m-1$. The interval $[\delta-1,m-1]$ has no interior integer and $B$ is concave there. On $[m-1,\delta]$ its slope is $p_+-\mu\le0$, since every positive count is at least 1. On $[\delta,m]$ the terminal formula applies and is negative in the interior because $p_+>\mu/(1+\mu)>\mu/2$. There is at most one sign change. For $m=1$ the score is $\mu/(s+1)+\log(1-\mu/(s+1))<0$ directly.

Consequently **both $f$ and $D$ have at most three zeros**. Three separate peaks would require at least four sign crossings, even with the first peak at the endpoint. For the integer profile the argument uses the zeros of the interpolated increment $D$ between lattice sites. It allows flat-topped peaks and establishes the same upper bound on the entire feasible integer ray. The bound on peaks is sharp in both domains. [Exact shape screen and sign cover](2026-11-29-binom-peaks-search-data/search.cpp)

## Witnesses and peak heights

### Two strict interior peaks

Take the histogram $(0:1,\ 14999:28096,\ 15000:1698)$. It has $n=29795$, $\mu=446881904/29795$ and $v=6702854855104/887742025$. The total likelihood increments for $N=15000,\ldots,15008$ have signs
$$
 +,\ -,\ -,\ -,\ +,\ +,\ +,\ +,\ - .
$$
In particular the endpoints of the two positive runs are certified by the following four comparisons.

| $N$ | Enclosure of $\ell(N+1)-\ell(N)$ |
|---:|---:|
| 15000 | $[25.50933414,25.50933415]$ |
| 15001 | $[-0.27620983,-0.27620982]$ |
| 15007 | $[0.12474638,0.12474639]$ |
| 15008 | $[-0.05655703,-0.05655702]$ |

The integer global peak is at $N=15008$, $p=3990017/3992530$, and the runner-up peak is at $N=15001$, $p=63840272/63850685$. The total log-likelihood difference $\ell(15008)-\ell(15001)$ lies in $[0.05464291725,0.05464291726]$.

The total continuous score is positive at 15000, negative at 15002, positive at 15005 and negative at 15012. These signs use all three allowed crossings. The two strict maxima and their intervening minimum lie in the following brackets.

| Stationary point | Size interval |
|---|---:|
| First maximum | $[15001.287567875,15001.287567877]$ |
| Minimum | $[15003.540634200,15003.540634203]$ |
| Second maximum | $[15008.200783431,15008.200783433]$ |

The continuous height of the second peak minus that of the first lies in $[-0.219066,-0.219059]$. The endpoint is increasing in both domains. The integer signs were independently replayed by a different expression in 75-digit interval arithmetic. The continuous brackets and height ordering were independently checked using digamma and log-gamma at 90 digits. [Full witness](2026-11-29-binom-peaks-search-data/witnesses.json) · [Independent replay](2026-11-29-binom-peaks-search-data/certify.py)

The directed search put most mass at $m-1$, added a tunable mass at $m$, and placed rare observations well below both. The mass at $m$ can lift the first rise while a later dip survives. The search maximized the minimum of a positive first increment, a reversed increment at a selected offset, and a later positive increment, each weighted by one plus its offset. The upper grid used 48 values of $m$ from 100 to 15,000, six low-cluster constructions, and optional mass at $m-2$. These included several zeros and ones and low clusters at intermediate scales. There were 13,730,000 floating-point proposals. A second directed panel for $2\le n\le94$ used 96,095 three- and four-level deficit shapes with $\delta\ge1$ and 1,441,425 translation proposals. It returned no positive nomination for either an endpoint rebound or two interior peaks. The panels used floating point to choose candidates. The certified witness and the universal bound supply the peak conclusions. [Upper-cluster search](2026-11-29-binom-peaks-search-data/stack-expanded.json) · [Small-cluster search](2026-11-29-binom-peaks-search-data/cluster-final/)

### Smallest witnesses

For the **integer** witness $(0:1,\ 54:93)$, $n=94$, $\mu=2511/47$ and $v=67797/2209$. The first three increment enclosures are
$$
 [-0.034992596,-0.034992595],\quad
 [0.022090747,0.022090748],\quad
 [-0.227857481,-0.227857480].
$$
The two peaks are 54 and 56. The endpoint wins with $p=93/94$, and $\ell(56)-\ell(54)\in[-0.012901848,-0.012901847]$. Exact rational likelihood comparisons verify all three signs and the height difference. On the continuous ray the endpoint and the maximum near 55.555075587 have the opposite order. The continuous interior peak gains $[0.016241967,0.016241970]$ over the endpoint. [Witness intervals](2026-11-29-binom-peaks-search-data/witnesses.json)

For the **continuous** minimum $(1:1,\ 16:23)$, $n=24$, $\mu=123/8$ and $v=575/64$. The endpoint 16 is a strict one-sided maximum. The first interior stationary point is a minimum in $[16.0067695891130,16.0067695891131]$. The interior global maximum is in $[16.2525574248416,16.2525574248426]$ and gains $[0.00301802725,0.00301802743]$ over the endpoint. The score signs, brackets and peak order have a 90-digit independent replay. Its integer profile has only the endpoint peak. The first increment lies in $[-0.067584246,-0.067584245]$ and the score has already turned negative again before size 17. [Witness intervals and replay](2026-11-29-binom-peaks-search-data/witnesses.json)

## Exhaustive range and minimum certificates

The following finite regions cover **every multiset** at the stated $n$ and $m$ bounds. Lists of bounds apply in increasing order of $n$. Each leaf uses the exact underdispersion test $S^2+n(S-\sum_i x_i^2)>0$, where $S=\sum_i x_i$. The enumeration fixes the extreme deficits and prunes a partial multiset only when even the optimal real-valued completion has nonpositive $g$. The real relaxation sets the free deficits to their common optimum, clamped to their allowed interval.

| $n$ | Maximum allowed count $m$ |
|---|---|
| 2–5 | 300, 300, 200, 150 |
| 6–9 | 100, 65, 50, 40 |
| 10–14 | 32, 28, 25, 21, 19 |
| 15–20 | 17, 16, 15, 14, 13, 12 |
| 21–24 | 11, 10, 10, 10 |
| 25–30 | 9, 9, 8, 8, 8, 8 |
| 31–40 | 7 |
| 41–54 | 6 |
| 55–74 | 5 |
| 75–94 | 4 |

The regions contain 19,130,230,937 multisets before the dispersion filter, including constants. There are 672,759,730 nonconstant underdispersed multisets. The zero-count screens and endpoint signs reduced these to 8,270,501 profiles requiring further increment checks. The check enclosed 28,569,711 additional increment evaluations and found zero integer bimodal profiles and zero unresolved cases. Overlap counts agree exactly with both preceding exhaustive sweeps. [Run summary](2026-11-29-binom-peaks-search-data/summary.json) · [Earlier exhaustive results](2026-11-29-binom-unimodal-report.md#sweep-coverage)

### All translations of the small-deficit shapes

At fixed deficits each unit increase of $m$ decreases the score at every $s\ge0$ by the strict inequality
$$
 f(s;m+1)-f(s;m)=\frac1{s+m+1}-\log\left(1+\frac1{s+m}\right)<0.
$$
The same monotonicity holds for $D(s;m)$ by integrating over a unit interval. With at most two zeros, bimodality requires a negative endpoint value of the score or increment and a subsequent rise. Hence it suffices to examine the first admissible translation with a strictly negative endpoint value. If there is no rise at that translation, all larger translations are excluded.

For $\delta<1$, the integer sweep examined every deficit partition potentially satisfying the sign screen through $n=39$, and all such partitions with up to four occupied levels for $40\le n\le94$. This covers arbitrary translations. It visited 17,555,013 normalized shapes and found just the $(0:1,\ 54:93)$ witness at the first negative translation. An extension with unrestricted support covered all eligible partitions at $40\le n\le45$, visiting 1,772,482 normalized shapes with zero integer bimodal profiles and zero unresolved cases. A separate two-valued sweep considered all 7,605 eligible $(n,k,b-a)$ shapes through $n=94$, with no bound on $a$. It certifies that $(94,54)$ is lexicographically minimal for the integer **two-valued** class. Shapes with $n=1$ have variance zero.

The continuous sweep of all eligible partitions through $n=24$ visited 23,118 normalized shapes and found only the $(1:1,\ 16:23)$ witness at a first negative translation. The limiting endpoint score used for that check is $\gamma+\log\delta-EH_Y$, where $H_Y$ is the harmonic number at the deficit. The finite-translation score approaches this limit from above. The Euler constant used in the check is enclosed by the harmonic expansion and its first omitted term. [Continuous and integer shift evidence](2026-11-29-binom-peaks-search-data/summary.json) · [Constant enclosure](2026-11-29-binom-peaks-search-data/witnesses.json)

Six continuous first-negative translations and one integer first-negative translation exceeded their first comparison windows. Each closes with a strictly negative upper bound on the initial slope, valid at every translation. The finite slopes are strictly below $1/\delta+E H_Y^{(2)}-\zeta(2)$ for $f$ and below $\log(1+1/\delta)-E[1/(1+Y)]$ for $D$. The former was bounded using a rational lower sum for $\zeta(2)$, and the latter using fixed-point log intervals. If a function has negative value and negative slope at the endpoint and its derivative has at most two zeros, any rise above zero would force at least three slope crossings before its eventual approach to zero from below. This closes all seven cases on the full translation ray. [Exact upper bounds for the seven slopes](2026-11-29-binom-peaks-search-data/summary.json)

### Larger deficit means at small $n$

For $\delta\ge1$, further primitives of $B$ give exact sign screens. Put $B_2=B$ and $B_r(u)=\int_{-\infty}^u B_{r-1}(v)\,dv$ for $r\ge3$. Changing the inner transform to one of these primitives introduces only a positive power of $t$. On $u\le m-1$ and $\mu\ge1$,
$$
 r!\,B_r(u)=r E[(u-Y)_+^{r-1}]
            -(u-\delta+1)_+^r+(u-\delta)_+^r .
$$
For instance $3 E[(\delta-Y)^2\mathbf{1}_{Y<j}]\ge1$ makes $B_3$ nonnegative throughout the left ramp. For $Y<j$ the ratio $(u-Y)^2/(u-\delta+1)^3$ decreases on that ramp and can be bounded at $\delta$. Thereafter $B$ is initially nonnegative and then nonpositive, or is nonpositive throughout, so $B_3$ adds at most one sign change. A shape surviving this screen has $3\delta^2<n$, because at least one observation has deficit zero. Thus the candidate deficit totals are bounded for each $n$ regardless of translation.

The exact enumeration retained 1,676,781 candidates through $n=45$ after the breakpoint and first primitive screens. It partitions the positive excess above $j=\lfloor\delta\rfloor$ conditional on the counts below $j$. For the 41,102 shapes requiring fourth or higher primitives, polynomial signs on deficit intervals were certified via rational Bernstein coefficients, up to rank eight. On the right, $B$ is negative after $\delta+(B(\delta))_+/\Pr(Y=\max Y)$ or after $m-1$, whichever is earlier. The certificates pick a cut at or after the former bound, within $\max Y-1$, so that the left polynomials apply for every translation. Beyond the cut $B_3$ is nonincreasing. Higher primitives inherit a single possible downward crossing when they start nonnegative, or when their derivative starts strictly negative and has a single possible downward crossing. The cubic checks also bound a possible recovery when the cubic is already negative at $\delta$. Fifteen shapes survived these screens at $42\le n\le45$. A direct integer replay certifies that each profile decreases on its entire size ray at the first underdispersed translation, excluding every larger translation as well. The primitive screens close all shapes through $n=41$ in both domains. [Direct replay of the 15 residual shapes](2026-11-29-binom-peaks-search-data/larger-deficit-replay/) · [Rational shape enumeration](2026-11-29-binom-peaks-search-data/small_shapes.py) · [Initial results](2026-11-29-binom-peaks-search-data/small-shapes.json) · [Higher-primitive certificates](2026-11-29-binom-peaks-search-data/small-shapes-tightened.json)

Combining these results excludes integer bimodality at **all $n\le45$ without a count bound** and proves the continuous minimum $(n,m)=(24,16)$. The unrestricted integer minimum remains open between 46 and 94 observations. A smaller integer witness would have to lie outside the finite frontier and the certified all-translation classes. At $n=94$, the question of a smaller $m$ is open in those same remaining classes. The remaining regions include $\delta\ge1$ at $n\ge46$ above the finite frontier, and $\delta<1$ there with five or more occupied levels.

## The two-valued class

For $k$ observations at $a$ and $n-k$ at $b$, put $d=b-a$, $q=k/n$ and $\delta=qd$. Two peaks require
$$
 \frac{1+q}{2}<qd<1.
$$
The lower inequality is the left-ramp maximum test. If $\delta\ge1$, there is no occupied deficit in the open left ramp $[\delta-1,\delta]$, so its concavity gives at most one sign change of $B$ across the whole support. The upper inequality therefore follows for two peaks in either domain.

Within this candidate band, an integer profile has two peak components exactly when $\Delta(b)<0$ and $\Delta(N)>0$ for some integer $N>b$, where $\Delta(N)=\ell(N+1)-\ell(N)$. The last strictly positive increment locates the interior peak, with an exact zero at the next increment allowing a plateau. All signs can be decided by finite rational likelihood comparisons using the signed tail bound below. In the continuous case the two conditions are $f(0)<0$ and $f(s)>0$ for some $s>0$. Each bimodal continuous profile then has exactly two score roots. Both domains have only endpoint-plus-interior bimodality in the two-valued class.

For fixed $(n,k,d)$ the endpoint criterion becomes easier and the rebound criterion harder as $a$ increases. This gives a contiguous band of translations with two peak components. For any positive offset $s$, $\ell(m+s)-\ell(m)$ also strictly decreases with translation, by integrating the score. If the winner switches within the band it goes from interior to endpoint as $a$ increases.

The finite grid maps all 899,835,000 parameter tuples in the stated range, of which 198,864,798 are underdispersed. This table counts only bimodal profiles. All winning comparisons are strict.

| Low multiplicity $k$ | Integer endpoint wins | Integer interior wins | Continuous endpoint wins | Continuous interior wins |
|---|---:|---:|---:|---:|
| 1 | 11,426 | 5,946 | 18,128 | 51,495 |
| 2 | 140 | 66 | 5,483 | 15,767 |
| 3–10 | 0 | 0 | 2,793 | 8,243 |
| Total | 11,566 | 6,012 | 26,404 | 75,505 |

The continuous map contains every integer bimodal tuple. In 244 of those tuples the endpoint wins on the integers and the interior peak wins on the continuous ray. The CSVs give the input tuple, both peak locations in the integer case, the interior bracket relative to $b$ in the continuous case, and the global winner in both. [Integer table](2026-11-29-binom-peaks-search-data/two-valued-integer.csv) · [Continuous table](2026-11-29-binom-peaks-search-data/two-valued-continuous.csv)

![Certified bimodality for low values 0, 25 and 100. Each dot marks a sample length and gap with two peaks. Color shows the higher peak and marker shape gives the low multiplicity.](2026-11-29-binom-peaks-search-data/two-valued-peaks.png)

## Certification and reproduction

For the exact tail let $P_k=E[\sum_{j=0}^{X-1}j^k]$ and $r=m-1$. The finite search uses the first integer $T\ge m$ for which
$$
 -g/2+\frac{\max(0,P_2-\mu^3/3)}{T}+\frac{P_3}{T(T-r)}<0 .
$$
It tests the inequality by clearing the positive rational denominators. The same expression remains negative for $z\ge T$ and bounds $z^2\ell'(z)/n$ above. Before that cutoff the integer checker uses the telescoped formula
$$
 D(s)=A(s+\delta)-A(s+m)+E\log\frac{s+\delta+1}{s+Y+1},
 \qquad A(x)=x\log(1+1/x).
$$
Finite boxes use a secant bound with interval curvature. The continuous score gets the same kind of enclosure, with the derivative sign and the global zero bound closing some remaining tails early.

The standalone checker constructs log intervals with a binary reduction and a 20-term atanh series. In the reduced range $|u|\le1/3$, the relative series tail is at most $3^{-40}/(41(1-1/9))$. The stable evaluation of $1-A(x)$ avoids subtracting two nearly equal quantities at large $x$. With at least 64 binary significand bits and round-to-nearest, the positive Horner evaluation, range reduction and each log term use fewer than 512 units of relative roundoff of size $2^{-63}$. The summations and products use a $2^{-49}$ allowance on the sum of the relevant absolute operands. The continuous peak heights additionally enclose the whole bracket using a bound on the derivative of the score. GMP exact rational likelihood cross-products handle overlapping small integer comparisons. Any remaining overlap is recorded as unresolved.

The independent map replay used fixed-point log intervals from correctly rounded 68-digit Decimal logarithms for every integer peak and height. For all continuous map rows it checked the endpoint and interior bracket signs, and the height order, with a 42-digit digamma/log-gamma formula. The separate named-witness script adds the exact integer likelihood products or 75-digit interval replay and 90-digit continuous replay described above. All finite-map and sweep verdicts closed.

All computation ran on the workstation with the slot wrapper and one numerical thread per worker. The exhaustive sweep used about 558 cumulative chunk-seconds, the initial integer translation sweep 295, its unrestricted-support extension 33, the integer map 4.7 and the continuous map 17.5. The independent integer map replay took 2.2 seconds and the continuous replay 197 seconds in a single slot. These times exclude queueing. The research data occupy about 26 MiB. [Chunked outputs](2026-11-29-binom-peaks-search-data/chunks/) · [Replay hashes](2026-11-29-binom-peaks-search-data/replay/) · [Run summary](2026-11-29-binom-peaks-search-data/summary.json)

Reproduce from the worktree root with the installed C++17 compiler, GMP, Python, NumPy, mpmath and Matplotlib. Chunks are atomic and can be reused.

~~~sh
d=dev/research/evaluations/2026-11-29-binom-peaks-search-data
mkdir -p build/tmp build/scratch
export TMPDIR="$PWD/build/tmp" MPLCONFIGDIR="$PWD/build/tmp/mpl"
exe="$PWD/build/scratch/binom-peaks-search"
/tmp/umvl-cpu/run g++ -O3 -std=c++17 -Wall -Wextra -Wconversion \
  "$d/search.cpp" -lgmpxx -lgmp -o "$exe"
for panel in two-minimum map deficits exhaustive; do
  /tmp/umvl-cpu/run4 nice -n 10 python3 -B "$d/run_search.py" "$panel" "$exe" "$d/chunks" --workers 3
done
for panel in continuous-map continuous-deficits unrestricted-deficits; do
  /tmp/umvl-cpu/run nice -n 10 python3 -B "$d/run_search.py" "$panel" "$exe" "$d/chunks" --workers 1
done
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/small_shapes.py" "$d/small-shapes.json" \
  --max-n 45 --tightened "$d/small-shapes-tightened.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/replay_larger_deficits.py" "$exe" \
  "$d/small-shapes-tightened.json" "$d/larger-deficit-replay"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/cluster_screen.py" "$d/cluster-final"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/stack.py" --output "$d/stack-expanded.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/certify.py" "$d/witnesses.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/summarize.py" "$d" --workers 1
~~~

The standalone checker built cleanly with GCC 15.2. The final workstation run of `just test-changed --no-long-double` exited successfully and selected zero families. The report's local links and the offline MathML preview passed validation.
