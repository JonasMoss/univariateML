# Independent review of the binomial size-profile peak theorem

TASK-595 · 29 November 2026 · review base `3f022600`

**Verdict: correct with fixes.** The uniform root and peak bounds, the two-interior witness and the two minimum-length histograms, the two-valued classification, the length-94 minimum for two-valued samples, and integer weak unimodality through length 20 all hold. The second application of the Laplace lemma needs a hypothesis on the exponentially weighted density. The archived short-sample replay also has one floating-point tail comparison. An exact strict cutoff adds one offset, whose increment is strictly negative. The fitter shortcuts are sound with the endpoint-zero case made explicit. [Theorem under review](2026-11-29-binom-peaks-theory-report.md)

Write \(Q(N)=\exp\ell(N)\) for the likelihood after profiling the success probability. Here \(n\) is sample length, \(m=\max X_i\), \(\mu=n^{-1}\sum X_i\), \(v\) is the empirical variance with divisor \(n\), and \(g=\mu-v\). The review concerns \(0<v<\mu<m\). The endpoint \(m\) is a strict integer peak when it beats \(m+1\). Write \(\Delta(z)=\ell(z+1)-\ell(z)\).

## Section 1. Root and peak bounds

**Sign-variation lemma — correct with a fix.** This is the Laplace form of the generalized Descartes rule, in the classical variation-diminishing theory of the exponential kernel. Karlin gives the classical framework. Jameson's Lemma 4.5 gives the compact-interval form with the same induction, and Bhaskar and Song's Theorem 4 gives the half-line form. Use the hypothesis that \(f\) is nonzero on a set of positive measure, has at most \(r\) essential sign changes, and \(\int e^{tx}|f(x)|\,dx<\infty\) for every \(t\) in the open parameter interval. Equivalently, for the second application one can first tilt at any interior parameter value so that the tilted density is integrable. [Karlin, *Total Positivity*, vol. I (1968)](https://books.google.com/books/about/Total_Positivity.html?id=z-EpAQAAMAAJ) · [Jameson (2006), Lemma 4.5](https://doi.org/10.1017/S0025557200179628) · [Bhaskar and Song (2014), Theorem 4](https://pmc.ncbi.nlm.nih.gov/articles/PMC5175586/)

Nearby absolute exponential moments dominate polynomial multiples of the integrand and justify differentiation and analyticity on the open interval. With zero sign changes, the transform has fixed strict sign. At an actual sign separator \(a\), multiplication by \(x-a\) reverses all signs strictly to its left and removes exactly that change, even when a zero interval intervenes. The new density remains nonzero on a set of positive measure. The derivative of the transform multiplied by \(e^{-ta}\) is the transform of this new density multiplied by \(e^{-ta}\). For any \(k\) distinct selected zeros with multiplicities \(q_i\), the derivative has at least \(\sum_i(q_i-1)\) zeros counted at those locations and \(k-1\) more in the intervening open intervals. This bounds \(\sum_i q_i\) by \(r\) by induction, excludes an identically zero transform, and requires no endpoint zeros or boundary limits. Reversing the transform argument handles \(e^{-tx}\).

**Score and kernel identities — correct.** Differentiating the profiled log likelihood gives
\[
s(z)=\ell'(z)/n=\sum_{j=0}^{m-1}\frac{\Pr(X>j)}{z-j}-\int_0^\mu\frac{dx}{z-x}.
\]
Indeed the entropy term has derivative \(\log(1-\mu/z)\), and observation \(X\) contributes reciprocals at \(j=0,\dots,X-1\). The exponential integral for each reciprocal turns the discrete sum into \(E[(e^{tX}-1)/(e^t-1)]\) and the integral into \((e^{\mu t}-1)/t\) before the common outer \(e^{-zt}\) weighting. Let \(U\) be uniform on \([0,1]\). The kernel \(K\) is the survival function of \(X\), plus that of \(U\), minus that of \(\mu+U\). Multiplying their transforms by \(t\) uses \(e^{ta}-1=t\int_0^a e^{tx}\,dx\) and gives \(F(t)=tW(t)\), where \(W(t)=\int e^{tx}K(x)\,dx\). Consequently
\[
s(z)=\int_0^\infty e^{-zt}\frac{tW(t)}{e^t-1}\,dt,\qquad
\frac{\Delta(z)}n=\int_0^\infty e^{-(z+1)t}W(t)\,dt
                =\int\frac{K(x)}{z+1-x}\,dx .
\]
Integrating \(s\) over one unit cancels the factor \(t/(e^t-1)\) and supplies the extra \(e^{-t}\). The relevant open interval is \(z>\max(m-1,\mu)\), so the feasible endpoint \(m\) is an interior point of the analytic domain. Compact support bounds \(|W(t)|\) by \(\|K\|_1e^{t\max(m,\mu+1)}\) for \(t\ge0\). This and the behavior at zero justify both changes of order of integration and local absolute exponential integrability for the lemma.

**Moments — correct.** Integrating the three survival functions gives \(\int K=\mu+1/2-(\mu+1/2)=0\). Their first \(x\)-weighted integrals are half their second raw moments, so
\[
\int xK(x)\,dx=\tfrac12\{v+\mu^2+\tfrac13-(\mu^2+\mu+\tfrac13)\}=-g/2.
\]
Thus zero is a simple zero of \(W\). The independent check integrated each affine piece of \(K\) exactly for ten histograms, then compared \(F=tW\), the score, and both difference representations by 85-digit numerical quadrature against the empirical exponential moment and the original log-gamma profile. It included zero observations, \(\mu<1\), an integer mean, a missing ceiling count, equality in each sufficient test, and the witnesses. The largest scaled discrepancy was below \(4\cdot10^{-82}\), with scaling by the larger of one and the two magnitudes. The quadrature is a numerical identity check. [Kernel check](2026-11-29-binom-peaks-review-data/kernel_checks.py) · [Kernel results](2026-11-29-binom-peaks-review-data/kernel-results.json)

**Sign count of \(K\) — correct.** Let \(p_+=\Pr(X>0)>0\). On \(0<x<\min(1,\mu)\), \(K=p_+-x\), so there is at most one initial downward crossing. When \(\mu<1\), \(K=p_+-\mu\le0\) on \((\mu,1)\) since \(X\ge\mathbf 1_{\{X>0\}}\). When \(\mu\ge1\), \(K=\Pr(X>x)-1\le0\) between 1 and \(\mu\). These pieces can be empty. All jumps are downward and come from the empirical survival function. The final rising pieces begin at a nonpositive limiting value. On \((\max(1,\mu),\mu+1)\) their formula is \(x-\mu-\Pr(X\le x)\). The open unit interval \((\mu,\mu+1)\) has at most one integer. An occupied level there can create at most one downward crossing between two upward crossings. Repeated observations give a single jump with the combined mass, and a zero observation enters only through the survival probability. Beyond \(\mu+1\) the kernel is nonnegative. An atom at \(\mu+1\) can drop a positive value to zero. Isolated point values and zero intervals contribute no essential sign variation. This gives at most four changes when \(m>\mu+1\). When \(m<\mu+1\) there is a terminal negative piece and no final upward crossing, giving at most three. When \(m=\mu+1\), \(\mu\) is an integer and there is no intervening jump in the open unit interval, giving at most two.

**Transfer to \(z\), signed tail, and integer consequences — correct.** The first transform uses at most \(r\) zeros counted with multiplicity when \(K\) has \(r\) sign changes. After the simple zero at zero, at most \(r-1\) zeros can lie at \(t>0\), and every sign change requires one. The factors \(t/(e^t-1)\) and \(e^{-t}\) are positive there. The second applications of the lemma therefore yield at most three zeros of each of \(\ell'\) and \(\Delta\), at most two when \(m<\mu+1\), and in fact at most one when \(m=\mu+1\).

With \(P_k=\sum_j\Pr(X>j)j^k\), the constant and linear coefficients in the expanded reciprocal use \(P_0=\mu\), \(P_1=(EX^2-\mu)/2\). The exact remainder contributes
\[
z^2s(z)=-g/2+\sum_j\frac{\Pr(X>j)j^2}{z-j}-\int_0^\mu\frac{x^2}{z-x}\,dx .
\]
The coarse bound \(-g/2+P_2/(z-m+1)\) is strictly negative at \(z\ge m+\lceil2P_2/g\rceil\), including \(P_2=0\). The sharper bound in the theorem is valid by writing \(j^2/(z-j)=j^2/z+j^3/[z(z-j)]\) and using \(\int_0^\mu x^2/(z-x)\,dx\ge\mu^3/(3z)\). The strict negative score tail implies a strict negative difference tail.

Three strict integer peaks supply ordered nonzero increment signs \(-,+,-,+,-\) even if the first peak is at \(m\). The signs require four distinct real zeros of \(\Delta\). Two interior strict integer peaks supply \(+,-,+,-\), using three zeros. The same reasoning with the analytic score applies to continuous strict peaks. Three maximizing runs would supply a negative departure from the first, a positive entry into the second, a negative departure from it, a positive entry into the third, and a final negative departure. Each run is finite by the signed tail. For any \(k\) distinct maximizing integers, Rolle gives \(k-1\) distinct score zeros in the disjoint intervals between consecutive ones. Hence the stated caps are two strict peaks, two maximizing runs and four maximizing integers.

## Section 2. Two interior peaks

**Correct, independently certified.** Use the full binomial likelihood \(Q(N)\), computed with the binomial coefficients and \(p=\mu/N\). Directed bounds on the five ratios below exclude one. The displayed bounds round the stored intervals farther outward.

| Ratio | Enclosure |
|---|---:|
| \(Q(2001)/Q(2000)\) | \([1.10997235,1.10997236]\) |
| \(Q(2002)/Q(2001)\) | \([0.98782134,0.98782135]\) |
| \(Q(2003)/Q(2002)\) | \([1.05010031,1.05010032]\) |
| \(Q(2004)/Q(2003)\) | \([0.87985429,0.87985430]\) |
| \(Q(2003)/Q(2001)\) | \([1.03731150,1.03731151]\) |

The histogram is \(\{0^1,1999^{3766},2000^{150}\}\). The exact moments agree with the theory report. The four increment signs isolate three distinct real difference zeros. They exhaust its allowance, and the sign after 2003 stays negative. Thus 2001 and 2003 are strict interior peaks and 2003 is the unique global size. The mean-value theorem supplies four ordered score signs \(+,-,+,-\) from the four open unit intervals. This gives three simple score zeros and two strict interior continuous maxima. Both three-zero bounds are sharp. [Independent likelihood intervals](2026-11-29-binom-peaks-review-data/likelihood-results.json)

## Section 3. Two-valued samples

**Profile formulas, translations and exact region — correct.** Let the sample take \(a<b\), with \(k\) of its \(n\) observations at \(a\), \(h=b-a\), \(\pi=k/n\), \(d=\pi h\), and \(u=y+1\). If \(d\ge1\), neither observed level is strictly between \(\mu\) and \(\mu+1\), so the one-zero criterion applies. If \(d<1\), the gap is \(b-d-d(h-d)\ge(1-d)(h-d)>0\). Two strict peaks then require the endpoint and a separated interior peak. The upper-excess test below gives strict decrease if \(2d\le1+\pi\), covering \(h=1\) and \(d\le1/2\).

The ratio of adjacent binomial coefficients is \((b+u)/(u+b-X)\), and the profiled entropy increment integrates \(\log(u+d-r)-\log(b+u-r)\) over \(0\le r\le1\). Thus the increment per observation is
\[
I_y(b)=A_d(u)-E\log(1+(b-X)/u)+B(b+u),
\quad
A_d(u)=\int_0^1\log(1+(d-r)/u)\,dr,\quad
B(t)=\int_0^1-\log(1-r/t)\,dr.
\]
The expectation for two values is \(\pi\log(1+h/u)\). Integration gives the stated \(A_d\) and \(B\) formulas. At fixed deficits the only \(b\)-dependent term is \(B(b+u)\), strictly decreasing to zero. The sum of \(B\) terms through \(y=r-1\) is \(r+H(b)-H(b+r)+\log[(b+r)!/b!]\) with \(H(t)=t\log t\), so the stated \(G_r\) and its strict decrease in \(b\) follow. The signed tail at \(b=h\) applies at every larger translate, validating the stated \(Y\). In \(h\ge2,\ 1/2<d<1\), the exact strict region is the union over \(2\le r\le Y\) of \(I_0<0,\ I_{r-1}>0,\ I_r<0\). These signs account for the two real roots and leave just \(b,b+r\) as global candidates. A falling zero at integer offset \(r\) gives the adjacent pair \(b+r,b+r+1\) instead when \(I_0<0,\ I_{r-1}>0,\ I_r=0,\ I_{r+1}<0\). The sign of \(G_r\) orders the endpoint against the interior candidate or tied pair.

**Asymptotics — correct with a rate clarification.** At fixed \(y\), the finite-\(h\) correction to \(A_d(u)\) is \(O(\log(h)/h)\) uniformly in \(b\ge h\) for \(d\) in a compact subset of \((0,1)\). A bound relative to \(A_{d_*}(u)\) also includes \(O(|d-d_*|)\). For \(F_y(d)=A_d(y+1)\), strict Jensen gives \(F_y(1/2)<0\), the integrand gives \(F_y(1)>0\), and differentiation in \(d\) gives strict increase. The derivative of \(uA_d(u)\) in \(u\) integrates \(\log(1+s)-s/(1+s)\), which is positive except at \(s=0\) for \(s>-1\). Therefore the roots strictly decrease with \(y\). The expansion \((d-1/2)/u+O(u^{-2})\) gives their limit \(1/2\). In particular, the first threshold \(d_0\) satisfies \((1+d_0)\log(1+d_0)-d_0\log d_0=1\). The independent exponential comparisons give \(0.542<d_0<0.543\).

For \(d_*<1/2\) the gate gives strict decrease for all large \(h\). For \(d_*>d_0\) the endpoint increment is eventually positive and the two-zero bound with a negative tail forces a single maximizing run of one or two adjacent sizes. For \(1/2<d_*<d_0\) the endpoint increment is eventually negative and some fixed later increment is positive. The partial sums of \(F_y(d_*)\) tend to \(+\infty\) by the positive harmonic leading term. A fixed finite sum is therefore strictly positive and its finite-\(h\) counterpart eventually proves the interior win. This permits an adjacent tie at the interior peak. The boundary limits \(1/2,d_0\) alone permit different behaviors. Rational target values from either adjacent open range can approach either boundary, with \(h\) chosen large at each target and \(\pi=d/h\) realized by integer counts. The finite inequalities classify each such sample.

**Minimum length 94 — correct, independently certified.** For strict bimodality \(2\le h\le\lfloor(n-1)/k\rfloor\) and \(n/2<kh<n\). Reducing \(k/n\) rescales the whole log likelihood by a positive constant. At each reduced triple, monotonicity in \(b\) makes the first strictly negative endpoint translate sufficient. If the infinite-shift endpoint sign is positive, there is no such translate. If it is negative, doubling and integer bisection locate it and exclude earlier shifts. The author’s Jensen bound uses \(A_d(u)<(d-1/2)/u\), \(\log(1+h/u)\ge h/(u+h/2)\), and \(B(t)\le 1/[2(t-1/2)]\) for \(t\ge2\). For the last inequality, bound the coefficients of \(t^{-j}\) for \(j\ge2\) in the \(B\) series by \(1/6\) and sum, then use \(t\ge2\). Substituting gives the stated bracket and cutoff, with a signed-score cutoff when its denominator is nonpositive.

For the author’s logarithm enclosure, a positive argument of at most 256 bits gives a logarithm below 256 in magnitude. Its correctly rounded 60-digit error is below \(10^{-56}\), which is smaller than one \(2^{-100}\) grid unit. The padding by grid units and endpoint swaps for negative coefficients preserve inclusion.

The author replay reproduced 5,971 triples, 2,924 least translates and 8,662 later sign probes with one positive. The independent replay enumerated \(h\) first, bounded the likelihood ratio by directed products of rational powers, and used \(B(t)\le1/[2(t-1)]\) or the exact signed-score cutoff. The simpler bound takes 12,344 later probes, with the largest tail offset 270. The sole recovery was again \((n,k,h,b,y)=(94,1,54,54,1)\). For that triple the recovery at \(y=1\) persists at \(b=55\) and is negative at \(b=56\). All other offsets and larger shifts are excluded. Full exact rational likelihoods confirm the two histograms \(\{0^1,54^{93}\}\) and \(\{1^1,55^{93}\}\), with strict peaks at \((54,56)\) and \((55,57)\) and unique global sizes 54 and 55, respectively. [Author archive](2026-11-29-binom-peaks-theory-data/results.json) · [Independent check](2026-11-29-binom-peaks-review-data/likelihood_checks.py) · [Independent results](2026-11-29-binom-peaks-review-data/likelihood-results.json)

## Section 4. Sufficient tests and length 20

**Ceiling and upper-excess tests — correct.** For noninteger \(\mu\), put \(c=\lceil\mu\rceil\), \(\delta=c-\mu\). When \(c>1\), the ramp limits at \(c\) are \(\delta-\Pr(X<c)\) and \(\delta-\Pr(X\le c)\). The slope on each side is one. Equality at the left limit means the left side approaches zero from below. Equality at the right limit means the right side rises from zero. Thus a downward sign crossing requires precisely the two strict inequalities. For \(c=1\), \(\delta\le\Pr(X=0)\) and the left limit is nonpositive. For integer \(\mu\) or a missing ceiling atom there is no interior downward crossing. In each of these cases \(K\) has at most two sign changes.

In the remaining case let \(L=\delta-\Pr(X<c)>0\), \(R=\Pr(X\le c)-\delta>0\), and \(J(x)=\int_x^\infty K(t)\,dt\). The positive triangular piece before \(c\) starts at \(c-L>\mu\). After \(c\), \(K<0\) on \((c,c+R)\), and \(K\ge0\) from \(c+R\) onward. Integrating gives \(J(c)=E(X-c)_+-(1-\delta)^2/2\) and \(J(c-L)=J(c)+L^2/2\). From \(J(0)=0\) and \(J'=-K\), \(J\) first decreases, then can increase to its local maximum at \(c-L\), decrease to \(c\), increase through \(c+R\), and thereafter decrease toward zero. Any zero segments are harmless. If \(J(c)\ge0\), the last local minimum is nonnegative. If \(J(c-L)\le0\), the local maximum before \(c\) is nonpositive. Either gives at most one sign change. Since \(J\) has compact support and \(\int J=-g/2\), integration by parts gives \(W(t)=t\int e^{tx}J(x)\,dx\) with a nonzero transformed density and the two applications of the lemma yield at most one zero of each profile transform. For \(c=m<\mu+1\), applying either the ceiling test or \(J(c-L)\le0\) makes \(J\le0\) everywhere with nonzero integral. If the count test holds and \(m-\mu=\delta\le1/2\), then \(L\le\delta\le1-\delta\) makes \(J(c-L)\le0\), since the upper excess is zero. For two values with \(d<1\), \(L=d-\pi\) and \(2d\le1+\pi\) similarly give \(L\le1-d\). These yield the stated strict-decrease cases.

**Finite reduction and coverage over translations — correct.** Set \(j=n(c-\mu)\), \(q=\#\{X_i<c\}\), \(r=\#\{X_i>c\}\) and \(A=\sum_i(X_i-c)_+\). Failure of the sufficient tests is exactly
\[
q<j<n-r,\qquad 2nA<(n-j)^2<2nA+(j-q)^2 .
\]
The first bound on \(2nA\) gives \(A<n/2\) and \(A+j<n/2+j^2/(2n)<n\). Every possible residual histogram comes from partitioning \(A+j\) into \(q\) lower deficits and \(A\) into \(r\) upper excesses, with the other observations at the ceiling. Conversely these partitions give the stipulated relative mean and pass exactly the residual inequalities. The author’s partition recursion is complete, including the empty upper partition when \(A=0\). The independent replay enumerated the lower total first and matched every per-length histogram count.

For deficits \(D=m-X\), let \(d=ED\) and \(H_D=\max D\). The least allowed maximum is \(b_0=\max(H_D,\lfloor d+v\rfloor+1)\) because \(g=b-d-v\). The strict negative tail at \(b_0\) carries to every \(b\ge b_0\). For each tested offset \(y\), the minimum of the first-negative translations of the earlier offsets is the first translation at which any earlier offset can be negative. Below it there can be no earlier negative, and at or above it a nonpositive \(I_y\) at that translation implies nonpositivity forever by monotonicity. The running minimum in the replay tests exactly this condition. This covers all integer translations.

**Length 20 conclusion — correct with a replay fix.** The original replay matched the archived JSON byte for byte, including 8,522 histograms and 106,676 tested offsets. In `score_tail`, `max(0, p2 - mean**3 / 3)` can return the integer `0`. Its division by `mid` then gives the float `0.0` and the subsequent addition rounds the other term. For \(\{0^1,2^1,4^1,5^4,6^{11}\}\), the rational sharper bound is exactly zero at \(z=14\): \(P_2-\mu^3/3=-7426/2187\), \(P_3=1456/9\), and \(P_3/(14\cdot9)=g/2=104/81\). The float rounds that term down and the archive skips offset 8. Replace `max(0, ...)` with `max(Fraction(0), ...)` to keep the stated strict comparison exact. The patched replay and the independent replay both test **106,677** offsets, with length 18 changing from 15,320 to 15,321. No other archived count changes. Exact rational comparison gives \(Q(15)<Q(14)\) in the affected histogram. The omitted increment can also be signed on paper, since the integral lower bound in the sharper score inequality is strict for \(\mu>0\). All tests exclude a negative increment followed by a positive one. The integer profile is weakly unimodal for \(n\le20\), including possible adjacent equal values. [Independent short-sample coverage and exact boundary comparison](2026-11-29-binom-peaks-review-data/likelihood-results.json)

## Section 5. Fitter shortcuts

**Integer gates and one-crossing search — correct with an explicit equality branch.** Cumulative counts, the sum, and one upper-excess sum suffice for the gates. Use sufficiently wide or checked integer arithmetic, including for \(n^2g=nS+S^2-n\sum_i X_i^2\), where \(S=\sum_i X_i\). A one-zero certificate together with \(\Delta(m)<0\) makes \(m\) the unique winner. If \(\Delta(m)=0\) is proved exactly, \(m,m+1\) are the full maximizing set because that zero spends the allowance and the tail is negative. From \(\Delta(m)>0\), bracket the simple falling crossing by doubling or a certified negative tail and bisect at integer increments. Strict signs \(\Delta(k-1)>0>\Delta(k)\) give size \(k\), and an exact falling zero \(\Delta(k)=0\) gives sizes \(k,k+1\).

**Two-root and three-root shortcuts — correct.** When \(m\le\mu+1\) and \(\Delta(m)>0\), the negative tail requires an odd-multiplicity crossing. Any additional root would either reverse the endpoint parity or require at least two further units of multiplicity, so the unique root is simple. If there is a strictly negative endpoint probe, a later strictly positive one, and a strictly negative tail, the two brackets each contain one simple root. Compare the endpoint with the falling-branch peak or pair. The prior one-zero/177-hundreds witness shows a strictly negative endpoint can lose to a later maximum when only the two-root bound is available. In the general case four ordered strict probes \(+,-,+,-\) spend all three roots and fix the signs outside and between the brackets. Bisect the two falling intervals and compare all their candidate sizes, carrying along any adjacent exact ties. A sign interval containing zero requires a resolved sign or an exact equality before closing the shortcut. Use the global cover if the probes, ties, height ordering or budget leave the shortcut unresolved. A successful, unrefuted search retains the uncertified fallback if its certificate cannot close. [Earlier negative-endpoint counterexample](2026-11-29-binom-unimodal-report.md#verdict) · [Global cover and fallback](2026-11-29-binom-scan-report.md#outcomes-and-work-budget)

## Atlas wording

Use the following text for `binom / all free / uniqueness`, with status `written` and direction `exact`. The finite comparison continues to supply the exact argmax characterization. The new root argument is a written proof, with independent computed certificates for the examples and finite exclusions. [Current atlas](../existence-atlas/atlas.csv)

> All-zero data maximize on the size-zero and probability-zero axes. A positive constant \(m\) has the unique fit \((m,1)\). For other positive-mean samples the maximizing set is empty when the empirical variance \(v\), with sample-size divisor, is at least the mean \(\mu\). For \(v<\mu\) take every size \(m\le N<C\) attaining the largest profiled likelihood and pair it with \(\mu/N\), using the strict Poisson-witness cutoff in `MC2Binomial.all_free_finite_comparison`. The integer profiled likelihoods are rational and admit exact comparisons. The continuous score and real forward difference each have at most three zeros counted with multiplicity, at most two if \(m<\mu+1\), and at most one if \(m=\mu+1\). The integer profile has at most two strict local maxima, at most two contiguous runs of maximizing sizes, and at most four maximizing sizes in total. Both strict peaks can be interior. One zero, 3,766 copies of 1,999 and 150 copies of 2,000 give strict peaks at 2,001 and 2,003, with unique global size 2,003. Certified finite enumeration and shift monotonicity give weak unimodality on the integer grid through length 20, with observation values unbounded.

For the sample-checkable uniqueness and two-valued cases, use the following text.

> If the mean is an integer, or the count at its ceiling fails \(\Pr(X<c)<c-\mu<\Pr(X\le c)\) for \(c=\lceil\mu\rceil\), the score and forward difference each have at most one zero. With the strict count inequalities, the same holds if \(2nA\ge(n-j)^2\) or \(2nA+(j-q)^2\le(n-j)^2\), where \(j=n(c-\mu)\), \(q=\#\{X_i<c\}\), and \(A=\sum_i(X_i-c)_+\). In these cases a unique size or two adjacent equal sizes maximize.
>
> A two-valued sample can have two strict peaks only with a strict endpoint peak. With lower-level fraction \(\pi\), gap \(h\), maximum \(b\) and \(d=\pi h\), the exact strict region has \(h\ge2,\ 1/2<d<1\) and \(I_0(b)<0,\ I_{r-1}(b)>0,\ I_r(b)<0\) for some integer \(r\ge2\), where \(I_y=A_d(y+1)-\pi\log(1+h/(y+1))+B(b+y+1)\) is the per-observation forward difference at \(b+y\), where \(A_d(u)=\int_0^1\log(1+(d-t)/u)\,dt\) and \(B(s)=1+(s-1)\log(1-1/s)\). The strict peaks are \(b,b+r\), and their height difference per observation is \(\sum_{y<r}I_y(b)\). With \(h\to\infty,\ b\ge h,\ d\to d_*\in(0,1)\), the open range \(1/2<d_*<d_0\) eventually has a strict endpoint peak and a separated, globally winning interior peak, allowing two adjacent equal sizes at that interior peak. For \(d_*<1/2\) there is eventually strict decrease, and for \(d_*>d_0\) there is eventually one maximizing run. The threshold solves \((1+d_0)\log(1+d_0)-d_0\log d_0=1\) and lies between 0.542 and 0.543. The least sample length with two strict integer peaks in the two-valued class is 94. At that length the only histograms are one 0 and 93 copies of 54, or one 1 and 93 copies of 55. The endpoint wins in both.

**Frontier text.**

> Existence and possible spacing of distinct nonconstant global co-winners remain open within the caps of four sizes and two runs. In particular a separated tie requires exact equality of the two candidate heights and dominance over all feasible sizes. The least unrestricted length with two strict integer peaks lies in \([21,94]\). The least length with two strict interior integer peaks lies in \([21,3917]\) and would require at least three observed levels.

The two-valued coverage excludes separated global co-winners through length 94. Two separated global runs would require a negative endpoint increment followed by a positive increment under the two-root bound. An initial endpoint plateau, or a first run strictly inside the grid, would require an additional zero. At the only recovered translates the exact height comparisons are strict. A general equality exclusion or a certified exact tie remains open, as does an exhaustive search at lengths above 20 over all relative histograms. The short-sample replay certifies the integer grid. Production coverage and work cost of the proposed shortcuts remain unmeasured.

## Reproduction

All final computations ran on the workstation. The changed-family check selected zero families and exited successfully, with no builds. The likelihood check uses the Python standard library. With \(S=\sum_i X_i\) and \(F=nN-S>0\), cancellation in \(Q(N+1)/Q(N)\) gives
\[
\left(\frac{F+n}{F}\right)^F\left(\frac{F+n}{n}\right)^n
\left(\frac{N}{N+1}\right)^{nN}\prod_i\frac1{N+1-X_i}.
\]
The checker encloses such products with directed 45-digit divisions and multiplications, including exponentiation by repeated multiplication. For the infinite-shift ratio at fixed offset and deficits, only the \(N/(N+1)\) power changes, to \(e^{-n}\). The checker bounds \(e\) by the factorial series through term 55 and an upper remainder \(2/56!\). The kernel check used the workstation’s existing mpmath installation.

```sh
export TMPDIR=$PWD/build/tmp JUST_TEMPDIR=$PWD/build/tmp XDG_RUNTIME_DIR=$PWD/build/tmp
mkdir -p "$TMPDIR" build/scratch
d=dev/research/evaluations/2026-11-29-binom-peaks-review-data
theory=dev/research/evaluations/2026-11-29-binom-peaks-theory-data
/tmp/umvl-cpu/run nice -n 10 python3 -B "$theory/check.py" > build/scratch/binom-peaks-theory-replay.json
cmp "$theory/results.json" build/scratch/binom-peaks-theory-replay.json
sed 's/correction = max(0, p2/correction = max(Fraction(0), p2/' "$theory/check.py" > build/scratch/binom-peaks-theory-exact.py
/tmp/umvl-cpu/run nice -n 10 python3 -B build/scratch/binom-peaks-theory-exact.py
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/likelihood_checks.py"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/kernel_checks.py"
GIT_OPTIONAL_LOCKS=0 /tmp/umvl-cpu/run4 just test-changed --no-long-double
```

[Likelihood check and results](2026-11-29-binom-peaks-review-data/likelihood_checks.py) · [Kernel check and results](2026-11-29-binom-peaks-review-data/kernel_checks.py)
