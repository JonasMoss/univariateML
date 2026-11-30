# Certifying the binomial size profile in logarithmically many passes

TASK-597 · 29 November 2026 · base `3227d72b` · worktree branch `claude/binom-fastcert` · revised after review and wired in under TASK-599, 30 November 2026 ([Changes after review](#11-changes-after-review))

Coverage: · Grade:

## Verdict

- **Proved.** The per-observation increment \(f(w)=[\ell(w)-\ell(w-1)]/n\), \(w=N+1\), equals the Jensen gap of the sample for \(-\log(1-y/w)\) minus an explicit positive Poisson term (Lemma 1). It has a convergent Taylor expansion about any \(w_0\) beyond \(s=\max(m,\mu+1)\) whose coefficients are moments of two equal-mass, equal-mean measures, and a convergent power series in \(1/w\) whose coefficients are moments of the sample. Both carry explicit truncation bounds (Lemmas 2 and 3). [Section 1](#1-representation-and-expansions)
- **Proved.** A certificate built on these expansions is sound: when it reports success, the reported size is the unique global maximizer of the integer profile (Theorem 1). Soundness does not use the peak theorem. [Section 2](#2-the-certificate)
- **Proved.** Its near grid is built in integers, so it makes at most \(\max(1,\lceil\log_2(2m+4)\rceil-4)\) model builds of \(O(kp)\) work each, with degree \(p\le64\), in floating point as in exact arithmetic (Theorem 2). In exact arithmetic its polynomial phase terminates on every near interval where \(f\) has no multiple zero, with at most \(\max(1,16\kappa)\) piece tests for an explicit local condition number \(\kappa\) (Proposition 3). Classification adds point evaluations at piece ends and crossings, and far pieces whose number grows with the logarithm of the tail reach. The total is logarithmically many model builds in \(m\), plus condition-dependent classification and logarithmic tail reach. It is not independent of \(\hat N\). [Section 3](#3-cost)
- **Proved.** In the oracle model of the current branch-and-bound, which knows \(G\) and \(L\) only as nonincreasing functions, every size \(N\) with \(D(\hat N)-D(N)<[G(N-1)-G(N)]+[L(N)-L(N+1)]\) must be evaluated (Proposition 4). With point values of the profile and the three-zero theorem alone, every size below the tail cutoff must be evaluated (Proposition 5). Linear cost is forced by those models, not by the problem. [Section 4](#4-lower-bounds)
- **Observed.** The forced set of Proposition 4 has \(1.7\hat N\) to \(2.6\hat N\) sizes on the coordinator's cost samples. That is consistent with the measured \(5\hat N\) cost of the current scan.
- **Certified numerically.** The implementation in `binom/mle.hpp` (`binom_detail::taylor_certificate`, now the first certificate of `binom_mle`) certified all 26 benchmark samples and all 2,226 stress samples in both precision modes. This includes the pre-wiring fitter's uncertified fits up to size \(3.3\times10^{11}\) in both modes, and up to \(3.0\times10^{14}\) in native long double. Certification used 68 to 865 work units per benchmark fit (68 to 845 native and 68 to 740 double-only in the rerun after review), against 101 to over 400,000 evaluations for the current scan. [Section 5](#5-benchmarks)
- **Certified numerically, then confirmed independently.** For the three large-size stress samples of the scan report, the certified sizes are 1,000,023, 8,334,166 and 333,333,500,000. Before wiring, the fitter returned 8,333,985 in the double-only build for the second and 335,953,181,706 or 53,732,541,281 for the third, all flagged uncertified. The wired fitter returns the certified sizes. Every certified size in the benchmark and limit probes, except the three peak witnesses, was re-proved at 80 digits by an argument that does not use the new code (one-zero gates of the theory report plus crossing signs). The witnesses are covered by the exhaustive reference and the theory report.
- **Observed.** Across 2,226 stress samples the certificate agreed with an exhaustive quad-precision reference in both builds, with no declines. A 60-digit audit found every floating-point value, coefficient and remainder inside its claimed bound, with largest ratio 0.997.
- **Proved.** In two-valued samples with \(h\to\infty\), \(d\to d_*\in(1/2,1)\) and \(b/h\to\beta_*\), the interior peak sits at \(b+c^*(d_*,\beta_*)\,h+o(h)\), where \(c^*\) is the unique zero of \(\Phi(c)=\frac{d-1/2}{c}-d\log(1+\frac1c)+\frac{1}{2(\beta+c)}\) (Theorem 6). **Observed:** the coordinator's offsets are within \(0.25\%\) of \(c^*h\) at \(h=30{,}000\), \(d=0.54\). [Section 6](#6-where-the-interior-peak-sits)
- **Open.** Whether the \(\log m\) factor in the number of model builds is necessary. The trivial lower bound is \(\Omega(k+\log\hat N)\). Also open: the second-order term of the interior peak offset. [Section 10](#10-open-items)

Notation follows the theory report: \(n\) observations with maximum \(m\), mean \(\mu\), variance \(v\) (divisor \(n\)), \(g=\mu-v>0\), \(k\) distinct values. The profile is \(\ell(N)=\sum_i\log\binom{N}{x_i}+S\log\frac{\mu}{N}+(nN-S)\log(1-\frac{\mu}{N})\) and \(\Delta(N)=\ell(N+1)-\ell(N)\). [Theory report](2026-11-29-binom-peaks-theory-report.md) · [Current certificate](2026-11-29-binom-scan-report.md) · [Cost experiment](../../roadmap/2026-11-29-binom-peaks-paper.md)

## 1. Representation and expansions

**Lemma 1 (Jensen-gap form).** For real \(w>s=\max(m,\mu+1)\) put \(\ell_2(D)=-\log(1-D)-D\) and \(\bar\varphi(A)=1-A\log(1+1/A)=\int_0^1\frac{r}{A+r}\,dr\). Define
\[
f(w)=E\,\ell_2\!\Big(\frac{X-\mu}{w-\mu}\Big)-\big[\bar\varphi(w-\mu-1)-\bar\varphi(w-1)\big].
\]
Then \(\Delta(N)=n\,f(N+1)\) for every integer \(N\ge m\). Equivalently, \(f(w)=E_{\nu_1}\lambda_w-E_{\nu_2}\lambda_w=E_{\nu_2-\nu_1}\log(w-Y)\) with \(\lambda_w(y)=-\log(1-y/w)\), \(\nu_1=\mathcal L(X)+\mathrm{U}[0,1]\) and \(\nu_2=\delta_0+\mathrm U[\mu,\mu+1]\). Both measures have mass 2 and mean \(\mu+\frac12\), and both are supported in \([0,s]\). Their second moments differ by \(-g\).

*Proof.* With \(H(t)=t\log t\), the log-gamma ratios give
\[
\frac{\Delta(w-1)}{n}=E\log\frac{w}{w-X}+[H(w-\mu)-H(w-\mu-1)]-[H(w)-H(w-1)].
\]
The bracket terms come from \(S\log\frac{w-1}{w}\) and the two entropy terms, collecting \(\log w\) with coefficient \(-w\) and \(\log(w-1)\) with coefficient \(w-1\). Since \(A\log(1+1/A)=H(A+1)-H(A)-\log(A+1)\), we have \(\bar\varphi(A)=1+\log(A+1)-[H(A+1)-H(A)]\). Hence
\[
\bar\varphi(w-1)-\bar\varphi(w-\mu-1)=\log\frac{w}{w-\mu}-[H(w)-H(w-1)]+[H(w-\mu)-H(w-\mu-1)].
\]
Subtracting, \(\Delta(w-1)/n=E\log\frac{w}{w-X}-\log\frac{w}{w-\mu}+\bar\varphi(w-1)-\bar\varphi(w-\mu-1)\). The first two terms combine to \(E\log\frac{w-\mu}{w-X}=E[-\log(1-D)]\) with \(D=(X-\mu)/(w-\mu)\). Since \(ED=0\), this equals \(E\,\ell_2(D)\). Every logarithm is defined because \(w>m\) and \(w>\mu+1\). For the measure form, \(\int_0^1\lambda_w(a+r)\,dr=\lambda_w(a)+\bar\varphi(w-a-1)\), by the same \(H\) identity, and \(\lambda_w(0)=0\). The masses and means are immediate. The second moments are \(\mu^2+v+\frac13\) and \(\mu^2+\mu+\frac13\). Because the masses are equal, the \(\log w\) parts cancel in \(E_{\nu_1-\nu_2}\lambda_w\). \(\square\)

This is the theory report's \(\int K(x)/(z+1-x)\,dx\), since \(K\) is the difference of the survival functions of \(\nu_1\) and \(\nu_2\). The new form matters numerically. Each Jensen term \(\ell_2(D)\) is nonnegative, and the Poisson term equals \(\mu\int_0^1\frac{r\,dr}{(w-1+r)(w-\mu-1+r)}\), which is positive. For large \(w\), \(f\) is thus a difference of two positive quantities of sizes about \(v/(2w^2)\) and \(\mu/(2w^2)\), rather than of the \(O(\mu/w)\) terms of the elementary formula. The scan report's open entry asks for an increment comparison that stays accurate after the first-order dispersion terms cancel, and this form provides one. [Scan report, open entries](2026-11-29-binom-scan-report.md#open-entries)

**Lemma 2 (expansion near the support).** Let \(w_0>s\), \(0<r<w_0-s\), \(\theta_y=r/(w_0-y)\) and \(\theta=r/(w_0-s)\). For \(|t|\le1\),
\[
f(w_0+rt)=f(w_0)+\sum_{j\ge1}\beta_jt^j,\qquad \beta_j=\frac{(-1)^{j-1}}{j}E_{\nu_2-\nu_1}\theta_Y^j .
\]
For \(p\ge1\), the remainder after degree \(p\) and its \(t\)-derivative are bounded by
\[
R_0=\frac{E_{\nu_1+\nu_2}\theta_Y^{p+1}}{(p+1)(1-\theta)},\qquad R_1=(p+1)R_0 .
\]
The uniform parts are explicit: \(\int_a^{a+1}\theta_y\,dy=r\log\frac{w_0-a}{w_0-a-1}\). For \(j\ge2\), \(\int_a^{a+1}\theta_y^j\,dy=\frac{1}{j-1}\sum_{i=1}^{j-1}\alpha^i\beta^{j-i}\) with \(\alpha=r/(w_0-a-1)\) and \(\beta=r/(w_0-a)\).

*Proof.* By Lemma 1, \(f(w)=E_{\nu_2-\nu_1}\log(w-Y)\). For \(y\le s\), \(\log(w_0+rt-y)=\log(w_0-y)+\sum_j\frac{(-1)^{j-1}}{j}\theta_y^jt^j\), and the series is dominated by \(\sum_j\theta^j/j\). It may therefore be integrated termwise against the finite measures. For a signed difference, \(|E_{\nu_2-\nu_1}\phi|\le E_{\nu_1+\nu_2}|\phi|\). Hence \(\sum_{j>p}|\beta_jt^j|\le\frac{1}{p+1}E_{\nu_1+\nu_2}\frac{\theta_Y^{p+1}}{1-\theta_Y}\le R_0\). The derivative terms are bounded by \(|j\beta_jt^{j-1}|\le E_{\nu_1+\nu_2}\theta_Y^j\), which gives \(R_1\). For the uniform parts, \(\int_a^{a+1}(w_0-y)^{-j}dy=\frac{A^{1-j}-B^{1-j}}{j-1}\) with \(A=w_0-a-1\) and \(B=A+1\). Moreover \(A^{1-j}-B^{1-j}=(B-A)\sum_{i=1}^{j-1}A^{-i}B^{-(j-i)}\). Multiplying by \(r^j\) gives the stated positive sum. \(\square\)

**Lemma 3 (series in \(1/w\)).** Fix \(\sigma\ge s\); the code takes \(\sigma=m+1\). For \(w>\sigma\) let \(x=\sigma/w\). Then \(f(w)=x^2\Phi(x)\) with \(\Phi(x)=\sum_{j\ge2}\frac{\tilde\mu_j}{j}x^{j-2}\) and \(\tilde\mu_j=\sigma^{-j}E_{\nu_1-\nu_2}Y^j\). Here \(\tilde\mu_0=\tilde\mu_1=0\) and \(\tilde\mu_2=-g/\sigma^2\). In terms of the central moments \(\kappa_i=E(X-\mu)^i\),
\[
E_{\nu_1-\nu_2}Y^j=\kappa_j+\sum_{i=1}^{j-1}\binom ji\mu^{j-i}\Big(\kappa_i-\frac1{i+1}\Big).
\]
For \(x\le\theta_F<1\), the tail after \(j\le p\) and its \(x\)-derivative are bounded by \(\frac{M^+x^{p-1}}{(p+1)(1-\theta_F)}\) and \(\frac{M^+x^{p-2}}{1-\theta_F}\), where \(M^+=E_{\nu_1+\nu_2}(Y/\sigma)^{p+1}\).

*Proof.* \(\lambda_w(y)=\sum_{j\ge1}(y/w)^j/j\) for \(0\le y<w\), integrated termwise. The low moments vanish or equal \(-g\) by Lemma 1. Expanding \(EX^j\) and \(\int_0^1(\mu+r)^j\,dr=\sum_i\binom ji\mu^{j-i}/(i+1)\) about \(\mu\) gives the moment formula. The \(i=0\) terms cancel, and the \(i=j\) term combines with \(\int_0^1r^j\,dr\). The tail bounds follow as in Lemma 2, using \(Y/\sigma\le1\). \(\square\)

The central form avoids the cancellation in raw moments of size \(\mu^j\). The leading coefficient \(-g/(2\sigma^2)\) is formed from the exact 128-bit integer \(n^2g=nS+S^2-nQ\).

**Lemma 4 (centred enclosure).** Let \(P_\star(v)=\sum_jc^\star_jv^j\) with \(|c^\star_j-c_j|\le e_j\), and let \(F=P_\star+R\) with \(|R|\le r_0\) and \(|R'|\le r_1\) on \([lo,hi]\subseteq[c-\rho,c+\rho]\). Put \(M_2=\sum_jj(j-1)(|c_j|+e_j)(|c|+\rho)^{j-2}\). On \([lo,hi]\), \(F\) lies within \(r_0+\sum_je_j|c|^j+\rho\,(|P'(c)|+\sum_jje_j|c|^{j-1})+\frac{\rho^2}{2}M_2\) of \(P(c)\), and \(F'\) lies within \(\sum_jje_j|c|^{j-1}+\rho M_2+r_1\) of \(P'(c)\). The proof is Taylor's theorem with Lagrange remainder for \(P_\star\) and the triangle inequality. The code adds Horner rounding to both radii.

## 2. The certificate

`binom_detail::taylor_certificate(values, counts, n, sum, hint, budget)` works in \(w=N+1\). [Implementation](../../../univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp)

1. **Far model.** Compute the series of Lemma 3 to degree 46 (\(j\le48\)) with \(\sigma=m+1\). Its domain is \(w\ge w_F=3(m+1)+1\), where \(x<1/3\). This takes one data pass. Fail if \(-g/(2\sigma^2)\) is not certified negative.
2. **Near grid.** Let \(S=m\) when \(\mu+1\le m\) and \(S=m+1\) when \(m<\mu+1\), so \(S\) is an integer with \(s\le S\). Start from \(a=m+1\) and repeat \(b=\min(w_F,\max(a+1,2a-S))\), \(a\gets b\), in 64-bit integers, until \(a\ge w_F=3m+4\). For \(S=m\) the distances \(a-m\) are \(1,2,4,\dots\). For \(S=m+1\), one unit step \([m+1,m+2]\) precedes distances \(a-S=1,2,4,\dots\). Since \(b-S\le2(a-S)\) and \(s\le S\), \(\theta\le(b-a)/(a+b-2S)\le1/3\) in Lemma 2. If \(b-a\le16\), evaluate the increment at every integer of \([a,b]\). Otherwise build a Taylor model at the interval midpoint. Its degree is the least \(p\ge2\) whose remainder \(R_0\) falls below the rounding error of the value at the midpoint, capped at 64.
3. **Pieces.** Classify the integers of each interval, and of \([w_F,\infty)\) with the far model, by recursive halving. On a piece, if Lemma 4 excludes zero from the value, record its sign for all its integers. If it excludes zero from the derivative, the model function is strictly monotone there, so \(f\) has at most one zero in the piece. Then evaluate the two end points. Equal signs give a run. Opposite signs give exactly one crossing, located by bisection over integers starting with the search's candidate (`hint`). Otherwise split: at the midpoint in \(w\) for near pieces, at the midpoint in \(x\) for far pieces, and \([a,\infty)\) into \([a,2a]\) and \([2a,\infty)\). A piece with at most two integers is evaluated directly.
4. **Point signs.** Near points use Lemma 1 directly. Far points use the far model at \(x=\sigma/w\). An enclosure containing zero fails the certificate.
5. **Conclusion.** The runs give the sign of \(\Delta(N)\) for every \(N\ge m\), and the code checks coverage, consistency and a negative final run. The integer local maxima are \(m\) if \(\Delta(m)<0\), and every \(N\) with \(\Delta(N-1)>0>\Delta(N)\). With more than one, compare heights with the current scan's rigorous enclosure of \(D(N)\), and require strict separation.

**Theorem 1 (soundness).** Suppose every enclosure computed in steps 1 to 5 contains the exact quantity it encloses. If the certificate reports success with size \(\hat N\), then \(\hat N\) is the unique maximizer of \(\ell\) over the integers \(N\ge m\).

*Proof.* Every run is correct. Value runs hold on the whole real piece. For a derivative piece, strict monotonicity of the model function in \(t\) or \(x\), both monotone in \(w\), leaves at most one zero of \(f\), because \(\operatorname{sign}f=\operatorname{sign}\Phi\). Equal nonzero end signs therefore exclude a zero. Opposite end signs give exactly one sign change at some \(\zeta\), and certified bisection signs at consecutive integers place \(\zeta\) between them. Point runs are direct. The runs cover every integer \(w\ge m+1\) with nonzero signs, so the sign of every \(\Delta(N)=nf(N+1)\) is known. On each maximal run \(\ell\) is monotone, and the last run is decreasing to infinity. Hence the maximum of \(\ell\) over the integers is attained, and only at \(m\) when \(\Delta(m)<0\), or at a size where an increasing run meets a decreasing one. Those are exactly the candidates, and strict separation of the enclosed heights leaves one. \(\square\)

The peak theorem is used only to bound cost. The returned claim is a singleton. Exact ties, an enclosure containing zero, or overlapping heights make the certificate decline. The current scan handles those cases.

**Floating-point standard.** As in the scan report, certified means: exact in real arithmetic, conditional on computed comparisons with stated rounding margins. The margins use IEEE basic operations and correctly rounded FMA, and no library logarithm, exponential or log-gamma enters a sign decision. Logarithms use the scan's `log_series` (\(2\operatorname{atanh}\) with 24 terms) through two branches. One is \(-\log(1-t)\) from \(t\in[-1,\frac12]\). The other is binary range reduction of \(q=1-t\) for any \(q>0\). The first has relative error at most \(128\epsilon\). The second has absolute error at most \(128\epsilon\) times the sum of the series part and \(|e|\log 2\), where \(e\) is the binary exponent. An input relative error \(\eta\) adds \(4\eta|t|\) or \(2\eta\), respectively. Here \(\epsilon\) is the extended type's machine epsilon floored at \(2^{-78}\), as in the scan. The allowances are as follows.

- \(\ell_2(D)\) for \(|D|\le\frac14\) uses \(y=D/(2-D)\), \(|y|\le\frac17\), and \(\ell_2=\frac{2y^2}{1+y}+2\sum_{i\ge1}\frac{y^{2i+1}}{2i+1}\) through \(i=12\). The omitted tail is below \(2^{-74}\) relative to the leading term. Each term is nonnegative or bounded by \(0.06\) of the leading term, and the allowance is \(96\epsilon\) of the absolute sum. For \(|D|>\frac14\) it is \(-\log q-D\), using the logarithm allowance and \(16\epsilon(|D|+|\ell_2|)\). \(D\) and \(q\) are formed from FMA numerators \(nx-S\), \(n(w-x)\) over \(nw-S\), with relative error at most \(3\epsilon\).
- \(\bar\varphi(A)\) for \(A\ge1\) uses \(z=1/(2A+1)\le\frac13\), \(\bar\varphi=z-(1-z)\sum_{i\ge1}\frac{z^{2i}}{2i+1}\) through \(i=24\), with allowance \(64\epsilon(z+\text{correction})\). For \(A<1\), \(1-A\log(1+1/A)\ge0.3\) uses the logarithm. The argument \(A=w-\mu-1\) is \((n(w-1)-S)/n\), with relative error at most \(2\epsilon\).
- The Jensen sum over the \(k\) atoms and its division by \(n\) use the accumulation factor \(a=8\epsilon(k+2)\), as in the scan's `profile_bound`. It is applied to both histogram sums: the error radius is \((1+a)\) times the computed error sum plus \(a\) times the absolute value sum. The final difference adds \(4\epsilon\) of the operand magnitudes.
- Near coefficients are \(\pm(P_j-Q_j)/j\), with \(P_j,Q_j\) sums of positive terms: atom powers \(\theta_x^j\), \((r/w_0)^j\), and the positive recursions \(T_{j}=\beta T_{j-1}+\alpha^{j-1}\beta\). The allowance \((5j+k+154)\epsilon\,(P_j+Q_j)/j\) covers \(2j\) rounding factors in the powers, \(4j\) in the recursion, \(k\) in the sums, and the \(146\epsilon\) of the \(j=1\) logarithms. \(R_0\) uses the computed \(P_{p+1}+Q_{p+1}\) inflated by the same factor and \(1/(1-\theta)\), with \(\theta\) rounded up.
- Far coefficients carry \((10j+k+16)\epsilon\) times the absolute version of the central-moment sum. That is at least twice the \(4j+k\) factors of the central powers plus \(3(j-i)\) for the powers of \(\mu/\sigma\). The binomials are exact, since \(\binom{48}{24}<2^{53}\). The tail mass \(M^+\) is bounded above by \(E(X/\sigma)^{49}+\frac{\sigma^{-49}}{50}+((\mu+1)/\sigma)^{49}\), inflated by \(512\epsilon\).
- Horner evaluation in Lemma 4 adds \(4(d+2)\epsilon\) times the absolute polynomials. The computed positive sums of coefficient radii, \(\sum_je_j|c|^j\) and \(\sum_jje_j|c|^{j-1}\), and the curvature bound \(M_2\) are raised by the factor \(1+4(d+2)\epsilon\), which bounds the rounding of a positive Horner sum of degree \(d\). The final radii are inflated by \(8\epsilon\) for the few operations that combine the terms, and \(2^{-1000}\) per term covers underflow in either type.

The certificate runs under the same guards as the scan: \(\hat N\) and \(S\) at most \(2^{53}-1\), \(n\le\) `INT_MAX`, an IEC 559 extended type, and \(n(4m+8)\) representable in 64 bits.

## 3. Cost

A *model build* reads the data to form one Taylor model. The point evaluation of Lemma 1 is one pass over the \(k\) atoms, \(O(k)\) operations. A near model of degree \(p\) makes \(p+2\) passes, one for the centre value and one per coefficient order including the remainder order, \(O(kp)\) in all. The far model makes one pass of \(O(kp)\) and \(O(p^2)\) further work converting central to raw moments. A *piece test* evaluates a model polynomial of degree at most 64, with no access to the data. Far point evaluations are polynomial evaluations too. The work ledger charges \(p+2\) units per near model, one per pass, 48 for the far model, and one per point, piece or height. Every charge is debited before the work it pays for, and a step that the remaining ledger cannot pay for is not run, so the recorded work never exceeds the budget. [Code](../../../univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp)

**Theorem 2 (model builds).** The near grid of step 2 builds at most \(\max(0,\lceil\log_2(2m+4)\rceil-5)\) Taylor models. Including the far model, the certificate makes at most \(\max(1,\lceil\log_2(2m+4)\rceil-4)\) model builds. The point-evaluated grid intervals take at most 53 point evaluations when \(S=m\) and 55 when \(S=m+1\). The grid is computed in exact integer arithmetic, so these bounds hold for the implementation without rounding assumptions, and they do not depend on \(n\), \(\hat N\) or the tail cutoff.

*Proof.* Without the cap at \(w_F=3m+4\), the grid intervals are \([S+2^i,S+2^{i+1}]\) for \(i\ge0\), of width \(2^i\), preceded by the unit step \([m+1,m+2]\) when \(S=m+1\). An interval is formed only if its left end is below \(w_F\), so \(2^i<3m+4-S\le2m+4\). The cap only shortens the last interval, so an interval is modelled only if \(2^i>16\). The modelled indices therefore satisfy \(5\le i<\log_2(2m+4)\), and there are at most \(\max(0,\lceil\log_2(2m+4)\rceil-5)\) of them. The point intervals with \(i\le4\) take at most \(\sum_{i\le4}(2^i+1)=36\) evaluations, counting shared ends twice. The unit step adds 2, and a capped last interval with \(i\ge5\) that is not modelled adds at most 17. \(\square\)

**Proposition 3 (polynomial phase, exact arithmetic).** Consider a near grid interval with exact model coefficients \(\beta_j\), and pieces obtained by halving in \(t\). Let \(F(t)=f(w_0+rt)\), \(\eta=\min_{|t|\le1}\max(|F(t)|,|F'(t)|)\), \(B=\sum_{j\ge1}j^2|\beta_j|\), \(\kappa=B/\eta\) and \(\rho_*=\eta/(4B)\). Suppose \(\eta>0\), which means \(f\) has no multiple zero on the interval. Suppose also \(R_0\le\eta/8\) and \(R_1\le\eta/4\). Then every piece of \(t\)-radius at most \(\rho_*\) passes a test, and the interval needs fewer than \(16\kappa\) piece tests when \(4\kappa>1\) and one test otherwise. Since \(R_0\le2\cdot3^{-p}/(p+1)\) and \(R_1\le2\cdot3^{-p}\), both hypotheses hold once \(3^{-p}\le\eta/8\).

*Proof.* A piece with centre \(c\) and radius \(\rho\) lies in \([-1,1]\), so \(|c|+\rho\le1\), \(M_2\le B\) and \(|P'(c)|\le B\). Take \(\rho\le\rho_*\). If \(|F(c)|\ge\eta\), then \(|P(c)|\ge\frac78\eta\), while the value radius is at most \(R_0+\rho B+\rho^2B/2\le\frac18\eta+\frac32\rho_*B=\frac12\eta\). Otherwise \(|F'(c)|\ge\eta\), so \(|P'(c)|\ge\frac34\eta\), while the slope radius is at most \(\rho B+R_1\le\frac12\eta\). Either way the piece passes. Halving from radius one, every piece at depth \(L=\max(0,\lceil\log_2(4\kappa)\rceil)\) has radius \(2^{-L}\le\rho_*\), so no piece below depth \(L\) is tested. The tests form a binary tree of depth at most \(L\), hence at most \(2^{L+1}-1\) tests. If \(4\kappa>1\), then \(2^L<8\kappa\) and \(2^{L+1}-1<16\kappa\). Otherwise \(L=0\) and the root test passes, which also covers \(B=0\). The remainder bounds follow from Lemma 2 with \(\theta\le\frac13\) and total mass 4. \(\square\)

This argument does not use the peak theorem. It needs the remainder hypotheses, which the implemented degree rule does not guarantee: the degree is chosen by the rounding error of the centre value and capped at 64. So the implementation can decline even when every zero is simple.

The code halves at integer midpoints in \(w\) and evaluates pieces of width at most one directly. That changes only the constants.

The far model behaves the same way in \(x\). The unbounded piece \([a,\infty)\) adds one doubling per factor two between \(w_F\) and the point beyond which the value test passes on \([w,\infty)\). That point is where \(g/(2\sigma^2)\) exceeds the variation of \(\Phi\) on \([0,\sigma/w]\), roughly the signed-tail cutoff. The crossing bisection costs \(\log_2\) of the piece width, but with a correct hint it costs two points.

**Cost in summary.** Let \(P_{\rm near}\) and \(P_{\rm far}\) count the near and far piece tests and \(r\) the near crossings. A near piece whose derivative test passes takes two endpoint evaluations of \(O(k)\), and a crossing takes \(O(\log m)\) bisection points without a correct hint, or two with one. Far points are polynomial evaluations. Up to eight candidate heights cost \(O(k)\) each. The certificate therefore costs
\[
O\big(kp\log m+p^2\;+\;p\,(P_{\rm near}+P_{\rm far}+\text{far points})\;+\;k\,(1+P_{\rm near}+r\log m)\big).
\]
Under the hypotheses of Proposition 3 on each near interval, \(P_{\rm near}=O(\kappa\log m)\). \(P_{\rm far}\) includes one doubling of the unbounded piece per factor two between \(w_F\) and the point where the far value test passes, so it grows with the logarithm of the tail reach. An \(O(\log m)\) bound on all point evaluations would need a bound on subdivision, which Proposition 3 gives only under its condition-number hypothesis. The supported claim is logarithmically many model builds in \(m\), plus condition-dependent classification and logarithmic tail reach. Total work is not independent of \(\hat N\). In the review's flat panel with \(m=2\), the native far piece count rose from 55 to 59 as \(\hat N\) rose from about \(9.0\times10^8\) to \(4.3\times10^9\), with one model throughout. [Review](2026-11-30-binom-fastcert-review-report.md#work-bounds-and-oracle-lower-bounds) The current scan used about \(5\hat N\) evaluations of \(O(k)\) each on the cost samples (Section 5).

**Observed.** Over all 26 benchmark and 2,226 stress fits, the native build used at most 20 models, 61 pieces and 94 points. The 94 points occur only where the search's hint was wrong. With the wired fitter's certified size as the hint, the rerun after review used at most 20 models, 61 pieces and 61 points in both builds. [Rerun](2026-11-29-binom-fastcert-data/bench-wired-native.txt) On the 12 audit samples the selected near degrees ranged from 9 to 46 in the native build and from 7 to 39 in the double-only build, before and after review. [Benchmark output](2026-11-29-binom-fastcert-data/bench-native.txt) · [Stress output](2026-11-29-binom-fastcert-data/stress-native.txt)

**Precision limits (observed).** The certificate declines when the cancellation in Lemma 1 or the integer resolution near a far crossing exceeds the margins. One zero and \(h\) copies of \(h\) has \(g\approx1\) and \(\hat N\approx h^2/3\). The native build certifies \(h=10^7\) and \(h=3\times10^7\) (\(\hat N=3.0\times10^{14}\)) and declines at \(h=10^8\). The double-only build certifies \(h=10^6\) and declines at \(h=10^7\). Counts near \(2^{31}\) certify in both builds when \(g\) is not small. An overdispersed input is refused at step 1. [Limit probes](2026-11-29-binom-fastcert-data/limits-native.txt) · [Double-only](2026-11-29-binom-fastcert-data/limits-double.txt)

## 4. Lower bounds

**Proposition 4 (monotone oracle model).** An instance is a pair of nonincreasing functions \(G,L\) on the integers \(N\ge m\). An algorithm queries \((G(N),L(N))\) at sizes of its choice and must output a size \(N^\star\) that is the unique maximizer of \(D=G-L\) for every instance consistent with its answers. Then it must query every \(N>m\), \(N\ne N^\star\), with
\[
D(N^\star)-D(N)<[G(N-1)-G(N)]+[L(N)-L(N+1)] .
\]

*Proof.* Suppose \(N^\star\) is not queried. Lower \(G(N^\star)\) to \(G(N^\star+1)\) and keep everything else. Both functions stay nonincreasing, and every queried value is unchanged. Since \(L\) is nonincreasing, \(D'(N^\star)=G(N^\star+1)-L(N^\star)\le D(N^\star+1)\), so \(N^\star\) is no longer the unique maximizer. This covers \(N^\star=m\) too. Now suppose \(N>m\), \(N\ne N^\star\), satisfies the inequality but is not queried. Change only the pair at \(N\): \(G'(N)=G(N-1)\) and \(L'(N)=L(N+1)\). Monotonicity persists, because \(G(N-1)\ge G(N+1)\) and \(L(N-1)\ge L(N+1)\), and no queried value changes. By hypothesis \(D'(N)=G(N-1)-L(N+1)>D(N^\star)=D'(N^\star)\), so the output is wrong for \((G',L')\). \(\square\)

The current scan's block bound \(G(a)-L(b)\) is exactly this model, so the scan cannot beat the forced set. **Observed:** on the cost samples the forced set has 1.7 to 2.6 \(\hat N\) sizes (table in Section 5). That matches the coordinator's finding that every size up to about \(2\hat N\) ends in a width-one block. Heuristically, the forced condition compares the curvature of \(D\), of order \(ng/N^3\), with the slopes of \(G\) and \(L\), of order \(n\mu^2/N^2\). [Forced-set counts](2026-11-29-binom-fastcert-data/dc-bound.txt)

**Proposition 5 (point queries with the three-zero theorem).** Suppose the algorithm knows only that \(\Delta\) has at most three sign changes and is negative from an explicit \(T\) on. Suppose the true sign pattern is \(+\cdots+-\cdots-\) with crossing at \(N^\star\). If it may query values \(\ell(N)\), it must query every integer \(N\in[m,T)\) other than \(N^\star-1,N^\star,N^\star+1\). If it may query only signs of \(\Delta\), it must query \(\Delta(N-1)\) or \(\Delta(N)\) for each such \(N\), hence at least half of them.

*Proof.* Raise \(\ell\) at one such size \(N\) above \(\ell(N^\star)\). That changes only \(\Delta(N-1)\) and \(\Delta(N)\), and no queried value or sign. It inserts a \(-+-\) block into the decreasing run, or a \(+-+\) block into the increasing run, or flips the first sign when \(N=m\). That adds at most two sign changes, for at most three in total, and keeps the tail negative. It also makes \(N\) the maximizer. \(\square\)

So structure used only through point queries, even with the peak theorem, forces linear cost. What breaks the barrier is quantitative analytic structure: the Stieltjes form with its geometrically convergent expansions. The trivial lower bound in any model that reads the input and writes \(\hat N\) in binary is \(\Omega(k+\log\hat N)\). Every count can move the maximizer, and the output has \(\log_2\hat N\) bits. The certificate exceeds this by the factor \(p\log m\) in its data passes.

## 5. Benchmarks

Workstation, GCC 15.2 at `-O2`, one thread. Times are means over repeated runs for the new certificate and single runs for the old scan, on a shared machine, so they are indicative. Both certificates start from the current fitter's candidate. The old scan was given 400,000 evaluations. The samples are the coordinator's near-binomial quantile samples (\(n=200\), true size up to \(10^7\)), the scan report's stress samples and the peak witnesses. The forced column is Proposition 4's set, computed in quad precision. It was computed only for the samples of size at most 20,000, because it is slow to compute. Every certified size agrees between the native and double-only builds. The double-only units are in the output file. The table is the original run, before review. In the rerun after review the certified sizes are unchanged in both builds, every near model costs one more unit, and the wired fitter returns the certified size, so the "current fit" column no longer describes `binom_mle` ([Changes after review](#11-changes-after-review)).

| Sample | k | m | current fit, native / double-only (certified?) | certified size | models | pieces | points | units | time | old scan evaluations | old time | forced in monotone model |
|---|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| q50 p0.5 | 21 | 35 | 50 (yes) / 50 (yes) | 50 | 2 | 2 | 47 | 131 | 0.00032 s | 255 | 0.00068 s | 87 |
| q50 p0.2 | 16 | 19 | 50 (yes) / 50 (yes) | 50 | 1 | 1 | 47 | 96 | 0.00021 s | 329 | 0.0012 s | 119 |
| q200 p0.5 | 37 | 120 | 200 (yes) / 200 (yes) | 200 | 4 | 14 | 41 | 203 | 0.00046 s | 1,077 | 0.0034 s | 374 |
| q200 p0.2 | 30 | 57 | 199 (yes) / 199 (yes) | 199 | 3 | 11 | 40 | 162 | 0.00033 s | 1,365 | 0.0033 s | 501 |
| q1000 p0.5 | 71 | 544 | 988 (yes) / 988 (yes) | 988 | 7 | 27 | 40 | 296 | 0.0009 s | 5,391 | 0.031 s | 1,896 |
| q1000 p0.2 | 60 | 236 | 979 (yes) / 979 (yes) | 979 | 5 | 17 | 40 | 234 | 0.00067 s | 6,875 | 0.032 s | 2,513 |
| q5000 p0.5 | 131 | 2,599 | 4,968 (no) / 4,968 (no) | 4,968 | 9 | 31 | 40 | 374 | 0.0017 s | 27,139 | 0.3 s | 9,686 |
| q5000 p0.2 | 111 | 1,080 | 4,884 (no) / 4,884 (no) | 4,884 | 8 | 24 | 40 | 322 | 0.0013 s | 34,333 | 0.29 s | 12,614 |
| q20000 p0.5 | 195 | 10,198 | 19,889 (no) / 19,889 (no) | 19,889 | 11 | 33 | 40 | 442 | 0.0026 s | 108,885 | 1.7 s | 38,829 |
| q20000 p0.2 | 175 | 4,159 | 19,452 (no) / 19,452 (no) | 19,452 | 10 | 28 | 40 | 390 | 0.0022 s | 136,757 | 1.8 s | 50,226 |
| q100000 p0.5 | 200 | 50,444 | 99,349 (no) / 99,349 (no) | 99,349 | 13 | 37 | 40 | 524 | 0.0028 s | 400,000 (incomplete) | 6.3 s | - |
| q100000 p0.2 | 200 | 20,356 | 97,267 (no) / 97,267 (no) | 97,267 | 12 | 30 | 40 | 471 | 0.0026 s | 399,984 (incomplete) | 6.1 s | - |
| q1000000 p0.5 | 200 | 501,404 | 993,630 (no) / 993,630 (no) | 993,630 | 16 | 52 | 42 | 658 | 0.0031 s | 399,597 (incomplete) | 6.3 s | - |
| q1000000 p0.2 | 200 | 201,124 | 974,851 (no) / 974,851 (no) | 974,851 | 15 | 41 | 40 | 594 | 0.0028 s | 399,246 (incomplete) | 6.3 s | - |
| q10000000 p0.5 | 200 | 5,004,438 | 9,936,414 (no) / 9,936,414 (no) | 9,936,414 | 20 | 54 | 40 | 790 | 0.0033 s | 388,558 (incomplete) | 6.4 s | - |
| q10000000 p0.2 | 200 | 2,003,551 | 9,749,925 (no) / 9,749,924 (no) | 9,749,925 | 18 | 48 | 40 | 718 | 0.003 s | 376,684 (incomplete) | 5.9 s | - |
| one 0, 177 × 100 | 2 | 100 | 103 (yes) / 103 (yes) | 103 | 4 | 4 | 38 | 193 | 4.6e-05 s | 497 | 0.00018 s | 158 |
| one 0, 178 × 100 | 2 | 100 | 100 (yes) / 100 (yes) | 100 | 4 | 4 | 38 | 193 | 4.6e-05 s | 484 | 0.00017 s | 154 |
| one 0, 3766 × 1999, 150 × 2000 | 3 | 2,000 | 2,003 (yes) / 2,003 (yes) | 2,003 | 8 | 8 | 36 | 366 | 6.7e-05 s | 7,687 | 0.0033 s | 2,354 |
| (2, 6, 6) | 2 | 6 | 13 (yes) / 13 (yes) | 13 | 1 | 1 | 19 | 68 | 2.5e-05 s | 101 | 4.3e-05 s | 35 |
| one 0, 20 × 20 | 2 | 20 | 136 (yes) / 136 (yes) | 136 | 1 | 5 | 57 | 110 | 5.3e-05 s | 1,589 | 0.00032 s | 563 |
| one 0, 100 × 100 | 2 | 100 | 3,350 (no) / 3,350 (no) | 3,350 | 4 | 18 | 45 | 211 | 5.6e-05 s | 40,715 | 0.0051 s | 14,725 |
| one 0, 1000 × 1000 | 2 | 1,000 | 333,500 (no) / 333,500 (no) | 333,500 | 7 | 31 | 48 | 355 | 7.2e-05 s | 399,896 (incomplete) | 0.044 s | - |
| one 0, 5000 × 5000 | 2 | 5,000 | 8,334,166 (no) / 8,333,985 (no) | 8,334,166 | 10 | 40 | 51 | 469 | 8.5e-05 s | 388,795 (incomplete) | 0.044 s | - |
| one 0, 10⁶ × 10⁶ | 2 | 1,000,000 | 335,953,181,706 (no) / 53,732,541,281 (no) | 333,333,500,000 | 17 | 61 | 94 | 865 | 0.00015 s | 1 (incomplete) | 7.4e-07 s | - |
| {10⁶, 10⁶+1, 10⁶+3, 10⁶+8, 10⁶+11} | 5 | 1,000,011 | 1,000,023 (no) / 1,000,023 (no) | 1,000,023 | 17 | 21 | 36 | 781 | 0.00014 s | 400,000 (incomplete) | 0.3 s | - |

The current fitter's flags are at its default budget (`maxit=100`, 12,800 units). At that budget it already leaves the \(n=200\) quantile samples from true size 5,000 upward uncertified. In two rows the uncertified current fit is wrong: one 0 and 5000 × 5000 in the double-only build, and q10000000 p0.2 in the double-only build, which is one size short. For one 0 and \(10^6\times10^6\), both builds' search candidates are wrong.

**Independent confirmation.** For 27 of the 30 distinct fits (the 26 benchmark samples and the four closed limit probes), `verify_large.py` proves uniqueness without the new code. It applies the theory report's exact one-zero gates, or its rule for \(m\le\mu+1\) with a positive endpoint increment. It then checks the signs of \(\Delta(\hat N-1)\) and \(\Delta(\hat N)\), or of \(\Delta(m)\) for an endpoint fit, with 80-digit log-gamma. The three witnesses are not covered by that argument. They are covered by the exhaustive quad-precision reference described below, which returns 103, 100 and 2,003 up to cutoffs 15,088, 14,981 and 5,438,948, and, for the two-interior witness, by the theory report's interval certificate. [Witness reference](2026-11-29-binom-fastcert-data/witness-truth.txt) **Certified numerically** (80-digit comparison, not interval arithmetic). [Script](2026-11-29-binom-fastcert-data/verify_large.py) · [Results](2026-11-29-binom-fastcert-data/verify-large.json)

**Stress test (observed).** The test used 2,179 seeded samples and 47 near-degenerate ones, 2,226 in all:

- 1,359 binomial draws with \(n\) from 2 to 100 and true size from 3 to 300;
- 400 two-valued samples with \(d\in(0.5,0.56)\);
- 180 three-valued samples near the two-interior shape;
- 240 samples with \(m<\mu+1\);
- 47 two-valued samples with the smallest increments or peak gaps found among about \(5\times10^5\) candidates, smallest relative increment \(2.4\times10^{-10}\).

An independent exhaustive reference in `__float128` evaluated every increment from \(m\) to the signed-tail cutoff, with smallest relative increment \(1.2\times10^{-10}\). The certificate completed on all 2,226 samples in both builds and agreed with the reference on every one. 89 of them had two candidate peaks. The current pipeline left 19 (native) and 26 (double-only) uncertified and certified none wrongly. [Cases](2026-11-29-binom-fastcert-data/stress-cases.txt) · [Reference](2026-11-29-binom-fastcert-data/truth_quad.cpp)

**Bound audit (observed).** On 12 samples, `audit.py` compared at 60 digits every point value, near model value coefficient \(c_0\), selected Taylor coefficients, far coefficients, model value and slope at four values of \(t\), and far point enclosures. The worst ratio of actual error to claimed bound, native and double-only, was:

| Quantity | Native | Double-only |
|---|---:|---:|
| point value | 0.011 | 0.011 |
| near model value at centre | 0.023 | 0.0095 |
| near Taylor coefficient | 0.027 | 0.030 |
| near model value, remainder included | 0.39 | 0.46 |
| near model slope, remainder included | 0.997 | 0.997 |
| far coefficient | 0.050 | 0.055 |
| far point enclosure | 0.0039 | 0.0091 |

The slope ratio near 1 is expected. At \(t=-1\) every tail term of the derivative series has the sign of the top atoms, and \(1/(1-\theta_Y)\) is nearly \(1/(1-\theta)\) there, so \(R_1\) is close to attained. It is still a proved bound. [Audit](2026-11-29-binom-fastcert-data/audit.py) · [Native summary](2026-11-29-binom-fastcert-data/audit-native-summary.txt) · [Double-only summary](2026-11-29-binom-fastcert-data/audit-double-summary.txt)

**Exact-arithmetic prototype (observed).** `prototype.py` implements the same algorithm in 60-digit mpmath without rounding margins. It agreed on every shared case and matched exhaustive exact comparison where that was feasible. Its "five counts from 1e6" row is the consecutive sample \(10^6,\dots,10^6+4\), not the scan report's sample. [Output](2026-11-29-binom-fastcert-data/prototype-output.txt)

### Reproduce

~~~sh
W=$PWD; export TMPDIR=$W/build/tmp; mkdir -p $TMPDIR build/scratch
D=dev/research/evaluations/2026-11-29-binom-fastcert-data
BH=$(Rscript -e 'cat(system.file("include", package="BH"))')
for v in "" "-DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS"; do s=${v:+_d}
  for t in bench stress audit limits; do
    /tmp/umvl-cpu/run g++ -std=c++17 -O2 $v -IunivariateML-cpp/include -I$BH $D/$t.cpp -o build/scratch/$t$s; done; done
for t in truth_quad dc_bound hard_scan; do
  /tmp/umvl-cpu/run g++ -std=gnu++17 -O2 $D/$t.cpp -o build/scratch/$t -lquadmath; done
python3 -B $D/bench_cases.py; python3 -B $D/stress_cases.py
/tmp/umvl-cpu/run nice -n 10 build/scratch/bench 400000 < $D/bench-cases.txt > $D/bench-native.txt
/tmp/umvl-cpu/run nice -n 10 build/scratch/bench_d 400000 < $D/bench-cases.txt > $D/bench-double.txt
python3 -B $D/bench_table.py
cat $D/stress-cases.txt $D/hard-cases.txt | build/scratch/stress > $D/stress-native.txt
cat $D/stress-cases.txt $D/hard-cases.txt | build/scratch/stress_d > $D/stress-double.txt
cat $D/stress-cases.txt $D/hard-cases.txt | /tmp/umvl-cpu/run nice -n 10 build/scratch/truth_quad > $D/stress-truth.txt  # about 10 minutes
build/scratch/audit < $D/audit-cases.txt > build/scratch/audit-native.txt
python3 -B $D/audit.py build/scratch/audit-native.txt $D/audit-cases.txt
/tmp/umvl-cpu/run nice -n 10 python3 -B $D/verify_large.py
python3 -B $D/gate_rates.py; python3 -B $D/offset.py
/tmp/umvl-cpu/run nice -n 10 python3 -B $D/prototype_run.py
~~~

After review (TASK-599), `bash dev/research/evaluations/2026-11-29-binom-fastcert-data/wired_check.sh` from the worktree root reruns the benchmark, stress, limit and audit programs on the wired fitter in both builds, writing the `*-wired-*` files and `wired-compare.txt`. It also reruns the review's reproducer and its reference comparison for the certificate and for `binom_mle`, summarized in `panels-wired.json`. The audit program follows the integer grid.

The forced-set input is each benchmark line with the certified size appended, piped to `build/scratch/dc_bound`. The near-degenerate selection is `build/scratch/hard_scan`, about 15 minutes, whose first six columns are `hard-cases.txt`.

## 6. Where the interior peak sits

For two-valued samples \(a<b\) with lower-level fraction \(\pi\), \(h=b-a\) and \(d=\pi h\), the theory report gives the per-observation increment at \(N=b+y\) as \(I_y(b)=A_d(u)-\pi\log(1+h/u)+B(b+u)\), with \(u=y+1\). Here \(A_d(u)=\int_0^1\log(1+\frac{d-r}{u})dr\) and \(B(t)=\int_0^1-\log(1-r/t)dr\). [Theory report, Section 3](2026-11-29-binom-peaks-theory-report.md#3-two-valued-samples)

**Theorem 6.** Let \(\beta\in[1,\infty]\) and \(d\in(\frac12,1)\), and put
\[
\Phi_{d,\beta}(c)=\frac{d-\frac12}{c}-d\log\Big(1+\frac1c\Big)+\frac{1}{2(\beta+c)}\qquad(c>0),
\]
with the last term absent for \(\beta=\infty\). Then \(\Phi_{d,\beta}\) has exactly one zero \(c^*(d,\beta)\), positive before and negative after. Take two-valued samples with \(h\to\infty\), \(d\to d_*\in(\frac12,1)\) and \(b/h\to\beta_*\in[1,\infty]\), and let \(N_{\rm int}\) be the size where the increments fall from positive to negative. Then \((N_{\rm int}-b)/h\to c^*(d_*,\beta_*)\). For \(d_*\in(\frac12,d_0)\), \(N_{\rm int}\) is the interior strict peak, which the theory report shows eventually wins. For \(d_*\in(d_0,1)\) it is the unique maximizer. In both cases \(\hat N/h\to\beta_*+c^*\). Ties at an adjacent pair, which the theory report allows, do not change the limit.

*Proof.* Uniqueness: put \(\psi(\tau)=\Phi(1/\tau)=(d-\frac12)\tau-d\log(1+\tau)+\frac{\tau}{2(\beta\tau+1)}\). Then \(\psi(0)=\psi'(0)=0\) and \(\psi''(\tau)=\frac{d}{(1+\tau)^2}-\frac{\beta}{(\beta\tau+1)^3}\). The sign of \(\psi''\) is that of the cubic \(d\beta^3\tau^3+\beta(3d\beta-1)\tau^2+\beta(3d-2)\tau+(d-\beta)\), whose coefficients have signs \(+,+,\pm,-\) because \(3d\beta>1\) and \(d<1\le\beta\). By Descartes' rule it has exactly one positive root. So \(\psi\) is concave and then convex, starts at zero with zero slope and negative curvature, and grows like \((d-\frac12)\tau\). It therefore has exactly one positive zero, and that zero is a strict crossing. For \(\beta=\infty\), \(\psi''>0\) and \(\psi'(0)=-\frac12\) give the same conclusion.

Asymptotics: fix \(0<c_1<c_2\) and \(y=ch\) with \(c\in[c_1,c_2]\). From \(|\log(1+z)-z|\le z^2\) for \(|z|\le\frac12\), \(|A_d(u)-\frac{d-1/2}{u}|\le u^{-2}\), so \(hA_d(u)=\frac{d-1/2}{c}+O(1/h)\). Also \(h\pi\log(1+h/u)=d\log(1+\frac1c)+O(1/h)\). From \(B(t)=\sum_{j\ge1}\frac{1}{j(j+1)t^j}\), \(|B(t)-\frac1{2t}|\le\frac{1}{6t(t-1)}\), so \(hB(b+u)=\frac{1}{2(b/h+c)}+O(1/h)\). All error terms are uniform in \(c\in[c_1,c_2]\) and in \(d\) near \(d_*\). Hence \(hI_{ch}(b)\to\Phi_{d_*,\beta_*}(c)\) uniformly.

Location: given \(\varepsilon>0\), eventually \(I>0\) at \(y_-=\lfloor(c^*-\varepsilon)h\rfloor\) and \(I<0\) at \(y_+=\lceil(c^*+\varepsilon)h\rceil\). Since \(b-\mu=d<1\), \(m<\mu+1\), and the theory report bounds the zeros of \(\Delta\) by two. For \(d_*<d_0\), \(I_0<0\) and some fixed \(I_{y_1}>0\) eventually, by the theory report. That accounts for one zero below \(y_1\), and the sign change between \(y_-\) and \(y_+\) is the second. For \(d_*>d_0\), \(I_0>0\) and the negative tail leave an odd number of zeros, at most two, so exactly one. In both cases there are no other zeros, and the falling crossing lies in \((y_-,y_+]\). \(\square\)

**Observed.** \(c^*(d,1)\) is 0.0044, 0.0107, 0.0183 and 0.0271 at \(d=0.51,0.52,0.53,0.54\), and 0.103, 0.343, 0.871 and 2.52 at \(d=0.6,0.7,0.8,0.9\). The coordinator's one-zero, \(k\)-copies scan has \(\beta=1\):

| \(h\) | \(d\) | observed offset | \(c^*h\) | ratio |
|---:|---:|---:|---:|---:|
| 1,000 | 0.5400 | 25 | 27.06 | 0.924 |
| 3,000 | 0.5400 | 79 | 81.17 | 0.973 |
| 10,000 | 0.5100 | 37 | 44.00 | 0.841 |
| 10,000 | 0.5200 | 103 | 106.86 | 0.964 |
| 10,000 | 0.5300 | 180 | 183.03 | 0.983 |
| 10,000 | 0.5400 | 269 | 270.85 | 0.993 |
| 30,000 | 0.5100 | 126 | 132.00 | 0.955 |
| 30,000 | 0.5200 | 317 | 320.78 | 0.988 |
| 30,000 | 0.5300 | 547 | 549.09 | 0.996 |
| 30,000 | 0.5400 | 811 | 812.83 | 0.998 |

The deficit \(c^*h-\text{offset}\) is 1.8 to 7 at \(h=10^4\) and \(3\times10^4\). That is consistent with an \(O(1)\) correction that grows as \(d\downarrow\frac12\). The theorem identifies the coordinator's \(c(d)\) as \(c^*(d,1)\). [Script and full comparison](2026-11-29-binom-fastcert-data/offset-output.txt)

## 7. The one-zero gates as a fast path

The theory report's exact gates certify at most one zero of \(\Delta\): an integer mean, failure of the ceiling count test, or the upper-excess test. The rule for \(m\le\mu+1\) with \(\Delta(m)>0\) certifies a single simple zero. When either applies, two certified increments at the search's crossing, or one at the endpoint, complete the certificate in \(O(k)\) beyond the search. **Observed** rates, from `gate_rates.py`:

| Family | samples | certified by a gate |
|---|---:|---:|
| binomial draws | 1,359 | 1,340 |
| benchmark | 26 | 23 |
| three-valued, near the two-interior shape | 180 | 134 |
| \(m<\mu+1\) | 240 | 229 |
| two-valued, \(d\in(0.5,0.56)\) | 400 | 55 |
| near-degenerate two-valued | 47 | 28 |

The gates cover typical data but not the bimodal region, where the Taylor certificate is needed. They are not implemented in C++. [Rates](2026-11-29-binom-fastcert-data/gate-rates.txt)

## 8. Implementation, tests and wiring

**In `binom/mle.hpp`.**

- `profile_bound` is the scan's height enclosure, moved out of `scan_profile` with identical arithmetic so that both certificates can use it.
- New in `binom_detail`: `minus_log`, `jensen_term`, `log_gap`, `point_increment`, `enclose_model`, `near_model`, `far_model`, `far_enclosure`, `TaylorScan` and `taylor_certificate`.
- Header only, standard library only, no exceptions, no `using`, no raw pointers. The `__int128` block carries `__extension__`, so `-Wpedantic` adds no warning.

**Wiring (TASK-599).** `binom_mle` runs `taylor_certificate` first on the search's candidate, with ledger `certificate_budget(iterlim)`. On success it returns the certified size as a singleton. On a decline it runs `scan_profile` on the same candidate with its own, unchanged ledger of the same size. The scan's outcomes are as before: a completed scan certifies the size or the tie set, an incomplete scan that kept the candidate returns it flagged uncertified, and an incomplete scan that found a strictly higher size reports non-convergence, because the candidate is refuted. The full-window truncated fitter and the zero-inflated fitter with zero inflation held or without zeros copy `certified`, `unique`, `singleton_proved` and the maximizer set from `binom_mle`, so they carry the new certificate unchanged. [Scan outcomes](2026-11-29-binom-scan-report.md)

**Tests in `binom/test.cpp`.** Three existing cases asserted the limitation that the wiring removes. Jonas approved replacing them on 30 November 2026, following the review's replacement text. [Review, wiring](2026-11-30-binom-fastcert-review-report.md#wiring-and-final-checks)

- "a starved certificate retains the bisection estimate". Old: one zero and twenty 20s at `iterlim=11` returns size 136 uncertified, without a singleton proof, with the default fit's size, probability and log-likelihood, and the default fit certified. New: one zero and 178 copies of 100 at `iterlim=1` returns size 100 uncertified, with unknown uniqueness and no singleton proof, and the same size, probability and log-likelihood as the default fit, which is certified with a singleton proof. The old fixture now asserts size 136, certified, with a singleton proof, at `iterlim=11`.
- "large joint sizes retain a flagged search candidate". Old: one zero and 5000 copies of 5000 returns a size above \(10^6\), uncertified, without a singleton proof. New: `Ok`, size exactly 8,334,166, probability \((5000^2/5001)/8334166\), certified, uniqueness known, unique, singleton proved.
- "full truncation and held zero inflation inherit the joint certificate". Old starved call: one zero and twenty 20s at `iterlim=11`, size 136, uncertified. New starved call: one zero and 178 copies of 100 at `iterlim=1`, size 100, uncertified in the base fit and both delegates. The certified size-103 case is unchanged, and the size-136 fixture is added as certified at `iterlim=11` in the base fit and both delegates.

The first round of appended cases (large fits through `taylor_certificate` with a poor hint, the witnesses with height comparisons and starved ledgers, agreement on ordinary fixtures) is unchanged. New appended cases:

- the review's enclosure reproducer through `enclose_model`;
- the review's 28-model histogram and six other histograms against the bound of Theorem 2;
- every ledger from 0 to 260 on one zero and 177 copies of 100: recorded work never exceeds the ledger, and any success is size 103;
- agreement of `taylor_certificate` with `scan_profile` on the golden and ordinary fixtures, since the existing agreement case now compares the Taylor certificate with itself through `binom_mle`;
- one zero and \(10^6\) copies of \(10^6\) through `binom_mle`: size 333,333,500,000, certified and unique in both builds.

**Check (TASK-599).** A binom-only doctest build passed 58 of 58 cases in both precision modes (10,460 assertions native, 10,478 double-only). `just test-changed --no-long-double` then ran once through `run4` from the worktree. The edit to `dev/validation/singleton-proof-sites.csv` is a shared input, so it selected all 86 families, including binom with its truncated and zero-inflated delegates. Native C++ passed 136 of 136 targets and double-only C++ 181 of 181. R testthat had 38,424 passes, 0 failures, 0 warnings and 157 skips, and the JS tests passed 601 of 601. No golden or stored fit snapshot changed. The first-round check before review is in the git history of this report.

## 9. Relation to the coordinator's ideas

- *Candidates among \(m\) and the floors and ceilings of continuous maxima.* The certificate isolates the falling zeros of the forward difference \(f\) on the integers directly. That avoids a separate integer rounding step and gives at most the same candidates.
- *Subtracting leading \(1/N\) terms.* Lemma 3 does this to all orders with exact moments, and Lemma 1 removes the leading cancellation at every size.
- *Taylor models in \(u=1/N\).* These are Lemma 3 beyond \(3(m+1)\). Near the support, \(w\)-expansions on a geometric grid replace them, because the radius of convergence in \(1/w\) shrinks to zero there.
- *Bounds on increments rather than heights.* The certificate works on increments throughout. Heights enter only to compare up to eight candidates.
- *Interval Newton or Krawczyk on the score.* These are not needed. The derivative enclosure followed by certified end signs does the same job, excluding or isolating a single zero, and stops at integer resolution.

## 10. Open items

- **Open. Optimality in \(m\).** The \(\lceil\log_2(2m+4)\rceil-4\) model builds come from covering \([m+1,3m+4]\) with intervals of ratio two, needed for convergence near the singularity at \(s\). Possible ways to remove the \(\log m\) factor include a single expansion in a conformal variable that maps the slit plane minus the support onto a disc, Padé or Stieltjes continued fractions with certified error, or the observation that most near intervals are certified by their value alone. No lower bound above \(\Omega(k+\log\hat N)\) is known in a model that allows analytic structure.
- **Open. Piece count in floating point.** Proposition 3 is for exact arithmetic. With rounding, the condition becomes \(\eta\) larger than the coefficient errors, about \(\epsilon\,w^2/g\) relative near the support. The measured declines in Section 3 are where this fails. A cancellation-free version of the near coefficients would extend the native range past \(3\times10^{14}\). The coefficients would need the centred form of Lemma 3 at \(u_0\ne0\), whose uniform-law parts have no cancellation-free closed form found here.
- **Open. Exact ties.** The certificate declines on an increment enclosure containing zero and on overlapping candidate heights. Whether nonconstant joint co-winners exist remains open (theory report).
- **Open. Second-order offset.** The \(O(1)\) term in \(N_{\rm int}-b-c^*h\), and offsets for samples with more than two levels.
- **Decision needed.** Whether to implement the one-zero gates as a fast path in front of the Taylor certificate.
- **Open. Uncertified fallback quality.** When both certificates decline, the returned search candidate can be far from the maximizer. On the review's panels the wired fitter returned flagged uncertified sizes for the four largest equal-mean pairs in the native build, and for eleven inputs in the double-only build, all wrong by large factors except two three-atom near-ties at size 2,003. None was certified. [Panel summary](2026-11-29-binom-fastcert-data/panels-wired.json)
- **Open. Floating-point proof.** The review's remaining entry stands: a complete operation-order proof of every allowance, including the floating-point environment assumptions. The Horner-radius and Jensen error-sum gaps it found are closed (Section 11).
- **Delegates.** The full-window truncated fitter and zero-inflated delegates copy the base fit's certification, per the scan report's open entry. They now carry the Taylor certificate's flags; their own maximizer-set handling is unchanged.

## 11. Changes after review

The independent review (TASK-598) found the exact-arithmetic certificate sound and raised two defects, one modularity point and several cost corrections. All were addressed under TASK-599, and the certificate was then wired into `binom_mle`. [Review](2026-11-30-binom-fastcert-review-report.md)

- **Horner radii.** `enclose_model` now raises the positive Horner sums of coefficient radii by \(1+4(d+2)\epsilon\) and keeps the final \(1+8\epsilon\) for combining terms (Section 2). The review's synthetic degree-64 case now encloses the exact value \(1+24\epsilon\) in both builds. The computed upper endpoint is \(1+272\epsilon\), where it was \(1+8\epsilon\). A doctest repeats the case. [Reproducer](2026-11-30-binom-fastcert-review-data/enclosure_counterexample.cpp)
- **Integer grid.** The near grid is now exact integer arithmetic (Section 2, step 2), so Theorem 2 holds without rounding assumptions. The review's histogram, \(m=2^{30}-23\) with 15 copies of \(m-1\) and \(2^{23}-15\) copies of \(m\), took 28 model builds against a bound of 27 in the double-only build. It now takes 27 in both builds and certifies size \(m\).
- **Ledger.** Each near-model pass, point, piece and height is debited before it runs, and a step the remaining ledger cannot pay for is not run. A near model now costs \(p+2\) units, one more than before, for its centre value. A doctest checks every ledger from 0 to 260 on the 177-copy witness.
- **Jensen error sum.** `point_increment` applies the histogram accumulation factor to the error sum explicitly, as `profile_bound` does (Section 2).
- **Cost claims.** The verdict, Theorem 2 and the cost summary now claim logarithmically many model builds in \(m\), plus condition-dependent classification and logarithmic tail reach, not work independent of \(\hat N\). Proposition 3 now uses the review's full binary-tree argument, and no longer needs the peak theorem or the hypothesis \(R_0\le\eta\rho_*/2\). Proposition 4's proof uses the review's single-coordinate perturbations, which also cover the winner at \(m\).
- **Not folded in.** The review's completion of Theorem 6 at \(d_*=d_0\) and its exact sieve excluding adjacent ties under the length guard are recorded in the review only.

**Rerun after the fixes (observed).** Both builds, from `wired_check.sh`:

- The 60-digit audit summaries are byte-identical to the original ones.
- All 26 benchmark fits and all 2,226 stress fits are certified singletons at the stored certified or reference sizes. Before wiring, the fitter left 19 (native) and 26 (double-only) stress fits uncertified, all at the correct size. Benchmark fits change size only where the old uncertified answer was wrong: one zero and \(10^6\) copies of \(10^6\) in both builds, and one zero and 5,000 copies of 5,000 and q10000000 p0.2 in the double-only build. Benchmark units are 68 to 845 (native) and 68 to 740 (double-only).
- The limit probes keep their outcomes: native certifies \(h=10^7\) and \(3\times10^7\) and declines \(10^8\), and the double-only build declines from \(10^7\).
- The review's reference panels give the same totals as the review for the certificate itself. All 25,349 histograms are resolved by the reference. The native build certifies 22,259 and the double-only build 22,245, with no disagreement. The wired fitter was run on the 25,286 panel histograms with at most \(4\times10^7\) observations. In both builds, every certified singleton agrees with the reference and with the certificate, the 3,076 Poisson-face inputs return the Poisson limit, and no fit fails. The remaining 4 (native) and 11 (double-only) fits return a flagged uncertified search candidate (Section 10). The review's wiring probes pass in both builds. [Summary](2026-11-29-binom-fastcert-data/panels-wired.json) · [Probes](2026-11-29-binom-fastcert-data/panels-wired-fit-checks.txt) · [Benchmark, stress, limits](2026-11-29-binom-fastcert-data/wired-compare.txt)

