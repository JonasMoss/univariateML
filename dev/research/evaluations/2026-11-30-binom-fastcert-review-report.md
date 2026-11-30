# Independent review of the binomial Taylor certificate

TASK-598 · Reviewed `22cf0266` and the supplied wiring patch · Workstation, GCC 15.2

The exact-arithmetic certificate is sound under its enclosure hypothesis and needs no peak-count theorem for correctness. The independent reference resolved all 25,349 histogram entries and agreed with every successful certificate in both builds.

Two findings precede wiring. The generic polynomial enclosure can understate its error radius in both builds. A valid binomial histogram also takes 28 models in binary64 against the published bound of 27. The scratch wiring produced precisely the three expected doctest failures. The final checks on the unchanged worktree passed. [Certificate under review](2026-11-29-binom-fastcert-report.md) · [Recorded results](2026-11-30-binom-fastcert-review-data/results.json)

## Increment identities and exact-arithmetic soundness

For a nonconstant underdispersed sample, \(w=N+1>\max(m,\mu+1)\) for every feasible integer \(N\). The adjacent binomial coefficients contribute \(E\log(w/(w-X))\). Combining the fitted success and failure terms gives the two unit differences of \(H(t)=t\log t\) in Lemma 1. Subtracting the linear term in \(D=(X-\mu)/(w-\mu)\) preserves the expectation because \(ED=0\). The other term has the stated sign, since
\[
\bar\varphi(w-\mu-1)-\bar\varphi(w-1)
=\mu\int_0^1\frac{r\,dr}{(w-\mu-1+r)(w-1+r)}>0.
\]
The signed-log form \(\int\log(w-y)\,d(\nu_2-\nu_1)(y)\) gives the same difference. Each measure has mass 2 and first moment \(\mu+\tfrac12\). The second moment of \(\nu_1-\nu_2\) is \(v-\mu=-g\).

For the near model, expanding the log gives the coefficient \((-1)^{j-1}\int\theta_y^j\,d(\nu_2-\nu_1)(y)/j\). The majorant \(\theta^j/j\) permits termwise integration. Bounding \(1/j\) by \(1/(p+1)\) for \(j>p\) gives \(R_0\). Differentiation removes \(1/j\), giving \(R_1=(p+1)R_0\). The uniform integral for \(j\ge2\) follows by factoring \(A^{1-j}-(A+1)^{1-j}\), where \(A=w_0-a-1\). Its positive product sum and the logarithmic \(j=1\) case both check out.

For the far model, the matched mass and mean remove orders zero and one. With \(x=(m+1)/w\), the leading coefficient of \(f(w)/x^2\) is \(-g/[2(m+1)^2]\). Recentring cancels the \(i=0\) terms of \(EX^j\) and \(E(\mu+U)^j\), with \(U\) uniform on \([0,1]\). The \(i=j\) terms cancel the unshifted uniform moment and leave the central-moment formula. The value tail starts at \(x^{p-1}\) with factor \(1/(p+1)\). The derivative starts at \(x^{p-2}\) and has factors \((j-2)/j<1\). Under the caller's guards, the signed 128-bit expression \(nS+S^2-nQ\) fits and is exact, then the normalized coefficient is rounded with an allowance. The exact-integer claim requires 128-bit support.

I replayed these identities using the likelihood ratio directly, quadrature for the uniform integrals, derivatives of the real likelihood ratio, and exact rational raw and central moments through order 48. The numerical remainder checks included both endpoints of the near interval and the far chart at \(x=1/3\). [Identity checks](2026-11-30-binom-fastcert-review-data/review.py) · [Recorded output](2026-11-30-binom-fastcert-review-data/results.json)

Lemma 4 follows from Taylor's theorem for the exact polynomial and the coefficient-wise triangle inequality. Given valid enclosures, a value box proves a sign on its piece. A derivative box proves monotonicity of \(f\) in the near chart or of \(\Phi=f/x^2\) in the far chart. In the far chart, \(x^2>0\) at every finite \(w\), and the negative leading coefficient supplies the sign at \(x=0\). Endpoint signs and bisection give every integer sign on each monotone piece. The assembled cover begins at \(m+1\), checks overlap and gaps, and ends in negative increments. The support endpoint and the positive-to-negative transitions are the only global candidates. Strict height separation selects one, and an exact zero increment or tied candidate heights forces a decline under the enclosure hypothesis. The profiled probability is unique for the selected size. The peak theorem enters the cost discussion and the independent reference, while soundness follows from the cover. [Certificate implementation](../../../univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp)

## Floating-point comparisons

**The generic enclosure radius needs a fix.** In `enclose_model`, the positive Horner sums `pe` and `de` of coefficient uncertainties lack the degree-dependent inflation applied to `m2`. The final \(1+8\epsilon\) covers a few subsequent operations. It can be too small for the length of those recurrences.

Set the degree to 64, every computed coefficient to zero, \(e_{64}=1\), and \(e_j=3\epsilon/8\) for \(0\le j<64\). Use \(lo=hi=1\) and zero truncation remainder. Taking the exact coefficients equal to the radii is admissible. Each addition of \(3\epsilon/8\) to 1 rounds down. The computed upper endpoint is \(1+8\epsilon\) and the exact value is \(1+24\epsilon\). The deficit of \(16\epsilon\) reproduced in both builds. The synthetic value test itself is inconclusive at its computed centre of zero. Inflate `pe` and `de` by a positive Horner error bound, for example the existing \(1+4(d+2)\epsilon\) factor with \(d\) the degree, and retain the final inflation for combining the terms. [Minimal C++ reproducer](2026-11-30-binom-fastcert-review-data/enclosure_counterexample.cpp)

I traced the other allowances under round-to-nearest IEEE arithmetic with correctly rounded FMA and without reassociation.

- **Point signs.** The guarded integers and near half-integer arguments are exact inputs. FMA forms \(nw-S\) and \(nx-S\) with one final rounding, preserving small differences. The atanh argument is bounded by \(1/3\) in the direct and range-reduced logarithm branches. The omitted relative tail is bounded by \(3^{-48}/(49(1-1/9))\). For small \(D\), the omitted Jensen terms relative to the leading term are bounded by \((1+|y|)|y|^{25}/[27(1-y^2)]\) with \(|y|\le1/7\). In the large-\(A\) gap the correction is at most \(z/8\) and its discarded tail relative to \(z\) is bounded by \((1-z)z^{49}/[51(1-z^2)]\). The small-\(A\) branch carries an absolute allowance. The final point calculation charges nonnegative summation and subtraction of the two gap values. For a modular proof, propagate the histogram accumulation factor on `jensen.error` explicitly, as `profile_bound` does. In the current code the larger value-accumulation reserve also has to cover any downward rounding in that error sum.
- **Near coefficients and tail.** The atom powers and uniform recurrences use positive terms. The signed subtraction uses their sum to scale the allowance, and the first uniform term inherits the logarithm bound. The support ratio in the remainder is inflated separately. The degree-65 mass bounds the remainder at degree 64.
- **Far coefficients, tail and coordinates.** The central formula charges the absolute central sums before cancellation, including the shifted uniform terms. The binomial coefficients through order 48 are exact in both modes. The far mass uses the upper endpoint of the shifted uniform part. The leading coefficient uses the exact gap before scaling. Far coordinates pad the division on both sides, and \(3(m+1)+1\) leaves more than the padding gap below \(x=1/3\) across the supported count range.
- **Candidate heights.** The inherited enclosure uses positive falling-loss sums, logarithm and entropy remainder bounds, and the first omitted Stirling term for each factorial correction. It requires strict separation of two Poisson-relative enclosures. I checked the heights independently with log-gamma and the Poisson-normalized likelihood. [Original height allowance](2026-11-29-binom-scan-report.md#numerical-comparison-bounds)

The 60-digit audit reproduced both published summaries byte for byte. Its largest ratio was \(0.997\) for the near-model slope. The independent audit used the adjacent likelihood ratio and its derivative at 105 digits, including endpoints and sampled interior points of actual C++ boxes. All 24,748 comparisons per build on 29 histograms were inside their stated allowances. The polynomial ratios can approach one at tight box endpoints. [Replay](2026-11-30-binom-fastcert-review-data/replay.sh) · [Unrounded ratios](2026-11-30-binom-fastcert-review-data/results.json)

| Comparison | Native maximum error/radius | Double-only maximum error/radius |
|---|---:|---:|
| Direct point | 0.02454 | 0.01585 |
| Near value | 0.9999999986 | 0.9999999930 |
| Near derivative | 0.99997624 | 0.99997598 |
| Far value | \(1-5.11\times10^{-16}\) | \(1-6.67\times10^{-13}\) |
| Far derivative | 0.999999982 | 0.999999598 |
| Candidate height | 0.05283 | 0.00236 |

## Work bounds and oracle lower bounds

**Grid count.** For \(s=m\), distances from \(m\) double. Only widths above 16 build models. The last capped interval can build a model only if its uncapped interval would have built one. This gives \(\max(0,\lceil\log_2(2m+4)\rceil-5)\) near builds. The first five small intervals take at most 36 evaluations and a capped small interval adds at most 17, before classification. For \(m<s<m+1\) the exact ceiling is \(m+1\). Choosing \(b=\max(a+1,2a-m-1)\), capped at \(3m+4\), starts with one short step and then doubles distances from \(m+1\). The model can still use the exact support difference from FMA.

The current rounded grid violates the unqualified count. Let \(m=1{,}073{,}741{,}801=2^{30}-23\), take 15 copies of \(m-1\) and \(2^{23}-15\) copies of \(m\), and use hint \(m\) and ledger 12,800. The sum is inside the guard. In binary64, the computed `top` plus \(2^{-20}\) is mathematically \(m+1+2^{-23}\). The rounded subtraction in the reach calculation crosses a binade boundary. The distances from \(m\) start \(1,2,3,4,6,10,18,35,69,\ldots\). The first model starts at distance 18 and has width 17. The probe completed with 27 near builds plus one far build, against a stated total of 27. Native used 27 total. Both returned the correct size \(m\). The integer grid above removes the rounding dependence. [Grid replay](2026-11-30-binom-fastcert-review-data/review.py) · [Counts](2026-11-30-binom-fastcert-review-data/results.json)

**Condition number and full cost.** In Proposition 3, \(B=\sum j^2|\beta_j|\) controls \(\sup|P'|\) and \(\sup|P''|\), and \(\eta>0\) is equivalent to the absence of a multiple zero on the compact near interval. The stated remainder assumptions force a test to pass at radius at most \(\rho_*=\eta/(4B)\). The source bounds failures at one level and uses that number as a total. A full binary tree gives the claimed order directly. For \(B>0\), at depth \(L=\max(0,\lceil\log_2(4\kappa)\rceil)\) every piece satisfies the small-radius test. There are at most \(2^{L+1}-1\) tests, fewer than \(16\kappa\) when \(4\kappa>1\), and one otherwise. The \(B=0\) case is immediate. The result needs the remainder hypotheses, and the fixed implemented degree can decline even with simple roots.

A near build costs \(O(kp)\). Its degree-major loop makes multiple literal traversals of the histogram within one build. The far build also performs \(O(p^2)\) central-to-raw conversion work. Near classification may take two data-reading endpoint calls per surviving piece and more calls to bisect crossings. A bound allowing this work is \(O(1+P_{\mathrm{near}}+r\log m)\), where \(P_{\mathrm{near}}\) counts near piece tests and \(r\) counts near crossings. An \(O(\log m)\) total point bound needs a bound on subdivision or a condition-number qualification.

Far points reuse the far polynomial. Their number and the far piece count can grow with tail reach. In the fixed-\(m=2\) flat panel below, the native far piece count rises from 55 to 59 as the fitted size rises from about \(9.0\times10^8\) to \(4.3\times10^9\), with one model throughout. The supported claim is logarithmically many model builds in \(m\), plus condition-dependent classification and logarithmic tail reach. The patch gives the Taylor attempt and the fallback separate ledgers. Near builds and candidate heights are computed before being charged. To enforce the charged-work cap, debit coefficient and height work before evaluating it. [Work ledger policy](../../design/work-budgets.md)

**Monotone-envelope lower bound.** For an unqueried nonwinner \(N>m\), change just \(G(N)\) to \(G(N-1)\) and \(L(N)\) to \(L(N+1)\). Monotonicity and every query answer persist. The new \(D(N)=G(N-1)-L(N+1)\) strictly beats the incumbent under the proposed inequality. To force the winner's own query, lower \(G(N^\star)\) to \(G(N^\star+1)\) while retaining \(L(N^\star)\). By monotonicity of \(L\), the successor is now at least as high. This covers \(N^\star=m\) too. The bound is specific to the stated oracle. I reproduced forced-set counts 35, 563, 158 and 154 on four reported histograms using log-gamma heights and an explicit finite cutoff. [Numerical replay](2026-11-30-binom-fastcert-review-data/results.json)

**Point-query lower bound.** Raising one unqueried \(\ell(N)\) above the winner changes only the two neighboring increments, or just the first at the support endpoint. Away from the existing crossing, this adds at most two sign changes to the one-crossing transcript and leaves the required negative tail intact. This proves the value-query lower bound and the adjacent-sign hitting requirement, hence the half-count lower bound for signs. A signs-only transcript can exclude hidden peaks in the one-peak case. On a two-peak transcript even all signs leave the heights ambiguous. The input/output lower bound has the stated meaning in a model that charges histogram reads and output bits. [Original oracle propositions](2026-11-29-binom-fastcert-report.md#4-lower-bounds)

## Interior-peak offset

Writing \(\tau=1/c\), the second derivative of \(\psi(\tau)=\Phi(1/\tau)\) has the sign of
\[
d\beta^3\tau^3+\beta(3d\beta-1)\tau^2+\beta(3d-2)\tau+d-\beta.
\]
For finite \(\beta\ge1\), the polynomial changes sign once on the positive ray. Thus \(\psi\) first bends down from a horizontal origin, then is strictly convex and eventually grows like \((d-\tfrac12)\tau\). For \(\beta=\infty\), \(\psi\) is strictly convex with initial slope \(-\tfrac12\). Both give one strict positive zero and the claimed signs in \(c\).

Expanding the unit integrals gives the locally uniform limit of \(h I_{\lfloor ch\rfloor}(b)\) with \(O(1/h)\) errors before replacing \(d\) and \(b/h\) by their limits. Evaluating on either side of \(c^*\) brackets a falling crossing. The two-zero bound prevents a second falling crossing because two falls require an intervening rise. This also closes the location proof at \(d_*=d_0\), omitted in the source. At that boundary \(F_0(d_0)=0\) and \(F_1(d_0)>0\), so eventually size \(b+2\) beats \(b\). For \(d_*>d_0\) the argument gives a single maximizing run, possibly an adjacent pair in the unrestricted theorem. An adjacent pair leaves the limit unchanged. At \(\beta_*=\infty\), \(\hat N/h\) diverges and the centred offset still converges.

The independent replay used \(\beta=1,2.5,\infty\) and five targets including \(d_0=0.542211419737745\ldots\). At \(d=0.54,\beta=1\), \(c^*=0.0270984080181\) and the offsets were 269, 2,708 and 27,096 for \(h=10^4,10^5,10^6\). At the critical target with \(\beta=1\), the predicted coefficient was 0.0291954286979 and the offsets were 290, 2,917 and 29,193. [Two-valued region](2026-11-29-binom-peaks-theory-report.md#3-two-valued-samples) · [Offset replay](2026-11-30-binom-fastcert-review-data/results.json)

## Adversarial results and ties

The reference evaluates the ratio of consecutive fitted binomial likelihoods using logs of positive integers at 100 decimal digits. It closes global comparisons through checked one-zero conditions or a finite sign scan with an analytic cutoff. The latter can also stop once it accounts for every allowed sign change. Exact rational ratios are available for unresolved small sign comparisons.

The reference uses three tail bounds. The first keeps the signed quadratic coefficient and bounds the positive higher moments by the third moment of \(\nu_1\). The second uses the signed continuous score. The third extends the two-valued deficit bound. With \(Z=m-X\), \(d=EZ\), \(H=EZ^2/d\), and \(u=N-m+1\), integration of \(1/(u+t)\) and Jensen with weights proportional to \(Z\) give \(E\log(1+Z/u)\ge d/(u+H/2)\). Bounding the unit integral at the mean by \((d-1/2)/u\) and using \(B(m+u)\le1/[2(m+u-1/2)]\) bounds the increment from above by
\[
\frac{1}{2u}\left[\frac{dH}{u+H/2}-\frac{m-1/2}{u+m-1/2}\right].
\]
When \(m-1/2>dH\), cross-multiplication gives a finite rational cutoff. These reference closures are independent of the C++ Taylor enclosures. [Reference implementation](2026-11-30-binom-fastcert-review-data/review.py)

| Panel | Histograms with resolved reference | Native successful | Double-only successful |
|---|---:|---:|---:|
| Nonconstant multisets of length 2–6 with counts in 0–8 | 4,950 | 2,001 | 2,001 |
| Published benchmark, stress and limit panels | 2,260 | 2,258 | 2,256 |
| Published two-valued integer bimodality map | 17,578 | 17,578 | 17,578 |
| Tuned separated, adjacent and two-interior near-ties | 72 | 64 | 58 |
| Witnesses, random histograms and directed limit cases | 489 | 358 | 352 |
| **Total** | **25,349** | **22,259** | **22,245** |

All successes agreed with the reference and all 3,076 Poisson-face inputs declined. The three named peak witnesses returned 103, 100 and 2,003 in both modes. Both modes declined the closest tuned adjacent comparison, between sizes 12 and 13 on support \(\{2,6\}\), with per-observation gap \(2.81\times10^{-22}\). Both also declined the closest two-interior comparison, between 2,001 and 2,003, with per-observation gap \(6.62\times10^{-17}\).

The native fit found \(300{,}000{,}005{,}000{,}000\) for one zero and \(3\times10^7\) copies of \(3\times10^7\). The double-only build declined. A two-atom equal-mean case with reference size \(4{,}610{,}909{,}837{,}398{,}202{,}803\) declined in both builds. Histograms with 4,097 distinct counts and histograms reaching \(\mathrm{INT\_MAX}\) certified in both. The small-mean flat profiles used \(c_2=1,\ c_1=S-2,\ c_0=n-S+1\) with \(n=(S^2-1)/2\), so \(g=1/n^2\). At \(S=65{,}535\), the reference and native build returned \(4{,}294{,}748{,}845\). The double-only build declined. [Panel results](2026-11-30-binom-fastcert-review-data/results.json)

**Exact adjacent ties under the length guard.** Write \(\mu=s/d\) in lowest terms, \(n=td\), \(V=dN-s\), and \(W=V+d\). An adjacent tie requires
\[
\prod_i(N+1-x_i)=
\left[\left(\frac{N}{N+1}\right)^{dN}\frac{W^W}{d^d V^V}\right]^t.
\]
For a positive nonconstant sample \(V>0\) and \(\gcd(V,W)=\gcd(V,d)=1\). If \(d=1\), then \(W\le N\) and nonnegative valuations at primes of \(N+1\) force \(N+1\mid W\). If \(d>1\), a prime \(p\mid d\) must divide \(N\). Each observation supplies at most \(\lfloor\log_p(N+1)\rfloor\) to the product's \(p\)-exponent, so \(Nv_p(N)-v_p(d)\le\lfloor\log_p(N+1)\rfloor\). Since \(d\le n\le2^{31}-1\), \(v_p(d)\le30\), excluding \(N\ge36\). For \(N\le35\), primes of \(V\) must come from \(N\) and cannot divide \(d\). This gives a finite exact sieve.

The sieve tested 77 size-denominator pairs and 1,340 means. Its only candidate after the successor-prime test had \(N=10\) and \(W=43{,}320{,}057=3\cdot11^3\cdot10{,}849\). The last factor is coprime to every prime at most 11, so the right side requires a prime absent from all possible left-side factors. Thus positive nonconstant adjacent ties are excluded under the length guard. Separated exact ties and adjacent ties beyond the guard remain open. The all-zero public joint fit exercised certified nonuniqueness in both builds. [Exact sieve](2026-11-30-binom-fastcert-review-data/adjacent_ties.py)

## Wiring and final checks

I applied the patch to an archive of the reviewed commit inside the scratch directory and ran the unchanged binom doctests. Each build passed 50 of 53 cases. Five assertions failed in exactly the three reported cases, due to the old certification expectations. The large fixture also moves to the independently verified size in double-only. The separate scratch fit probe verified the following replacement expectations.

1. **“A starved certificate retains the bisection estimate.”** Use one zero and 178 copies of 100. At `iterlim=1` expect an estimate at size 100 with `certified == false` and `uniqueness_known == false`. At the default budget expect the same size, probability and log-likelihood, with certification and a singleton proof. The existing one-zero, twenty-20s fixture can assert certification and size 136 already at `iterlim=11`.
2. **“Large joint sizes retain a flagged search candidate.”** Assert `Ok`, exact size `8334166`, probability \((5000^2/5001)/8334166\), and certified, known uniqueness. This checks correction of the double-only proposal and certification of the native estimate.
3. **“Full truncation and held zero inflation inherit the joint certificate.”** Replace the starved call with `check(x, 1, 100, false)` for one zero and 178 copies of 100. Keep the existing size-103 certified case and the base/delegate payload checks. The original size-136 fixture can additionally assert certification in both delegates at `iterlim=11`.

The Taylor attempt's decline leaves the existing scan and its fallback available. The replacement starvation fixture yielded an ordinary estimate in both delegates with uncertainty about uniqueness. The positive-constant truncated fixture takes an earlier shortcut in existing code and therefore still has unknown uniqueness. [Wiring patch](2026-11-29-binom-fastcert-data/wire-taylor-certificate.patch) · [Scratch fit probe](2026-11-30-binom-fastcert-review-data/probe.cpp)

The required `/tmp/umvl-cpu/run4 just test-changed --no-long-double` finished green on the workstation. Native and double-only C++ each passed 9/9 targets. R passed 2,776 assertions with zero failures or warnings and 14 skips. JavaScript built successfully and passed 263/263 tests. The scratch wiring runs deliberately retained the old assertions. The revised independent reference and wiring probes passed after tightening the reference cutoff and accounting for the positive-constant truncated shortcut. Library code, goldens and existing tests were untouched. Run the numerical replay from the worktree root with `bash dev/research/evaluations/2026-11-30-binom-fastcert-review-data/replay.sh`. [Replay script](2026-11-30-binom-fastcert-review-data/replay.sh)

## Open entries

- **Floating-point proof for every guarded input.** The unconditional box contract needs the Horner-radius fix above. A complete, operation-order proof would also document error-sum propagation for the point comparisons and the floating-point environment assumptions. The actual binomial boxes have finite-panel numerical evidence in both modes.
- **Separated exact co-winners.** The two-valued map, directed near-ties and peak witnesses give strict comparisons. A general exclusion or an exact rational witness is still missing. The sieve settles adjacent ties through the production length guard.
- **Optimal data-reading cost.** The two oracle lower bounds leave algorithms that exploit analytic structure free to use fewer models. Establishing whether the grid's \(\log m\) factor is necessary requires a stronger lower bound or a construction that removes it.

## Coverage grades

| Claim | Verdict | Evidence |
|---|---|---|
| Jensen-gap identity, positivity and signed-log representation | Correct | Adjacent likelihood ratio, integration and 105-digit replay |
| Near coefficients, uniform integrals and both remainders | Correct | Geometric majorants, quadrature and derivative replay |
| Far series, exact signed leading moment and both remainders | Correct | Exact rational moment expansion and 128-bit range calculation |
| Centred enclosure in exact arithmetic | Correct | Taylor's theorem and coefficient-wise bounds |
| Success implies the unique global maximum given valid comparisons | Correct | Full sign cover and strict height separation |
| Universal model count in the implementation | Wrong | Guarded binary64 histogram uses 28 models against 27. The integer grid repairs the count |
| Proposition 3 and \(\kappa\) | Correct with a fix | Full binary-tree argument replaces the per-level summation |
| Size-independent total work and unconditional point-count bound | Wrong | Far work grows in the fixed-support panel. Near calls include subdivision work |
| Monotone-envelope lower bound | Correct with a fix | Single-coordinate perturbations preserve answers and cover the endpoint |
| Point-query lower bound | Correct | Hidden-height spike and adjacent-sign hitting requirement |
| Interior-peak offset and eventual maximizing run | Correct with a fix | Critical-\(d_0\) proof and adjacent-run wording, plus numerical replay |
| Generic floating-point box contract | Wrong | Synthetic value enclosure misses by \(16\epsilon\) in both builds. Inflate the coefficient-error Horner sums |
| Other floating-point comparisons and fit-level behavior on the panel | Correct | Original audit, 24,748 independent comparisons per build and 44,504 successful fits checked |
| General separated exact ties and full floating-point coverage | Unverified | Exact sieve excludes adjacent ties through the length guard. Actual binomial comparisons have finite-panel evidence |
| Reported wiring failures and proposed replacement expectations | Correct | 50/53 unchanged scratch cases in each build, plus passing base and delegate probes |
