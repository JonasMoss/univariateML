# Independent review of the certified hypergeometric fitter

TASK-608 · Reviewed revision 4a0e443dbe9c401b9a55229c44f8ac6c8abe548a

The population and design cutoffs, strict comparisons, and maximizing-set constructions check out in their stated domains. Each precision mode returned 4,081 certified estimates and 133 certified limits in the adversarial replay. All matched the exact reference, including certified ties and their cardinalities.

The fitter still returns some wrong **uncertified** results. On \((0,16)\), it returns an urn that its own certificate has ruled out. On a one-observation held-design case, the double-only build and WebAssembly return an infeasible urn with status \(\texttt{Ok}\) and log likelihood \(-\infty\). Near the count limit, the held-population fallback can choose the wrong urn or report a positive log likelihood. The equidispersion cutoff is mathematically valid and never passes the current work preflight.

[Reviewed fitter](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/mle.hpp) · [Certificate arithmetic](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/certificate.hpp) · [Author report](2026-11-30-hyper-cert-report.md) · [Replay results](2026-12-01-hyper-cert-review-data/results.json) · [WebAssembly reproductions](2026-12-01-hyper-cert-review-data/wasm-results.json)

## Counterexamples and fixes

Urns in this report are ordered \((m,N,k)\). Let \(C=2^{53}-1\) be the public count cap.

1. **Budget exhaustion discards a strict refutation.** With all counts free and \(x=(0,16)\), both builds and WebAssembly return \((31,174,47)\) as an uncertified \(\texttt{Ok}\). The positive-dispersion corner starts at \(s=129\). The certificate completes slice \(s=31\), with its best scanned urn strictly below the reachable Poisson face and its population tail excluded by the same face. It then exhausts the ledger at \(s=124\). The returned urn belongs to the already rejected slice \(s=31\). A rational exponential bracket independently puts fitted Poisson more than \(4.56461252\) log units above the returned urn. This is a two-observation reproducer. The same failure occurs for \((0,0,0,0,1,2,2)\), where the fallback returns \((10,139,10)\). The completed slice is \(s=10\), the first unfinished slice is \(s=38\), and the independent reference proves Poisson wins after 31,614 exact profiles. Preserve strict refutations on incomplete certificate paths. Any fallback urn already ruled out by a feasible witness or reachable face must go through failure handling, with the comparison retained in the payload. The comparison establishes a disqualification while the global winner remains unresolved.
2. **The double-only fallback can return an urn with zero probability for the data.** Set \(x=(1)\), \(k=2^{52}\), \(m=2^{52}+1\), and estimate \(N\). The exact support lower bound is \(m+k-1=2^{53}\). The native build reports \(\texttt{TooLarge}\). The certified route also detects the integer bound but returns an empty optional. The binary64 fallback rounds \(m+k=2^{53}+1\) to \(2^{53}\) before subtracting one. It returns \(N=C\), where the minimum possible observation is 2. GCC 15 double-only and WebAssembly both report uncertified \(\texttt{Ok}\) with log likelihood \(-\infty\). Preserve the exact representability outcome, compute the support bound in integers in the fallback, and require a finite, compatible witness before an \(\texttt{Ok}\) result.
3. **An impossible representable support is reported as a budget problem.** On \(x=(0,1)\) with just \(k=C\) or just \(m=C\) held, the least compatible \(N\) is \(C+1\). With \(x=(0,C)\) all free, it is \(2C\). Both builds give an empty budget stop. WebAssembly reproduces the held-\(k\) case. Preflight \(s+M-l\) for a single held design and \(2M-l\) for the all-free fit in integer arithmetic and report the representability limit.
4. **The held-\(N\) fallback can rank the wrong urn and give impossible heights.** Take \(N=C\) and \(x=(N-3,N-2)\). The three feasible pairs \((N-m,N-k)\) are \((1,2),(2,1),(2,2)\). The first two have likelihood \(2(N-2)/N^2\). The diagonal has likelihood \(8(N-2)/[N^2(N-1)^2]\). Double-only and WebAssembly return the diagonal. With \(N=C-1\) and \(x=(N-2,N-1)\), the only feasible pair has \(m=k=N-1\) and exact log likelihood \(\log((N-1)/N^2)\), about \(-36.7368\). Double-only GCC gives \(+64\). The native fallback also misranks some near-cap grids. At \(N=C-1\) and \(x=(N-8,N-8,N-7)\) it returns \((N-5,N,N-3)\), while \((N-4,N,N-4)\) is the unique maximizer. The certificate charges for restoring large observation factorials after complementing the draws, even in held-\(N\) comparisons where the common shift is dispensable. Use ordinary likelihoods throughout that grid, evaluate short complementary factors, and use stable likelihood evaluation for any retained exploratory witnesses.
5. **A fallback face witness is exported as a hypergeometric point.** With \(x=(0,2)\) all free, WebAssembly returns the uncertified finite estimate and lists the Poisson face as a candidate with \(\texttt{model: "hyper"}\) and only \(\texttt{m: 1}\). The core recorded a named Poisson witness. The adapter rebuilds each witness with the urn coefficient names and a hard-coded family label. Preserve the model and use that model's coefficient names.

[Fitter fallback and integer search](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/mle.hpp#L642) · [Certificate complement and work charge](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/certificate.hpp#L162) · [Binding candidate export](../../../bindings/common/distributions/hyper/fit.hpp#L112) · [Exact comparisons and traces](2026-12-01-hyper-cert-review-data/results.json) · [WebAssembly payloads](2026-12-01-hyper-cert-review-data/wasm-results.json)

## Mathematical bounds

### Support and scalar profiles

For sample minimum \(l\) and maximum \(M\), feasibility is \(m,k\ge M\) and \(m+k\le N+l\), in addition to \(m,k\le N\). With \(N\) held and \(s=\min(m,k)\), the canonical scan starts at \(s=M\), ends at \(\lfloor(N+l)/2\rfloor\), and profiles the other design on \([s,N-s+l]\). With one design held at \(s\), the other design ranges over \([M,N-s+l]\). The population minima are \(2s-l\) and \(s+M-l\), respectively. Both factors in the adjacent composition ratio are nonincreasing in the upper count \(m\), and at least one is strictly decreasing for each observation when the held design is positive. Bisection plus a test for exact adjacent equality recovers the entire slice maximizer set.

For both designs held positive, the adjacent population ratio at the upper \(N\) has the sign of \(A_N-G_N\) relative to one, where \(A_N=(N-m)(N-k)/N\) and \(G_N\) is the geometric mean of \(N-m-k+x_i\). The former is strictly convex and the latter concave throughout the feasible adjacent steps. Their difference tends to \(-\mu\), so it strictly decreases and has at most one zero. For \(\mu>0\) the doubling search can stop at a certified crossing. If the only other winner is at the internal sentinel \(2^{53}\), the fitter leaves the representable winner uncertified. The replay confirms this for \(x=(1),m=2^{52},k=2\), where \(mk=2^{53}\). The all-zero, positive-design route increases to probability one at infinity and gives the point-mass escape.

[Scalar proof and implementation](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/mle.hpp#L13) · [Exact scalar replay](2026-12-01-hyper-cert-review-data/review.py)

### Fixed-design population tail

Write \(h\) for sample size, \(A=\sum_i x_i\), \(p=A/(hs)\), \(q=1-p\), and \(b=m-pN\). Relative to the fitted binomial, the falling-factorial numerator uses \(1+(b-j)/(pN)\) for successes and \(1+(-b-j)/(qN)\) for failures. Taking \(\log(1+t)\le t\) cancels the offset term since \(A/p=(hs-A)/q\). The denominator remainder satisfies \(-\log(1-y)-y\le y^2/[2(1-y)]\). For all feasible urns with \(N>s\) this gives
\[
\ell(N,m,s)\le B_s+\frac{C_s}{N}+\frac{D_s}{N(N-s+1)},\qquad
C_s=\frac h2\left(s-\frac{V}{pq}\right),\qquad
D_s=\frac{hs(s-1)(2s-1)}{12}.
\]
The code computes \(C_s\) from the uncancelled sums and encloses it. For every \(N'\ge N>s\), \(C_s+D_s/(N'-s+1)\le C_s+D_s/(N-s+1)\). A nonnegative right-hand side can be divided by \(N\) for the uniform upper bound. If the right-hand side is negative, each finite \(N'\) has \(\ell<B_s\) and the supremum of the bound over the tail is \(B_s\). When the target is exactly the current binomial face the strict sign suffices. An exact tie of binomial faces at different sizes selects the current face as the target, so this reasoning applies there too.

The numerical replay checked 841 rational urn/face comparisons, including 206 using the complementary draw, 184 sampled strict equality-target exclusions, and an exact binary urn/face tie. All interval endpoints and exact signs agreed with the reference. The tail bound also held when applied from an earlier population to the sampled later urn.

[Code and cutoff test](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/certificate.hpp#L383) · [Independent bound results](2026-12-01-hyper-cert-review-data/results.json)

### Jointly growing designs

For \(r=km/N\), the falling-factorial mass has the envelope
\[
\ell_x\le x\log r-\log(x!)-r(1-x/k)(1-x/m)-x\log(1-x/N).
\]
The last term bounds the denominator of the \(x\) success factors. In the remaining product each factor \(1-(m-x)/(N-x-j)\) is at most \(\exp(-(m-x)/N)\). If \(k,m\ge S>M\), then \(N\ge S\) and the three factors of \(1-M/S\) give \(\ell\le Q-3A\log(1-M/S)\) after maximizing the envelope over \(r\). A binomial face needs only one of the three corrections. Both exclusions are strict when the computed upper bound is below the target.

For \(s\ge8M\), retaining \(r\) in the same envelope gives
\[
\frac{\ell-Q}{A}\le
\log(r/\mu)+\log(8/7)+1-\frac{49}{64}\frac r\mu.
\]
At \(r/\mu=4\) the right side is strictly negative since \(\log(32/7)<2\), and its derivative remains negative thereafter. A competitor at or above \(Q\) therefore has \(r<4\mu\). The code uses \(U=\max(1,4\mu)\) rounded upward. With \(w=1/k+1/m\), \(s>4U\) implies \(rw\le1/2\).

The signed expansion has first-order term \(-w[(r-\mu)^2+\delta]/2\) per observation, with \(\delta=V-\mu\). The zero-cell upper bound follows by retaining three terms of \(\log(1-z)\) with \(z=(m/N)/(1-j/N)\). The sums of \(1,j,j^2\) leave an upper remainder no larger than \(r^3w^3/2\). For observation \(x>0\), the successive mass factors have denominator \(1-rw+(j+1)r/(km)\) for \(0\le j<x\). Expand its negative log through degree two, bounding its cubic remainder by \((rw)^3\) on \(rw\le1/2\). The success-factor logs have nonpositive remainders after their quadratic terms. This gives the cited upper expansion, including \((1/2+\mu)r^3w^3\) as the total cubic allowance. Keeping the positive parts of the quadratic gives at most \((1/8+\mu/2)r^2w^2\), since \(1/(km)\le w^2/4\). Combining the quadratic and cubic gives \((3/8+\mu)r^2w^2\). For \(\delta>0\),
\[
r^2\le (1+\mu^2/\delta)((r-\mu)^2+\delta).
\]
Hence \(s>4(3/8+\mu)(1+\mu^2/\delta)\) makes the upper difference strictly negative. The additional requirements \(s\ge8M\) and \(s>4U\) are enforced in the code.

When \(V\ge\mu>0\), every finite binomial profile is strictly below Poisson. Expanding the log profile gives a term for each positive power of \(1/s\). The factorial term dominates the corresponding entropy term by
\(\sum_i\sum_{j<x_i}j^a\ge h\mu^{a+1}/(a+1)\) for integers \(a\ge1\). For a cell \(x\ge1\), the trapezoid bound gives \(\sum_{j<x}j^a\ge x(x-1)^a/(a+1)\), strictly for \(a>1,x\ge2\). Jensen's inequality under size bias gives the sample bound since \(\mathrm E[X(X-1)]/\mu\ge\mu\). There is a cell at least 2, so the quadratic comparison is strict. A finite urn has rational likelihood, whereas a positive-total fitted Poisson height is a positive rational times \(\exp(-A)\), which is irrational.

The replay evaluated 330 urns on both sides of the rate restriction, at and above design cutoffs, and at exact equidispersion. It checked both log envelopes, the signed upper expansion and the strict finite-size binomial deficit with independently calculated masses.

[Uniform envelope](2026-11-01-hyper-free-report.md#uniform-poisson-envelope) · [Signed expansion](../../lean/UnivariateML/Family/MC2HyperExpansion.lean#L366) · [Poisson equality exclusion](../../lean/UnivariateML/Family/D6HyperPoisson.lean#L29) · [Numerical corner checks](2026-12-01-hyper-cert-review-data/results.json)

### Equidispersion

At \(\delta=0\), size-biased Jensen gives \(f_3=\mathrm E[X(X-1)(X-2)]\ge\mu^3-\mu^2\). With inverse designs divided by \(w\), the quadratic coefficient at \(r=\mu\) is at most \(-\mu^2/12\). Its rate derivative is bounded in magnitude by \(8U^2\) on \([0,U]\), so within \(\epsilon=\mu^2/(192U^2)\) the quadratic is at most \(-\mu^2/24\). The cubic contribution after factoring out \(w^2\) is at most \(Rw\), with \(R=(1+U)U^3\). Outside that neighborhood the negative first-order term is sufficient when \(w[(1+U)U^2+R]<\epsilon^2/4\). These give the implemented thresholds \(96R/\mu^2\) and \(8B/\epsilon^2\). The guarded integer criterion \(h\sum_i x_i(x_i-1)=A^2\) is exact.

The cutoff always fails preflight. Since \(U\ge4\mu\) and \(U\ge1\), \(\epsilon\le1/3072\) and \(B\ge4\), giving \(8B/\epsilon^2\ge301{,}989{,}888\). Passing the simultaneous \(8M\) threshold requires \(8M<M+10^7/M\), hence \(M<1196\). Then \(M+10^7/M<10{,}001{,}196\). The practical branch needs a materially smaller sample-dependent cutoff or a separate certificate. The general bound remains usable in the unrestricted proof procedure.

Both \((0,2)\) and \((0,3,3)\) fall back uncertified. The following proof independently establishes that Poisson wins these specific samples. A hypergeometric probability generating polynomial has only nonpositive real roots. Its unnormalized polynomial in \(z\) is proportional to the \((N-k)\)-th derivative in \(t\) of \((t+z)^m(t+1)^{N-m}\) evaluated at zero. For nonreal \(z\), the segment joining \(-z\) and \(-1\) misses zero, and derivatives keep their roots in that segment by Gauss–Lucas. The factorization represents the urn law as a sum of independent Bernoulli variables.

For either fixture, write \(j=2\) or \(3\) and maximize \(P_0P_j^{j-1}\) over the Bernoulli probabilities of a fixed finite sum. A positive maximizer exists on the compact cube. Omit zero probabilities and write the remaining odds as \(r_i\). The objective is \(e_j(r)^{j-1}/\prod_i(1+r_i)^j\). If two positive odds \(a<b\) differ at a stationary point, subtracting their score equations gives \(e_{j-1}(O)=e_{j-2}(O)\) on the other odds \(O\). There can be at most two distinct values. For \(j=2\), two such equalities for pairs with one common entry would force the other entries to be equal. For \(j=3\), three distinct entries would require \(e_2=e_1=1\) on the odds left after removing those entries, contradicting \(e_2\le e_1^2/2\).

The smaller value cannot repeat. The other-odds vector for a pair of smaller values is obtained from the distinct-pair vector by increasing one entry from \(a\) to \(b\). This makes \(e_{j-1}-e_{j-2}\) strictly positive for the pair of smaller values. For \(j=2\) the increment is \(b-a\). For \(j=3\) it is \((b-a)(e_1-1)>0\) on the remaining odds, because the distinct-pair equality with an additional \(a\) would be impossible at \(e_1\le1\). At fixed sum of the two smaller odds, the derivative of the log objective with respect to their product is then negative, by the stationary score equation. Decreasing the product improves the objective, a contradiction. If a single \(a\) remains with \(q\) equal larger odds \(b\), the distinct-pair equation gives \((q-j+1)b=j-1\). The score for \(a\) reduces to \((j-1)(1+a)=ja+j-1\), forcing \(a=0\). Thus a finite optimum among Bernoulli sums is a binomial with equal positive probabilities. Every such binomial loses strictly to Poisson by the preceding dispersion comparison. Poisson is reachable as both urn designs grow.

[Equidispersion proof constants](2026-11-30-lean-hyper-eff-report.md#at-or-above-poisson-dispersion) · [Code preflight](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/certificate.hpp#L493) · [Equidispersed replay cases](2026-12-01-hyper-cert-review-data/results.json)

### Saturation, binomial histograms, and affine equality

For empirical masses \(\widehat p_x\), weighted AM–GM gives \(\prod(p_x/\widehat p_x)^{\widehat p_x}\le\sum p_x\le1\) over observed cells. Equality requires exactly the empirical law on the full support. A positive adjacent support \([c,c+1]\) forces the smaller design \(c+1\) and larger design \(N-1\). The lower cell has probability \((c+1)/N\), so exact divisibility determines \(N\). For mixed binary data the smaller design is 1, with the remaining count divided by \(N\) equal to the empirical success share.

For a full binomial histogram on \([0,s]\), the exact adjacent ratios identify the claimed empirical law. If \(s\ge2\), a matching finite urn would have the same smaller design and marked fraction. Its variance would be smaller by the factor \((N-s)/(N-1)\). The binomial face therefore reaches the saturated height and strictly exceeds every finite urn in the applicable hold masks. Exact reference fixtures cover sizes \(2,3,4\), both held orientations, and asymmetric probabilities. Positive adjacent saturation also checked at \(N=2^{53}-2\).

On a nonconstant affine row \(m=pN+b\), \(0<p<1\), equality with a binomial face for infinitely many \(N\) makes the cleared numerator and denominator polynomials identical. After taking monic factors, the denominator has roots \(0,\ldots,s-1\) with multiplicity \(h\). At least one success factor contributes \(-b/p\) and one failure factor contributes \(b/(1-p)\), so the nonnegative denominator roots force \(b=0\). An interior observation now gives two zero roots, while every observation gives at least one. All observations must therefore be endpoints. If \(s\ge2\) an endpoint supplies \((s-1)/p\) or \((s-1)/(1-p)>s-1\), another contradiction. This leaves \(s=1\) and mixed binary data. The unrestricted residue decomposition puts each sufficiently late maximizing composition on one of finitely many such affine rows at each retained design. A winning finite height is strictly above Poisson, so the large-design cutoff makes the retained designs finite. These facts exclude additional infinite nonconstant maximizing sets. The exact root-multiset replay made 33,264 comparisons and found equality only at \(s=1,b=0\).

[Unrestricted procedure](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free) · [Residue derivation](2026-11-30-lean-hyper-eff-report.md#slice-computation-and-assembly) · [Lean all-free procedure](../../lean/UnivariateML/Family/HX1Hyper.lean) · [Saturation and root replay](2026-12-01-hyper-cert-review-data/review.py)

## Arithmetic and reference coverage

For \(0\le y\le1/3\), the omitted log-series tail is at most \(2y^{49}/[49(1-y^2)]\), less than \(2^{-75}\) relative to \(2y\) and less than \(2^{-77}\) in absolute terms. Under ordinary binary64 round-to-nearest, \(\texttt{frexp}\) gives exact scaling and the subtraction from the reduced fraction is exact. The initial quotient costs at most \(3u\) relative, including the integer-to-double conversion of a close ratio's sum. The rounded square costs at most \(7u\) relative. A positive Horner monomial contains at most 23 such powers, at most 46 multiply/add roundings, and one rounded reciprocal coefficient. With the final multiplication, the aggregate error is below \(220u\). The range-reduced exponent term uses a correctly rounded \(\log 2\) constant and an additional product rounding. Bounding the final addition on the sum of term magnitudes accounts for cancellation below 1. The \(256u\) margin, the series allowance, and the outer \(\texttt{nextafter}\) cover these operations. The sign tables are entered only when the enclosures overlap.

For limb multiplication let \(W=2^{32}\). At digit \(i\), the two products are \(v_0d_i\) and \(v_1d_{i-1}\). The code adds the low part of the carry to the first product and splits it, then adds the low result to the second product. Each temporary is at most \((W-1)^2+(W-1)<W^2\). The new carry is the sum of the high parts and the previous high carry. Induction bounds that intermediate by \(2W-1\). The final carry is the remaining at-most-two-limb prefix of the exact product. The sign table cancels identical bases and divides the signed exponents by a common positive gcd. This preserves the sign, and the absolute-sum guard excludes \(\texttt{INT64\_MIN}\). Positive bases, integer count support and the sentinel give at most \(2^{54}\) for the close-ratio integer sum. The face guard checks \(hs\) and \(A\) before using binary64 integers. Combinatorial indices, the doubling step and moment products stay within their separately checked integer bounds. The production arithmetic issues above occur in the exploratory path.

Per mode, 4,031 point logs, 3,548 log ratios, 354 limb products, and 208 sign tables passed. Point and ratio logs were checked at 95 decimal digits. The largest observed error from an interval midpoint consumed 4.70% of that interval's half-width. The integer replay included 64-bit limb carry stress, signed-exponent overflow, and a forced arithmetic budget refusal. Both binaries ran with undefined-behavior sanitization.

The likelihood reference uses integer binomial coefficients and fractions. For fixed \(N\), it enumerates compatible urns or uses exact cross-products on the proved scalar composition profile. For free \(N\) with both designs held, a positive observed cell \(M\) gives the tail bound \(L\le (mk/(N-M+1))^M/M!\), with a separate Bernoulli calculation near the count cap. For joint free designs it uses exact profiles, rational Poisson brackets from the exponential series and the proven population and design exclusions. Its rational population test uses \(\log(t)\ge1-1/t\) for the ratio of target to face, so it never stops from a floating comparison. Three held-size-three histograms with \(C_s=0\) use an additional exact polynomial test. On each parity of \(N=2n+\text{parity}\), signed coefficients after shifting \(n\) to start at 8 locate the best affine row and prove strict loss to binomial for all \(N\ge16\). The exact finite prefix loses as well. All three return the prescribed flagged fallback in both held orientations.

The replay challenged 6,629 fits per mode across all seven hold masks. Exact or analytic references closed 6,623. The six remaining cases were all-free uncertified fits. The large held-\(N\) portion is deliberately adversarial, so its failure counts are properties of the fixture set. The reported \(k=2\) near-face histogram \((10259,20598,10259)\) has the unique maximizer \((257,514,2)\). For symmetric endpoints, composition symmetry fixes the even-population center and gives the two central compositions at odd \(N\). Moving from odd \(N\) to the next even \(N\) preserves the mass of 1 and strictly increases the product of the endpoint masses. The even-population profile has log gain \(2a\log(1-y)+b\log(1+y)\) with \(y=1/(N-1)\) and endpoint and middle frequencies \(a,b\). Exact comparisons of the two neighbors of its continuous optimum gave a log lead of \(5.662\times10^{-8}\) over \(N=516\). Both orientations and five additional near-face histograms agreed. The adjacent-ratio test at \(N=2\times10^{12}-1\) also resolves the old numerical tie with the negative exact cross-product \(3-2\times10^{12}\).

[Independent reference](2026-12-01-hyper-cert-review-data/review.py) · [C++ probe](2026-12-01-hyper-cert-review-data/probe.cpp) · [Replay results](2026-12-01-hyper-cert-review-data/results.json)

## Existing assertion changes

For \(x=(0,0,0,5,5,5)\) and either design held at 5, the two endpoint probabilities are strictly below \((1-m/N)^5\) and \((m/N)^5\) on every feasible urn, using \(m\) here for the free design. This follows by comparing each \((a-j)/(N-j)\) with \(a/N\). The fitted binomial is therefore the strict supremum, with \(p=1/2\). The same endpoint proof gives \(p=1/6\) for \((0,0,0,0,0,5)\). With all counts free on the balanced spread, \(V-\mu=15/4\), \(s\ge41\) is excluded by the corner, and 2,197 exact profiles close the retained sizes, with the largest population cutoff 268. Poisson is the correct strict escape.

| File and assertion replacement | Grade |
|---|---|
| C++ held \(N=10000\), \((0,1)\), flips the certification assertion and retains \(\texttt{Ok}\) | Strengthening. Saturation proves the two orientations. |
| C++ held \(k=100001\), \((0,1)\), flips certification and adds \(N=200002,m=1\) | Strengthening. The fit stays on the same hold and the exact urn is now checked. |
| C++ held \(k=5\), balanced spread, changes \(\texttt{Ok}\)/uncertified to limit/certified | Strengthening of the outcome. This particular check leaves the limit model unnamed. |
| C++ all-free \((0,1)\) flips certification and keeps \(\texttt{Ok}\) and the tied binomial size | Strengthening. The appended binary test separately exercises membership in both rays. |
| C++ all-free balanced spread replaces \(\texttt{Ok}\)/uncertified with certified Poisson and keeps the no-binomial-size check | Strengthening. The independent grid and corner close the escape. |
| C++ all-free \((8,8,9,9)\) changes uncertified/grid-budget work to certified/zero work and keeps finite likelihood | Strengthening for this fit. It removes the exercised grid-work exhaustion assertion. The surviving \((0,100001)\) test checks the large-observation preflight and an uncertified witness. It exercises a different guard. |
| C++ structured stop replaces an infinite upper bound by a finite upper bound within \(10^{-10}\) of the face value | Strengthening. It retains the model, finite face value and witness count. The new assertions check the upper endpoint relative to the reported face value. |
| C++ held \(k\) or \(m=5\) replaces two successful finite estimates by two certified limits and size-5 coefficients | Strengthening of the outcome. The likelihood symmetry check now compares face heights. The reconstructed urn witness check and held-count check survive for the held-\(m\) candidate. The held-\(k\) finite witness is no longer checked. |
| R saturated positive pair changes \(\texttt{unique=NA}\), null set and \(\texttt{candidates}\) to known multiplicity, a typed set and \(\texttt{maximizers}\) | Strengthening. Two rows, swapped designs, population, likelihood and holds remain checked. The new message, print and summary assert nonuniqueness. Dropping the literal symmetry reason weakens only the wording check. |
| R \((0,1)\) all-free replaces the false flag with certification, known multiplicity and two count-ratio pieces | Strengthening. The R assertion checks the piece forms. C++ adds specific membership and exclusion. |
| R all-free spread and held-\(k=5\) spread replace the false flag with \(\texttt{Use mlpois}\) and \(\texttt{Use mlbinom}\) errors | Strengthening for these mathematically proved outcomes. The R checks only the message. |
| R \((8,8,9,9)\), held \(N=10000\) binary, and held \(k=100001\) binary flip certification | Strengthening. The original large-spread false-flag control remains. |
| R seeded held-\(N\) comparison replaces unknown uniqueness and candidates with known multiplicity and maximizers | Strengthening for nondeterministic fits. Equivalent for deterministic fits already requiring the same evidence. Row count, holds and likelihood checks remain. |
| R held-\(N\) diagonal case replaces unknown uniqueness and candidate orbits with known multiplicity and exactly the two expected canonical orbits | Strengthening. The likelihood assertion is unchanged. |
| JS held-\(k\) balanced spread now checks named certified binomial, finite limit likelihood, size 5, and recommendation | Strengthening for this fit. |
| JS moves \(\texttt{Ok}\), no-error, false-certification and finite-likelihood checks to the all-free \((0,100001)\) case and drops the held coefficient check for fallback | Weakening of held-fallback coverage. The all-free case preserves flag transport coverage. The \(k=3\) fixture with frequencies \((1,9,3,3)\) is an independently proved replacement for a held-fallback check. |

[C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/test.cpp) · [R tests](../../../bindings/r/distributions/hyper/test.R) · [JavaScript tests](../../../bindings/js/fit-test.mjs) · [Exact spread and zero-slope references](2026-12-01-hyper-cert-review-data/results.json)

## Maximizing-set export

For reduced binary success share \(a/d\), the exact set is \((1,jd,ja)\) and \((ja,jd,1)\) for positive integers \(j\) subject to the count cap. Each \(\texttt{CountRatio}\) uses integer divisibility on its driver, fixes the other design at one and solves the population by integer multiplication. The union handles the common point when \(a=1,j=1\) and its near-cap membership tests reject neighboring off-lattice urns. With one design held at one, the surviving relation is correct and the sample-size representative belongs to it. Constant data retain the point-mass boxes. Finite winners are unique points or the full set of profile ties and reflections. A tied limiting face represents a height outside the finite urn parameter set, so it adds no element to the point set.

The payload has three pieces of four points. The synthetic probe accepted twelve equal points and refused thirteen, and refused seven canonical points that reflect to fourteen labeled winners. The refusal discards the whole attempted export. For a nonconstant finite candidate with a nonzero valid exploratory likelihood, the public fallback clears certification. The fallback currently uses numerical equality to zero as one exemption. The safe exemption is a structural proof of the point mass, without relying on a rounded grid height. The exact held-\(N\) search found up to four labeled winners. No ordinary sample with more than twelve isolated co-winners was found, so end-to-end overflow on a genuine histogram remains open.

[Set representation](../../../univariateML-cpp/include/cppunivariate/core/maximizer_set.hpp#L289) · [Finite export and fallback](../../../univariateML-cpp/include/cppunivariate/distributions/hyper/mle.hpp#L821) · [Capacity and membership probe](2026-12-01-hyper-cert-review-data/results.json)

## Runs and open cases

All runs were on the workstation. The exact requested \(\texttt{just test-changed master}\) completed once through \(\texttt{run4}\). The recipe selected all 87 families because the branch changes the JS test and the capability ledger. Native C++ passed 137/137. R development passed 38,648 assertions with zero failures, zero warnings and 157 skips. The WebAssembly build passed, and JavaScript passed 608/608. The scratch native and GCC 15 double-only runs used the same adversarial input and UBSan. The final probe runs took 7.64 and 8.12 seconds. The reference verification took 26.97 seconds with peak RSS 84,068 KiB. The supplemental WebAssembly reproductions also finished. The worktree lacks \(\texttt{site/node_modules}\).

The remaining six optional all-free references exhausted the independent 45,000-profile allowance. Their exact histograms and stopping coordinates are in the replay results. Sharper fixed-size population bounds or a residue-polynomial comparison are needed to close them. A practical generic equidispersion threshold and a natural finite tie with more than twelve isolated winners also remain open. For \((0,16)\), the reference establishes the disqualification of the returned urn. The global escape decision is separately established for the seven-observation reproducer. The coverage review named in the brief was read from revision 876e94e1 since its report is outside the reviewed branch's ancestry.

```sh
review=dev/research/evaluations/2026-12-01-hyper-cert-review-data
mkdir -p build/tmp build/scratch
export TMPDIR=$PWD/build/tmp JUST_TEMPDIR=$PWD/build/tmp XDG_RUNTIME_DIR=$PWD/build/tmp
/tmp/umvl-cpu/run4 just test-changed master
/tmp/umvl-cpu/run python3 "$review/review.py" --commands build/scratch/hyper-review.in
/tmp/umvl-cpu/run4 bash -eu -c '
  flags=(-std=c++17 -O2 -Wall -Wextra -IunivariateML-cpp/include -fsanitize=undefined -fno-sanitize-recover=undefined)
  c++ "${flags[@]}" "$1/probe.cpp" -o build/scratch/hyper-review-native
  c++ "${flags[@]}" -DBOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS "$1/probe.cpp" -o build/scratch/hyper-review-double
  for mode in native double; do
    "build/scratch/hyper-review-$mode" <build/scratch/hyper-review.in >"build/scratch/$mode.out"
  done
' bash "$review"
/tmp/umvl-cpu/run python3 "$review/review.py" build/scratch/native.out build/scratch/double.out --output "$review/results.json"
/tmp/umvl-cpu/run node "$review/wasm-probe.mjs" >"$review/wasm-results.json"
```

| Claim | Verdict | Evidence |
|---|---|---|
| Support limits, composition profiling and scalar population crossing | Correct | Exact support algebra, strict adjacent signs and held-mask reference. |
| Fixed-design population bound, all \(N'\ge N\) and equality to the binomial face | Correct | Falling-factorial proof, monotone correction and 184 strict equality-target examples. |
| Large-design \(Q-3A\log(1-M/S)\) cutoff | Correct | Uniform envelope and both urn and binomial evaluations. |
| Poisson rate bound \(U\) and positive-dispersion cutoff | Correct | Rate derivative, signed expansion, strict threshold and rational replay. |
| Equidispersion mathematics | Correct | Size-biased moment and rate bounds, independently proved Poisson fixtures. |
| Equidispersion route can close at default work | Wrong | Required threshold at least 301,989,888 versus preflight below 10,001,196. Use a sharper cutoff or a separate certificate. |
| Saturation, exact binomial histograms and only mixed-binary affine ties | Correct | Support and variance proofs, exact empirical ratios and root multisets. |
| Log enclosures, limbs, signed exponents and certificate integer guards | Correct | Error and carry bounds, 8,982 arithmetic and height checks per mode, two UBSan runs. |
| Certified urns, co-winners, uniqueness and escapes in the replay | Correct | All 4,214 certified outcomes per mode matched the exact reference. |
| Fallback respects a strict refutation already found | Wrong | \((0,16)\) in both modes and WebAssembly. Keep the comparison on budget exhaustion. |
| Near-cap exploratory support, ranking and reported height | Wrong | Infeasible one-observation \(\texttt{Ok}\), wrong labeled urns and \(+64\) log likelihood. Preserve exact support decisions and use stable complementary likelihoods. |
| Fallback witness model and coefficient names | Correct with a fix | Keep the core's named face and its coefficients in the binding candidate list. |
| New escape assertions and changed regression coverage | Correct with a fix | The escapes are proved. Restore held-fallback coverage and retain a genuine ledger-exhaustion check. |
| Binary relation union and finite point sets through twelve points | Correct | Exact divisibility, reflected set enumeration and capacity replay. |
| Genuine finite tie above twelve points | Unverified | The synthetic scan refuses export. A natural end-to-end fixture remains open. |
