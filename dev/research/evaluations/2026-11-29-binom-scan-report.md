# Certifying the joint binomial size fit

TASK-577 · 29 November 2026 · baseline 19785e44850e587357cd3e28228a5da6acf6604e

The base fitter uses its existing increment search to propose an integer size. A separate comparison with the Poisson limit and a finite branch-and-bound scan establish the global maximum and, when every other size loses strictly, its uniqueness. The golden and all 200 seeded ordinary fits certified in both precision modes. All three stress samples with fitted sizes above \(10^6\) kept their search estimates with certification withdrawn. [Fitter](../../../univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp)

## Tail cutoff

Write \(n\) for sample size, \(M=\max_i x_i\), \(S=\sum_i x_i\), and \(\mu=S/n\). For the positive-mean nonconstant case, \(\mu<M\). For \(N\ge M\) the optimal probability is \(\mu/N\). The benchmark is the **total** Poisson log likelihood at rate \(\mu\), including the factorials,

\[
 \ell_P=\sum_i \left[x_i\log\mu-\mu-\log(x_i!)\right].
\]

Let \(h(t)=t+(1-t)\log(1-t)\). Expanding the binomial coefficient into a falling factorial and cancelling \(S\log N\) gives the exact identity

\[
 D(N)=\ell(N)-\ell_P=G(N)-L(N),\qquad
 G(N)=nN h(\mu/N),\qquad
 L(N)=-\sum_i\sum_{j=0}^{x_i-1}\log(1-j/N).
\]

The factorial terms cancel between the two full likelihoods. Since \(L(N)\ge0\) and \(\log(1-t)\le-t\), \(h(t)\le t^2\) and therefore

\[
 \ell(N)\le \ell_P+\frac{n\mu^2}{N}.
\]

This is the inequality in Lean's private lemma `MC2Binomial.profile_upper`, which uses the `BinomialSize.profile` with Poisson and factorial constants included. `MC2Binomial.all_free_finite_comparison` uses a strict witness \(A\) in the underdispersed case. Its exclusive cutoff is
\(C_{\mathrm{Lean}}=\max(A+1,\lceil\max(\mu,n\mu^2/D(A))\rceil+1)\).
The theorem identifies the full maximizing set of the sample likelihood with the image of the maximizing sizes below that cutoff under \(N\mapsto(N,\mu/N)\). Its other clauses cover all-zero data, constant positive data and nonattainment for positive means with variance at least the mean. [Lean comparison](../../lean/UnivariateML/Family/MC2Binomial.lean) · [Profile definitions](../../lean/UnivariateML/Family/BinomialSize.lean)

The implementation takes a computed lower bound \(d>0\) for \(D(A)\), where \(A\) is the bisection candidate. It scans through
\(C=\max(A,\lceil\operatorname{fl}(2S^2/(nd))\rceil)\), inclusive. The factor two covers upward sizing even after rounding in the products and divisions. For \(N>C\), \(n\mu^2/N<d\le D(A)\). Any later incumbent that strictly improves on \(A\) inherits this exclusion. A nonpositive lower bound or a cutoff beyond the supported consecutive integer range leaves the search estimate uncertified.

## Finite branch-and-bound scan

The proposed bound \(A(b)+F(a)\) is valid. Here \(A(N)=\sum_i\log\binom{N}{x_i}\) increases because each \(\log(N-j)\) increases. With \(t=\mu/N\),

\[
 F(N)=S\log(\mu/N)+(nN-S)\log(1-\mu/N),\qquad
 F'(N)=n\log(1-\mu/N)<0.
\]

In the derivative, the derivative of the first term is \(-S/N\) and the non-logarithmic derivative of the second term is \(S/N\). The implementation uses the stronger Poisson-normalized bound

\[
 \sup_{N\in[a,b]\cap\mathbb Z}D(N)\le G(a)-L(b).
\]

Indeed \(G'(N)=n[\log(1-\mu/N)+\mu/N]<0\) and each term of \(L\) decreases in \(N\). The two bounds differ by \(S\log(b/a)\) after translating both to Poisson-relative height, with the normalized bound the smaller one. A depth-first scan covers the two disjoint ranges on either side of the incumbent. An interval is pruned only when its upper bound is below the incumbent's lower bound. Otherwise it is split, or compared directly if it contains one size.

A strictly better singleton becomes the incumbent. The previous incumbent and any of its proved ties are then strictly worse. Pruning remains valid as the incumbent's lower bound increases. For other overlapping singleton comparisons the scan retains the largest unresolved upper bound, so a later improvement can settle those comparisons as well. With \([M,C]\) within the consecutive binary64 integer range, the pending stack needs at most 54 entries.

## Numerical comparison bounds

The cancellation-free increment and the existing fitted log-likelihood evaluator remain in the search and returned payload. The certificate compares Poisson-relative heights using the same falling-factorial and entropy decomposition, with explicit remainder bounds. It uses basic IEEE binary floating-point arithmetic, exact integer conversions in the guarded range, a correctly rounded fused multiply-add, and no library logarithm or log-gamma evaluation in the sign decisions. The assumptions exclude unsafe floating-point reassociation. The certificate runs only when \(N,S\) are within the consecutive binary64 integer range and \(n\le\mathrm{INT\_MAX}\). Summing nonnegative integer counts is exact when the running total stays in that range. The complementary fraction is formed from \(nN-S\) with one fused multiply-add, so it retains relative accuracy even when the fitted probability is close to one.

Let \(\epsilon\) be the extended working type's machine epsilon floored at \(2^{-78}\). A chain with \(r\) rounding factors has relative allowance \(r\epsilon/(1-r\epsilon)\). The implementation uses the following bounds around the computed quantities.

- For \(-\log(1-t)\) with \(t\le1/2\), use \(2\operatorname{atanh}(t/(2-t))\). Otherwise use binary range reduction of the separately computed \(q=1-t\) and \(2\operatorname{atanh}((1-f)/(1+f))\) on the mantissa \(f\in[1/2,1)\), with the exponent contribution in \(\log 2\). In both series the argument is at most \(1/3\) up to rounding. The relative omitted tail after 24 terms is at most \((1/3)^{48}/[49(1-1/9)]\), below \(2^{-81}\). The positive Horner evaluation has at most 50 rounding factors, including coefficient rounding and the evaluation of the squared argument. Perturbing the argument has relative sensitivity at most \(1/(1-r^2)\) at argument \(r\). For \(t\le1/2\), forming \(t/(2-t)\) adds at most \(8\epsilon\) to its relative error, including the divisions used for \(t\). In the other branch the error from \(q\) enters as an absolute logarithm error of at most \(5\epsilon\), with the exact log magnitude at least \(\log 2\) up to rounding. Rounding the constant \(\log 2\) and summing the nonnegative exponent contribution cost a further few ulps. The logarithm's relative error budget of \(96\epsilon\) covers either branch.
- For \(0<t\le1/16\), evaluate \(h(t)=\sum_{j\ge2}t^j/[j(j-1)]\) through degree 18. The omitted terms are at most \(t^{19}/[342(1-t)]\). Relative to the leading term this is below \(2^{-69}\). The code allows \((128\epsilon+2^{-69})|\widehat h|\), covering the positive polynomial, scaling to its \(t^2\) leading term and the rounded \(t\). Otherwise it uses \(t-q[-\log q]\), with error \(128\epsilon(t+q[-\log q])\) on the computed scale. This uses the magnitude of both operands even when the result cancels. Scaling to \(G\) propagates that error and adds \(16\epsilon|\widehat G|\).
- For each count \(x\le16\), sum the nonnegative loss terms directly. For larger counts take \(k=\min(x,N-16)\), and write the first \(k\) terms as
  \[
  N h(k/N)+\tfrac12\log(1-k/N)-R(N)+R(N-k),
  \]
  where \(R(z)\) is the Stirling correction to \(\log(z!)\). Both factorial arguments are at least 16. Use the terms through \(1/(1188z^9)\). The first omitted magnitude is \(691/(360360z^{11})\). Each correction's error allowance is twice the computed first omitted magnitude plus \(128\epsilon/z\), which covers forming its powers and evaluating the signed polynomial. Propagate these errors and the error for \(h\), then allow \(128\epsilon\) times the sum of the magnitudes of the main terms. At most 16 additional logarithms are summed directly, with \(128\epsilon\) times the sum of their magnitudes and that of the initial partial loss. Clamping the result to zero can only reduce its error. [Stirling expansion and real-argument error bound](https://dlmf.nist.gov/5.11#ii)
- Aggregate nonnegative losses over the histogram with exact integer frequencies. For \(u\) distinct counts the accumulation factor is \(8\epsilon(u+2)\). It covers the \(u\) products and additions, and rounding in the sum of the propagated allowances. At the final difference the code doubles the sum of the two operand allowances and adds \(16\epsilon(|\widehat G|+|\widehat L|)\), which also covers rounding in forming the two comparison endpoints. Pruning uses the upper endpoint alone. Moving the incumbent needs a candidate lower endpoint strictly above the incumbent upper endpoint.

An overlapping comparison gives no floating-point proof of equality. The exact check cancels \(S^S\) and the data factorials from the two positive rational likelihoods, then compares integer cross-products. It reduces common factors with gcd and reuses the held-probability check's 256-bit product with checked overflow. Overflow, a depleted comparison budget, or a maximizer set that cannot be stored leaves the comparison unresolved.

## Outcomes and work budget

| Result of comparison | Base fitter outcome |
|---|---|
| Every other size loses strictly | `Ok`, certified, singleton proved |
| Exact co-winners and every remaining size loses strictly | `Ok`, certified, known multiplicity with the existing maximizer set |
| Inconclusive face, interval, singleton or budget and original candidate survives | `Ok` at the bisection estimate, uncertified with unknown cardinality |
| Strictly better size found and the scan completes | `Ok` at the new incumbent with the certified cardinality |
| Strictly better size found and the scan remains inconclusive | Existing iteration-failure status because the original candidate has been refuted |
| The bisection itself fails | Existing search failure |

The certificate gets \(128\min(\texttt{maxit},100000)\) work units. The initial comparison and each interval or singleton evaluation debit one unit. The exact equality check also debits its factor visits and checked product multiplications from that ledger. The existing solver cap is separate. A larger user budget can therefore close an otherwise identical search, as with the size-136 fixture below.

## Held probability

For \(0<p<1\) held and integer \(N\ge M\), the continuous extension, up to a data-dependent constant, is \(A(N)+nN\log(1-p)\). Its second derivative is \(-\sum_i\sum_{j<x_i}(N-j)^{-2}\), strictly negative if any count is positive. On integers the same conclusion follows from the adjacent difference
\(n\log(1-p)-\sum_i\log(1-x_i/(N+1))\), strictly decreasing with limit \(n\log(1-p)<0\) for positive counts. Hence a resolved pair of adjacent signs proves the maximum and an exact zero can give at most two adjacent maximizing sizes. For all zeros the criterion is linear with negative slope and is maximized at zero. The endpoints \(p=0,1\) use the existing support and identification rules. The held-probability implementation needed no changes.

## Evidence and work counts

Profile evaluations count the first incumbent evaluation and every visited interval, with a two-endpoint bound counted as one evaluation. Exact product work can consume the remaining budget before that many profile evaluations have run. All these measurements are local on the workstation with GCC 15.2. The double-only column uses `BOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS`. [Replay source](2026-11-29-binom-scan-data/replay.cpp) · [Study source](2026-11-29-binom-scan-data/study.py) · [Full results](2026-11-29-binom-scan-data/results.json)

| Sample | Iterlim | Fitted size, native / double-only if different | Evaluations native / double-only | Certified in both |
|---|---:|---:|---:|---|
| Frozen binomial golden, \(n=500\) | 100 | 10 | 43 / 43 | Yes |
| \((2,6,6)\) | 100 | 13 | 101 / 101 | Yes |
| \((1,2,3,4,5)\) | 100 | 8 | 49 / 49 | Yes |
| \((1,3,3,4)\) | 100 | 4 | 16 / 16 | Yes |
| Wang's \((1,4,4,4)\) | 100 | 4 | 20 / 20 | Yes |
| One zero and twenty 20s | 11 | 136 | 1,408 / 1,408 | No |
| Same | 100 | 136 | 1,589 / 1,589 | Yes |
| One zero and one hundred 100s | 100 | 3,350 | 12,800 / 12,800 | No |
| Same | 1,000 | 3,350 | 40,715 / 40,715 | Yes |
| One zero and one thousand 1,000s | 100 | 333,500 | 12,696 / 7,487 | No |
| Five nearby counts starting at \(10^6\) | 100 | 1,000,023 | 12,800 / 12,800 | No |
| One zero and five thousand 5,000s | 100 | 8,334,166 / 8,333,985 | 1,864 / 1,798 | No |
| One zero and one million \(10^6\)s | 100 | 335,953,181,706 / 53,732,541,281 | 1 / 1 | No |

The three samples above \(10^6\) remained uncertified at `iterlim=1000` in both modes. The two smaller of those three used the full ledger, including exact product work. For the largest sample, the native incumbent has a Poisson advantage near \(7.50\times10^{-7}\). Even the exact unpadded cutoff from that witness exceeds \(10^{24}\). The binary64 candidate is below the Poisson height by \(1.96\times10^{-5}\) in the 80-digit replay. The 80-digit forward-increment search crosses at 333,333,500,000, providing independent evidence of the large-size search's loss of accuracy. Those are numerical comparisons. They do not establish global optimality of the high-precision crossing.

At \(n=80\), all 100 seeded draws from each of \(\operatorname{Binom}(10,1/2)\) and \(\operatorname{Binom}(30,1/2)\) produced finite certified fits in both modes. The respective median and maximum work counts were 45 and 103, and 147 and 259. An independent exact rational calculation compared sizes through 64 for all 894 nonconstant underdispersed sorted samples of length 2 through 6 with counts from 0 through 6. Both builds certified all 894 and each winner agreed with the exact comparisons. The bounded grid yielded zero exact co-winners and zero strict rises after a strict fall.

The only exercised incumbent upgrade was planted deliberately. Starting the scan at size 30 on \((2,6,6)\) ended at size 13 after 141 evaluations in both modes. This verifies the replacement path. Neither the study nor the existing fixtures yielded a second peak.

## Dossier and validation

The dossier replaces the unimodality claim with the Poisson-tail and finite-comparison certificate, cites DeRiggi alongside Wang's §5.3, and documents the certificate budget in the R control. The generated wrapper diff against the baseline dossier changes only binomial help prose, references and `iterlim` documentation. Generated R metadata was byte-identical. The golden was preserved. [Binomial dossier](../../../univariateML-cpp/include/cppunivariate/distributions/binom/README.md) · [Prior literature review](2026-11-29-prior-findings-report.md#1-unknown-size-binomial) · [Wang dissertation](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline)

Four doctest cases were appended for ordinary and golden singleton certification, a planted inferior incumbent, fallback when only the certificate runs out of work, and the large-size flag. Existing tests were preserved. [Binomial tests](../../../univariateML-cpp/include/cppunivariate/distributions/binom/test.cpp)

| Check | Workstation result |
|---|---|
| `just gen` | Passed. Inspected generated wrapper and metadata diffs against a scratch regeneration with the baseline dossier. |
| `just test-changed master --no-long-double` | Passed, including 9/9 C++ targets in each precision mode, 2,776 R assertions with zero failures or warnings and 14 skips, and 263/263 JS checks. |
| `just test-changed master` | Passed on the final native rebuild after the floating-point allowance cleanup. Native C++, R and JS counts matched the first run. |
| `just quality binom` | Passed. Symbolic and frozen golden log likelihood agreed exactly as doubles. Multistart oracle gap was \(7.96\times10^{-13}\). |
| Markdown link checker | Same baseline findings, with 47 inherited and 19 existing broken links classified as new against its historical reference. The job added no broken destinations. |
| `just site-check` | Site data and WASM preparation succeeded. Astro build blocked with exit 127 because `site/node_modules` is absent and `astro` is unavailable. |
| Singleton proof inventory | Reports one replaced marker in the binomial fitter. The required inventory change is listed below. |

## Open entries

- **Unimodality and exact joint ties.** The bounded exact replay found neither a second peak nor an exact tie. A general unimodality result, a counterexample with certified adjacent comparisons, and an exact positive-mean joint tie fixture remain open. The checked product can certify equality when it fits its representation and budget.
- **Large sizes.** The envelope can require too many singleton comparisons on nearly flat profiles. The tail cutoff can also exceed consecutive integer representation. Closing these cases would require a sharper tail bound, tighter intervals and an increment comparison that remains accurate after the first-order dispersion terms cancel.
- **Delegating modifiers.** The full-window branch of `tbinom_design_proposal` copies the base estimates and status but defaults the certification flag to true. The binomial reduction near the beginning of `zib_mle` also copies an estimate without transferring base certification or its maximizing set. These are outside the assigned base fitter files. Propagating the certificate and transforming any proved co-winner set into the route's coordinates are required for equivalent public claims. [Full-window delegate](../../../univariateML-cpp/include/cppunivariate/distributions/binom/tbinom_mle.hpp) · [Zero-inflation delegate](../../../univariateML-cpp/include/cppunivariate/distributions/binom/zib_mle.hpp)
- **Singleton registration.** Replace the all-free neighbor-guard row in `dev/validation/singleton-proof-sites.csv` with a second `result.singleton_proved=singleton_proved` site for the same file and point its evidence to the finite scan in this report. The first row with that expression already covers the held-probability branch.
- **Atlas wording.** “For a positive-mean underdispersed sample, a witness strictly above the matched Poisson likelihood gives an explicit finite cutoff. The joint maximizing set is the finite argmax mapped by \(p=\bar x/N\). A strict finite comparison proves a singleton for the observed sample. General unimodality and multiplicity remain open after the gap identified by Wang (1995, §5.3) in DeRiggi's (1983) argument.”
