# Counterexamples to all-free binomial size-profile unimodality

TASK-577 · 29 November 2026 · baseline 19785e44850e587357cd3e28228a5da6acf6604e

## Verdict

**Counterexample, for integer and continuous size.** Take one zero and 177 copies of 100. The sample is strictly underdispersed, the integer profile has strict local maxima at \(N=100\) and \(N=103\), and \(103\) is the unique global maximizer. The increment signs on the entire feasible ray are \(-,+,+,-,-,\ldots\). With one more copy of 100, the strict **interior** local maximum is at \(102\), and it loses to \(100\). The log-gamma profiles of both samples have a strict one-sided maximum at the feasible endpoint, then a local minimum and an interior maximum. [Witness certificates](2026-11-29-binom-unimodal-data/witness.json)

Write \(n\) for the number of observations, \(m=\max_i x_i\), \(\mu=\bar x\), \(v=n^{-1}\sum_i(x_i-\mu)^2\), and \(g=\mu-v\). Both samples satisfy \(0<v<\mu<m\). For one zero and \(n-1\) copies of 100, \(v=\mu(100/n)\). The following intervals enclose **total** log-likelihood increments \(\ell(N+1)-\ell(N)\). The means and variances are exact.

| \(n\) | \(\mu\) | \(v\) | \(\Delta(100)\) | \(\Delta(101)\) | \(\Delta(102)\) | \(\Delta(103)\) |
|---:|---:|---:|---:|---:|---:|---:|
| 178 | \(8850/89\) | \(442500/7921\) | \([-0.12683065,-0.12683064]\) | \([0.58397035,0.58397036]\) | \([0.16262763,0.16262764]\) | \([-0.12220033,-0.12220032]\) |
| 179 | \(17800/179\) | \(1780000/32041\) | \([-0.67703351,-0.67703350]\) | \([0.33110160,0.33110161]\) | \([-0.00183350,-0.00183349]\) | \([-0.24365486,-0.24365485]\) |

For \(n=178\), the remaining increments are negative and \(\ell(103)-\ell(100)\in[0.61976733,0.61976735]\). The unique fitted pair is \((103,8850/9167)\). For \(n=179\), the remaining increments are negative and \(\ell(102)-\ell(100)\in[-0.34593191,-0.34593189]\). The unique fitted pair is \((100,178/179)\). An independent check cross-multiplies the full profiled binomial likelihoods as exact rationals. At feasible integer \(N\), with \(S=\sum_i x_i\), that likelihood is
\[
\frac{S^S(nN-S)^{nN-S}}{(nN)^{nN}}\prod_i\binom{N}{x_i}.
\]
This check agrees on the witness increments and on the ordering of both pairs of peaks. The first witness also shows the consequence for the current fitter by inspection. Its bracket starts at \(100\) and exits immediately on the negative increment there, returning size \(100\) with the singleton flag. Both sizes \(100\) and \(103\) pass the atlas neighbor test. [Fitter search and flag](../../../univariateML-cpp/include/cppunivariate/distributions/binom/mle.hpp#L512) · [Witness replay](2026-11-29-binom-unimodal-data/check.py)

## Profile identities and certified search bounds

**Proved.** Write \(h(t)=t\log t\), \(c_j=\#\{i:x_i>j\}\), \(w_j=c_j/n\), and \(r=m-1\). The falling-factorial identity for the gamma ratio holds for real \(z\ge m\) because the observations are integers. At fixed \(z\), \(p=\mu/z\) gives the profile. Up to a constant in \(z\), it is
\[
\ell(z)=\sum_{j=0}^{r}c_j\log(z-j)+n[h(z-\mu)-h(z)].
\]
The forward difference of the first sum telescopes to \(\sum_i\log[(z+1)/(z+1-x_i)]\). The derivative is
\[
\ell'(z)/n=\sum_{j=0}^{r}\frac{w_j}{z-j}
             +\log(1-\mu/z)
          =\sum_{j=0}^{r}\frac{w_j}{z-j}
             -\int_0^\mu\frac{du}{z-u}.
\]
Here \(m>\mu\) by nonconstancy, so the formulas also apply at the feasible endpoint.

The Poisson difference is
\[
\ell(z)-\ell_{\mathrm{Pois}}
 =\sum_{j=0}^{r}c_j\log(1-j/z)+n\{\mu+(z-\mu)\log(1-\mu/z)\}.
\]
The sum is nonpositive and \(\log(1-\mu/z)\le-\mu/z\), so \(\ell(z)-\ell_{\mathrm{Pois}}\le n\mu^2/z\). With any integer witness \(A\ge m\) and \(d=\ell(A)-\ell_{\mathrm{Pois}}>0\), the cutoff in Lean is
\[
C=\max\!\left(A+1,\ \left\lceil\max\!\left(\mu,\frac{n\mu^2}{d}\right)\right\rceil+1\right).
\]
At \(N\ge C\) the profile is strictly below \(\ell(A)\), hence the global argmax is the argmax over \(m\le N<C\). In the two witnesses, \(A=100\) gives \(d\) in \([52.17882631631201,52.17882631631203]\) and \([54.84095771819938,54.84095771819940]\), respectively, and the resulting exact cutoffs are \(33733\) and \(32278\). [Lean finite comparison](../../lean/UnivariateML/Family/MC2Binomial.lean#L53) · [Witness intervals](2026-11-29-binom-unimodal-data/witness.json)

**Proved negative tail.** The Poisson height comparison gives the global search domain. To rule out late sign reversals, let \(P_k=\sum_j w_j j^k\). Expanding \(1/(z-u)\) through its linear term with exact remainder gives
\[
H(z):=z^2\ell'(z)/n
   =-\frac g2+\sum_{j=0}^{r}\frac{w_j j^2}{z-j}
                -\int_0^\mu\frac{u^2}{z-u}\,du,
\]
since \(\sum_j w_j=\mu\) and \(\sum_j w_j j=(v+\mu^2-\mu)/2\). The atomic sum is at most \(P_2/z+P_3/[z(z-r)]\), and the integral is at least \(\mu^3/(3z)\). Thus
\[
H(z)\le-\frac g2+\frac{\max(0,P_2-\mu^3/3)}{z}
                    +\frac{P_3}{z(z-r)}.
\]
The positive terms decrease in \(z\), so an integer \(T\ge m\) at which the right side is strictly negative certifies \(\ell'(z)<0\) for all \(z\ge T\) and \(\Delta(N)<0\) for every \(N\ge T\). For the two witnesses the check uses \(T=1109\) and \(T=1105\). Every preceding integer increment was independently enclosed by evaluating the increment identity with interval arithmetic.

For the sweeps, a rational upper bound on the Poisson cutoff gives a common method for covering it sample by sample. The log series gives
\[
\frac{\ell(z)-\ell_{\mathrm{Pois}}}{n}
 \ \ge\ \frac{g}{2z}-\frac{P_2}{2z(z-r)}.
\]
Indeed, the entropy term is at least \(\mu^2/(2z)\) per observation and the atomic log remainder after its linear term has magnitude at most \(P_2/[2z(z-r)]\). Choose \(A=\max(m,r+\lceil2P_2/g\rceil)\). Then \(d\ge ng/(4A)\) and
\[
 C\le C_+=\max\!\left(A+1,\left\lceil\max\!\left(\mu,\frac{4A\mu^2}{g}\right)\right\rceil+1\right).
\]
The check certifies each integer below \(T\) and uses the signed-tail bound for every \(N\ge T\), including the part through \(C_+\). The strict tail also supplies the smaller candidate search domain \(m\le N\le T\).

## Continuous-size evidence

**Certified.** In both witnesses \(\ell'(100)<0\), \(\ell'(101)>0\), and \(\ell'(103)<0\). Interval subdivision isolates exactly two roots over the full feasible ray. The table gives enclosing decimal intervals rounded outward from the rational brackets in the data.

| \(n\) | Local minimum | Interior local maximum |
|---:|---:|---:|
| 178 | \([100.3387,100.3542]\) | \([102.9868,103.0023]\) |
| 179 | \([100.5060,100.5214]\) | \([102.4689,102.4843]\) |

For the subdivision, both positive terms forming the difference in \(H\), namely the atomic sum and the integral, are decreasing functions of \(z\). Their negative derivatives are also decreasing. Separate endpoint enclosures therefore give interval bounds for \(H\) and \(H'\) on a box. A bound excluding zero for \(H\) closes the box. A strict sign for \(H'\) gives at most one root and opposing endpoint signs give existence. A mean-value bound from the left endpoint can also exclude zero. The atomic endpoint sums are enclosed by integer division on a \(2^{-100}\) grid, and the log terms by 45-digit interval arithmetic.

An independent bound on the continuous root count comes from
\[
\ell''(z)=\frac{n\mu}{z(z-\mu)}-\sum_{j=0}^{r}\frac{c_j}{(z-j)^2}.
\]
Multiplying by the positive denominator \(z(nz-S)\prod_{j=0}^{r}(z-j)^2\) yields an integer polynomial in \(t=z-m\). Descartes' rule bounds its roots on \(t>0\) by the number of coefficient sign variations. Both witnesses give two variations. Three distinct roots of \(\ell'\) would require two roots of \(\ell''\) between them and another after the last root, since \(\ell'\) eventually becomes negative and approaches zero from below. The three certified score signs therefore give exactly two interior stationary points. For \(n=178\) the interior maximum wins on the continuous ray as well, because even its integer competitor \(z=103\) beats the endpoint. [Continuous root certificates and exact polynomial check](2026-11-29-binom-unimodal-data/witness.json)

**Transfer to integers.** A strictly increasing continuous branch followed by a strictly decreasing branch would sign every unit interval lying wholly within a branch. Only the interval containing the real mode in its interior could have either sign or equality. Consequently the integer maximizer would be unique or two adjacent sizes would tie. A continuous plateau would require separate treatment, but this analytic profile has a strictly decreasing tail and has no flat interval. Conversely, a minimum and maximum of the real profile can occur too close together to produce a recovered rise on the integer grid.

## Sweep coverage

The two exhaustive sweeps examined all multisets in their stated ranges with the exact integer filter \(n^2g=(\sum_i x_i)^2+n(\sum_i x_i-\sum_i x_i^2)>0\) and excluded constants. At \(n=1\) no sample has positive variance. Elapsed times are from final workstation runs through the single-slot wrapper.

| Region or replay | Multisets generated | Underdispersed checked | Integer reversals | Continuous reversals | Seconds |
|---|---:|---:|---:|---:|---:|
| \(2\le n\le8,\ 0\le x_i\le20\) | 4,292,123 | 247,506 | 0 | 0 | 275.1 |
| \(n=9,\ 0\le x_i\le12\) | 293,930 | 42,000 | 0 | 0 | 27.5 |
| Targeted panel | | 1,153 | 80 | 231 | 107.1 |
| Main witness and formula checks | | 2 | 2 | 2 | 3.6 |
| Independent rational replay of targeted reversals | | 80 | 80 | | 176.3 |

The targeted panel included 14 samples already in the exhaustive sweeps. The witness and replay rows reuse panel samples. In total the sweeps certified 290,645 distinct underdispersed multisets. The panel ranged over \(2\le n\le1001\) and \(0\le x_i\le250\). It included two levels with one rare observation, two separated clusters with the upper cluster on two levels, the underdispersed members of the radius-two \(\ell^1\) neighborhood of Wang's sorted sample, and samples with \(b\) zeros among \(bm+1\) observations and all other observations at \(m\). The latter construction gives \(g=\mu/(bm+1)\). With four zeros and 997 copies of 250, the increment is positive through \(N=83124\) and negative from \(83125\), which certifies the unique maximizing size \(83125\). [Exhaustive counts and results](2026-11-29-binom-unimodal-data/exhaustive.json) · [Size-nine extension](2026-11-29-binom-unimodal-data/n9.json) · [Target histograms and sign runs](2026-11-29-binom-unimodal-data/targets.json)

The exhaustive integer checks directly enclosed 54,807,454 increments below their signed tails. The calculation writes the increment as a signed integer linear combination of logs of positive integers. It encloses each log on a \(2^{-56}\) grid from the correctly rounded 32-digit Decimal logarithm, with a safety allowance before truncation and a four-unit interval width per log. Integer accumulation uses unsigned 64-bit modular arithmetic. The final center and error bounds fit in signed 64 bits, which follows from \(-n\log(nm)\le\Delta(N)\le n\log(m+1)\) and the checked error allowance. The 338,069 intervals containing zero at this first pass were recomputed with 45-digit interval arithmetic. All resolved. In the targeted panel, score enclosures sign the integral over each unit interval outside root brackets. Direct 45-digit interval calculations signed the 999 other unit intervals below the tail. There were zero unresolved integer increments and zero unresolved continuous boxes in the final runs.

For the exhaustive continuous checks, at most one sign variation of the exact derivative numerator sufficed for every \(n\le8\) sample and all but four \(n=9\) samples. In the at-most-one case \(\ell'\) either increases throughout, or decreases and then increases, because \(\ell''(z)>0\) eventually by \(\ell''(z)=ng/z^3+O(z^{-4})\). The increasing branch is strictly negative because \(\ell'\to0\), so a negative-to-positive score reversal is impossible. Interval subdivision covered the four remaining cases and all targeted samples.

Every targeted integer reversal had the run pattern \(-,+,-\). A separate replay rechecked 293 endpoint or transition increments by exact rational likelihood comparison and compared the two peaks in each of the 80 profiles. The interior peak won in 39 cases and the endpoint in 41. All peak comparisons were strict. The smallest sample length among the targeted integer reversals was 103, for one \(1\) and 102 copies of \(60\). It has local maxima at \(60\) and \(62\), with \(62\) higher. The continuous reversals all had the score pattern \(-,+,-\). [Independent rational replay and interval table](2026-11-29-binom-unimodal-data/verified-reversals.json)

Reproduce from the worktree root with the installed NumPy and mpmath. These commands use one slot each and run in the foreground.

~~~sh
d=dev/research/evaluations/2026-11-29-binom-unimodal-data
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/check.py" exhaustive --output "$d/exhaustive.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/check.py" exhaustive --min-n 9 --max-n 9 --max-x 12 --output "$d/n9.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/check.py" witness --output "$d/witness.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/check.py" targets --output "$d/targets.json"
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/verify_reversals.py"
~~~

## A family of counterexamples and the coefficient gap

**Proved with certified constants.** Put one observation at zero and \(n-1\) at \(m\), with \(m/n=d\in(0,1)\). Then \(\mu=m-d\) and \(v=\mu d<\mu\). For fixed integer \(y\ge0\), the telescoped increment is
\[
\frac{\Delta(m+y)}{n}
 = h(y+1+d)-h(y+d)-\log(y+1)
   -(m+y)\log\!\left(1+\frac1{m+y}\right)
   -\frac1n\log\!\left(\frac{m+y+1}{y+1}\right).
\]
Along \(m=53k,\ n=100k\), this tends to \(F_y(d)=h(y+1+d)-h(y+d)-1-\log(y+1)\) with \(d=53/100\). The certified limits at \(y=0,1\) lie in \([-0.01285488044029,-0.01285488044027]\) and \([0.00458802020215,0.00458802020217]\). Thus for all sufficiently large \(k\) the first two increments have signs \(-,+\), and underdispersion gives a later negative tail. Moreover \(F_y(d)=(d-1/2)/(y+1)+O(y^{-2})\), by integrating \(\log((y+d+t)/(y+1))\) for \(0\le t\le1\). Its partial sums eventually become positive. Taking one such finite partial sum and applying convergence proves the strict endpoint peak loses to a feasible later size for all sufficiently large \(k\). [Certified limit values](2026-11-29-binom-unimodal-data/witness.json)

DeRiggi's 1983 abstract claims at most one finite score root. Wang's Example 5.3.1 refutes the coefficient implication in its proof. In the score expansion in \(1/z\), the coefficient at order \(j\) is \(\sum_a w_a a^{j-1}-\mu^j/j\). The opposite signs at orders 20 and 21 alone give no score signs at feasible \(z\), because the score evaluates the entire weighted series. For Wang's \((1,4,4,4)\) the certified score and increments are strictly negative on their entire feasible rays. Wang also gives a separate finite upper bound for the ordinary size estimate in §5.4 and describes a gap in the argument reported by Olkin, Petkau and Zidek. Gupta, Nguyen and Wang's 1999 examples concern the conditional and beta-binomial likelihoods. [DeRiggi abstract](https://www.tandfonline.com/doi/abs/10.1080/01621459.1983.10477949) · [Wang dissertation, §§5.3–5.4](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline) · [Olkin, Petkau and Zidek report record](https://statistics.stanford.edu/technical-reports/comparison-n-estimators-binomial-distribution) · [Gupta, Nguyen and Wang abstract](https://onlinelibrary.wiley.com/doi/10.2307/3316115) · [Lean coefficient signs](../../lean/UnivariateML/Family/MC2Binomial.lean#L116)

**Open.** The number and spacing of distinct global co-winners for nonconstant underdispersed data remain open. The 80 profiles with two local peaks have distinct heights under exact comparison. A separated global tie would require both exact equality and dominance over the remaining finite candidates. The existence of two strict interior local maxima also remains open here. The targeted reversals all start at the feasible endpoint, and the per-sample Descartes calculation supplies no uniform bound on the number of interior roots.

## Proposed project wording

**Gap note**

> The integer and continuous all-free binomial size profiles can have two strict local maxima. With one zero and 177 copies of 100, the increment signs starting at 100 are \(-,+,+,-\) followed by a strictly decreasing tail. The unique global size is 103. A search stopping at the first nonpositive increment returns the lower endpoint 100 on this sample. Wang's coefficient counterexample explains the gap in DeRiggi's proof. The finite Poisson comparison still provides a global argmax characterization.

**Atlas, binom / all free / uniqueness**

> All-zero data maximize on the size-zero and probability-zero axes. A positive constant \(m\) gives the single winner \((m,1)\). For other positive-mean data, the maximizing set is empty if \(v\ge\mu\). When \(v<\mu\), take all sizes \(m\le N<C\) that attain the largest profiled likelihood and pair them with \(p=\mu/N\), using the strict Poisson-witness cutoff in \(\texttt{MC2Binomial.all\_free\_finite\_comparison}\). Integer likelihoods can be compared exactly as rationals. Local neighbor comparisons do not characterize the global set. The cardinality and adjacency of possible nonconstant co-winners remain open. Existing prime-power exclusions for adjacent equal heights still apply.

[Gap note](../../roadmap/2026-11-29-binom-unimodality-gap.md) · [Atlas](../existence-atlas/atlas.csv) · [Adjacent equality arithmetic](2026-11-27-uniq-discrete-math-report.md#binom-held-all-free)

The workstation's `just test-changed --no-long-double` selected zero families. The report's local links passed the targeted check. The repository-wide link checker reported 47 inherited broken links and 19 additional broken links in other files relative to its older retirement baseline.
