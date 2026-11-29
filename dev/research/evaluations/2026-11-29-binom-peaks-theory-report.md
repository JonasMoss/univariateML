# How many peaks can the binomial size profile have?

TASK-591 · 29 November 2026 · baseline \(\texttt{81175ddbb}\)

- **Proved.** The all-free binomial size profile of a nonconstant underdispersed integer sample has at most two strict local maxima on the integer grid. Its continuous extension has at most three stationary points, counting multiplicity.
- **Certified numerically.** One zero, 3766 copies of 1999 and 150 copies of 2000 give two strict interior integer peaks, at 2001 and 2003. The latter is the unique global maximizer. The continuous profile has two strict interior maxima as well.
- **Certified numerically.** The smallest two-valued bimodal sample has 94 observations. There are two such histograms at that length, one \(0\) and 93 copies of \(54\), or one \(1\) and 93 copies of \(55\). No underdispersed sample with at most 20 observations is bimodal, even with unbounded count values.

Here \(X\) has the empirical law of the sample of length \(n\), \(m=\max X\), \(\mu=E X\), \(v=\operatorname{Var}(X)\) with divisor \(n\), and \(g=\mu-v>0\). Assume \(0<v<\mu<m\) throughout. The endpoint \(m\) counts as a strict integer peak if \(\ell(m)>\ell(m+1)\). An interior peak must strictly beat both neighbors. Write \(\Delta(z)=\ell(z+1)-\ell(z)\). The prior analysis supplies the log-gamma extension and its Poisson limit. Wang corrected the coefficient argument in DeRiggi's proposed unimodality proof, and the earlier project report gave counterexamples with an endpoint peak. [DeRiggi (1983)](https://www.tandfonline.com/doi/abs/10.1080/01621459.1983.10477949) · [Wang (1995), §5.3](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline) · [Project literature review](2026-11-29-prior-findings-report.md#1-unknown-size-binomial) · [Prior counterexamples](2026-11-29-binom-unimodal-report.md) · [Lean existence and finite comparison](../../lean/UnivariateML/Family/BinomialSize.lean) · [Lean Poisson cutoff and coefficient counterexample](../../lean/UnivariateML/Family/MC2Binomial.lean)

## 1. Uniform bound on peaks

**Proved.** Both \(\ell'\) and the real forward difference \(\Delta\) have at most three zeros on the feasible ray, counting multiplicity. If \(m\le\mu+1\), both have at most two. Section 4 identifies cases with at most one. The bound of three is sharp by Section 2.

**Sign-variation lemma.** If a nonzero integrable density \(f\) has at most \(r\) sign changes, ignoring zero intervals, then \(\int e^{tx}f(x)\,dx\) has at most \(r\) zeros, counting multiplicity, on any open interval where its exponential moments exist. For \(r=0\) the integral has strict constant sign. For \(r>0\), choose a separator \(a\) at a sign change. The derivative after multiplying the transform by \(e^{-ta}\) is the transform of \((x-a)f(x)\), times \(e^{-ta}\). The new density has one fewer sign change since its signs to the left of \(a\) are all reversed. The induction hypothesis and Rolle's theorem prove the claim. In applying Rolle's theorem to finitely many zeros with total multiplicity \(k\), the derivative has at least \(k-1\) zeros with multiplicity, including the reduced multiplicities at repeated zeros. Exponential moments on an open interval justify differentiation there by domination using two nearby arguments. The result also applies with \(e^{-tx}\), by reversing the transform argument.

**The two transforms.** For \(w_j=\Pr(X>j)\), the profile score \(s(z)=\ell'(z)/n\) is
\[
s(z)=\sum_{j=0}^{m-1}\frac{w_j}{z-j}-\int_0^\mu\frac{dx}{z-x}.
\]
Counting sign changes in this signed Stieltjes measure can cost a pair for each positive atom inside \([0,\mu]\). Instead, write each reciprocal as an exponential integral and sum the geometric series. The result is
\[
s(z)=\int_0^\infty e^{-zt}\frac{F(t)}{e^t-1}\,dt,\qquad
F(t)=E e^{tX}-\int_\mu^{\mu+1}e^{tx}\,dx+\int_0^1 e^{tx}\,dx-1.
\]
Indeed, the numerator of the atomic part after multiplication by \(e^t-1\) is \(E e^{tX}-1\), and the integral part gives \((e^{t\mu}-1)(e^t-1)/t\). Define the difference of survival functions
\[
K(x)=\Pr(X>x)+(1-x)_+-\min\{1,(\mu+1-x)_+\},\qquad x\ge0,
\]
and set \(K(x)=0\) for \(x<0\). For \(W(t)=\int e^{tx}K(x)\,dx\), the identity \(e^{ta}-1=t\int_0^a e^{tx}\,dx\) gives \(F(t)=tW(t)\). Integrating the score over the unit interval yields the second transform
\[
\frac{\Delta(z)}n=\int_0^\infty e^{-(z+1)t}W(t)\,dt
                 =\int\frac{K(x)}{z+1-x}\,dx.
\]
All transforms of \(K\) converge since it has compact support. In the score, \(F(t)\) grows at most as a constant times \(e^{\max(m,\mu+1)t}\) at infinity, so the score and difference formulas hold on the open interval \(z>\max(m-1,\mu)\), including \(z=m\). These bounds justify exchanging the integrals. The first two moments of \(K\) are
\[
W(0)=\int K(x)\,dx=0,\qquad W'(0)=\int xK(x)\,dx
     =\frac{E X^2 - (\mu^2+\mu+1/3)+1/3}{2}=-\frac g2 .
\]
The first identity follows by subtracting the means of the three survival functions. The second follows by integrating \(x\) under each survival function. Thus \(W\) has a simple zero at the origin.

**Sign count.** For \(0<x<\min(1,\mu)\), \(K(x)=\Pr(X>0)-x\) has at most one positive-to-negative change. For \(\mu<1\), on \((\mu,1)\) it is \(\Pr(X>0)-\mu\le0\), since the counts are nonnegative integers. For \(\mu\ge1\), on \((1,\mu)\) it is \(\Pr(X>x)-1\le0\). On \((\max(1,\mu),\mu+1)\), it rises with slope one between observation levels and can jump down at only one level, the integer \(c\) strictly between \(\mu\) and \(\mu+1\), when present. At the start of this interval \(K\) is nonpositive. Beyond \(\mu+1\) it equals the nonnegative survival function. A downward change from positive to negative at \(c\) can therefore add at most two changes, for a total of at most four. If \(m<\mu+1\), \(K\) ends negative just below \(\mu+1\), so the last rise to positive is absent and there are at most three changes. If \(m=\mu+1\), there is no integer in the open unit interval and there are at most two.

The lemma bounds the zeros of \(W\) on the real line by the sign changes of \(K\). One zero is already at \(t=0\). Therefore \(W\) on \(t>0\) has at most three sign changes, or two for \(m\le\mu+1\). The two Laplace transforms in \(z\), with positive factors \(t/(e^t-1)\) and \(e^{-t}\), inherit these bounds on their zeros by the same lemma.

**Signed tail.** Put \(P_k=\sum_j w_j j^k\). Subtract the constant and linear terms of \(1/(z-x)\) with exact remainder. Since \(\sum_j w_j=\mu\) and \(\sum_j w_j j=E[X(X-1)]/2\), this gives
\[
z^2 s(z)=-\frac g2+\sum_j\frac{w_jj^2}{z-j}-\int_0^\mu\frac{x^2}{z-x}\,dx.
\]
Consequently \(s(z)<0\) for \(z\ge T=m+\lceil 2P_2/g\rceil\). Indeed the right side is bounded by \(-g/2+P_2/(z-m+1)\), which is strictly negative there. When \(P_2=0\) use \(-g/2\) directly. The sharper upper bound
\[
-\frac g2+\frac{\max(0,P_2-\mu^3/3)}z+
             \frac{P_3}{z(z-m+1)}
\]
follows by writing \(j^2/(z-j)=j^2/z+j^3/[z(z-j)]\) and bounding the integral below by \(\mu^3/(3z)\). Its positive terms decrease with \(z\). Either bound also gives \(\Delta(N)<0\) on the certified integer tail. [Earlier signed-tail calculation](2026-11-29-binom-unimodal-report.md#profile-identities-and-certified-search-bounds)

**Integer consequences.** Three strict integer peaks require at least four crossings of \(\Delta\). Even if the first peak is at \(m\), their entering and leaving increments include the ordered signs \(-,+,-,+,-\). Two strict interior integer peaks require \(+,-,+,-\) and therefore cannot occur when \(m\le\mu+1\). The same counts apply to strict peaks of the continuous profile using the sign of its analytic score. There are at most two contiguous runs of maximizing integers, since departures from three runs and entries into the second and third would again give \(-,+,-,+,-\). There are at most four maximizing integers in total, since between each consecutive pair of equally high maximizers Rolle's theorem gives a distinct zero of \(\ell'\).

**Open.** Whether nonconstant co-winners occur, and which cardinalities and spacings can occur, remain open. The cap of four follows without a likelihood-equality exclusion. The theorem bounds the number of peaks but does not order their heights.

## 2. Two strict interior peaks

**Certified numerically.** For \(\{0^1,1999^{3766},2000^{150}\}\), \(\mu=7828234/3917\), \(v=15649504666/15342889>0\) and \(g=15013687912/15342889>0\). The following intervals enclose total log-likelihood increments.

| \(N\) | \(\Delta(N)\) |
|---:|---:|
| 2000 | \([0.1043351100757,\ 0.1043351100758]\) |
| 2001 | \([-0.0122534257656,\ -0.0122534257655]\) |
| 2002 | \([0.0488856966557,\ 0.0488856966558]\) |
| 2003 | \([-0.1279989606253,\ -0.1279989606252]\) |

**Proved from the certified signs.** The peaks at 2001 and 2003 are strict, and the endpoint is below 2001. The three crossings account for every zero of the real difference, so the difference is strictly negative after 2003. The sum \(\Delta(2001)+\Delta(2002)\) lies in \([0.0366322708901,\ 0.0366322708902]\), which gives the unique global size 2003. The mean-value theorem also gives ordered points with score signs \(+,-,+,-\), one in each open unit interval from 2000 through 2004. This uses all three possible score zeros. They are simple, and the two changes from positive to negative give strict interior continuous maxima. [Interval results](2026-11-29-binom-peaks-theory-data/results.json) · [Replay](2026-11-29-binom-peaks-theory-data/check.py)

**Open.** The least length of a sample with two strict interior integer peaks is unknown. Section 4 rules out every length through 20 and Section 3 rules out all two-valued samples.

## 3. Two-valued samples

**Proved.** Put \(h=b-a\), \(\pi=k/n\), \(d=b-\mu=\pi h\), and \(y=N-b\). If \(d\ge1\), the open interval \((\mu,\mu+1)\) contains no occupied level. The lower level is below \(\mu\) and the upper level is at or above \(\mu+1\). The sign count in Section 1 then gives at most one zero of either transform. When \(d<1\), the only possible shape with two strict peaks has an endpoint peak and one interior peak, and underdispersion holds automatically:
\[
g=b-d-d(h-d)\ \ge\ (1-d)(h-d)>0.
\]
Here \(c=b\) and \(c-\mu=d\). The test in Section 4 gives a strictly decreasing profile when \(2d\le1+\pi\). In particular this covers \(d\le1/2\) and \(h=1,\ d<1\).

**Exact region.** For \(u=y+1\) and \(t>1\) use
\[
A_d(u)=\int_0^1\log\!\left(1+\frac{d-r}{u}\right)dr,\qquad
B(t)=1+(t-1)\log(1-1/t).
\]
Both are elementary. With \(H(t)=t\log t\), \(A_d(u)=H(u+d)-H(u+d-1)-1-\log u\). The per-observation increment is
\[
I_y(b)=\frac{\Delta(b+y)}n
 = A_d(u)-\pi\log(1+h/u)+B(b+u).
\]
For the identity, the falling-factorial ratio at the adjacent sizes contributes \(\log(b+u)-E\log(u+b-X)\). With fixed-size profiled probability \(\mu/N\), the entropy difference adds \(\int_0^1[\log(u+d-r)-\log(b+u-r)]\,dr\), giving the formula. This derivation also gives the same increment for an arbitrary empirical law by replacing \(\pi\log(1+h/u)\) by \(E\log(1+(b-X)/u)\).

For fixed \(h,d\), \(I_y(b)\) strictly decreases to \(A_d(u)-\pi\log(1+h/u)\) as \(b\) increases, since \(B(t)=\int_0^1-\log(1-r/t)\,dr\) strictly decreases to zero. Define
\[
Y=\max\{2,\lceil 2P_2(h)/g_h\rceil\},
\]
where the moments are evaluated at \(b=h\), with levels \(0,h\) and the same weights. The score tail in Section 1 at \(b=h\) and shift monotonicity give \(I_y(b)<0\) for all \(y\ge Y\) and all \(b\ge h\). In \(h\ge2,\ 1/2<d<1\), the strict bimodality region is the union, over \(2\le r\le Y\), of the elementary inequalities
\[
I_0(b)<0,\qquad I_{r-1}(b)>0,\qquad I_r(b)<0 .
\]
Inside each such region the interior peak is \(b+r\). It wins, ties, or loses according to the sign of
\[
G_r(b)=\sum_{y=0}^{r-1}
     [A_d(y+1)-\pi\log(1+h/(y+1))]
       +r+H(b)-H(b+r)+\log\frac{(b+r)!}{b!}.
\]
This is the per-observation height difference from \(b\) to \(b+r\), since the sum of \(B(b+y+1)\) telescopes to the last four terms. The inequalities are sufficient as well as necessary because they use both available roots and the tail is strictly negative. In particular the three signs exclude any other global candidate. For each fixed \(h,d,r\), the three signs intersect half-lines in \(b\), and \(G_r(b)\) strictly decreases with \(b\). The region with an interior winner is therefore given by adding \(G_r(b)>0\), with equality recording the exact tie locus. If \(I_0<0\) and the positive run instead ends in a zero followed by a negative increment, the interior peak consists of the two adjacent tied sizes there. The same \(G_r\) comparison applies using the smaller size when \(I_{r-1}>0,\ I_r=0,\ I_{r+1}<0\). The two-zero bound exhausts the possibilities for a second peak separated by lower sizes from the endpoint. At integer sizes, an equality can be evaluated by cross-multiplying the two rational profiled likelihoods. [Exact profile formula](2026-11-29-binom-unimodal-report.md#verdict)

**Asymptotic region.** If \(h\to\infty\), \(b\ge h\), and \(d\to d_*\in(0,1)\), then for each fixed \(y\), \(I_y(b)\to F_y(d_*)=A_{d_*}(y+1)\). The \(B\) term vanishes and the remaining correction is \(O(\log(h)/h)\) at fixed \(y\). For each \(y\), \(F_y\) is strictly increasing in \(d_*\), is negative at \(1/2\) by strict Jensen and is positive at \(1\). Its zero decreases to \(1/2\) as \(y\to\infty\). To see the monotonicity, \(uA_d(u)\) strictly increases in \(u\), since each differentiable integrand has derivative \(\log(1+s)-s/(1+s)\) for \(s=(d-r)/u\), which is nonnegative and vanishes only at \(s=0\). Expanding the logarithm gives \(A_d(u)=(d-1/2)/u+O(u^{-2})\), so every \(d>1/2\) eventually gives positive differences. The endpoint threshold \(d_0\) is the unique root of \((1+d_0)\log(1+d_0)-d_0\log d_0=1\). **Certified numerically**, \(0.542<d_0<0.543\).

- **Proved.** For \(d_*<1/2\) the integer profile eventually strictly decreases throughout. For \(d_*>d_0\) its endpoint increment is eventually positive and there is just one maximizing run, consisting of one size or an adjacent pair.
- **Proved.** For \(1/2<d_*<d_0\) there is eventually a strict endpoint peak and a separated interior peak, which can be flat on two adjacent sizes if an exact increment vanishes. The interior wins. Indeed \(F_0<0\), some fixed \(F_y>0\), and the positive \(1/y\) leading term makes the partial sums eventually positive. A finite partial sum with strict positive limit gives a later integer beating the endpoint for all sufficiently large \(h\). The fixed-\(y\) limit leaves the boundary sequences \(d_*=1/2\) and \(d_*=d_0\) to the exact inequalities.

**Certified numerically, minimum length 94.** For \(n\le94\) the necessary conditions reduce the search to \(h\ge2,\ 1/2<kh/n<1\), hence \(h\le(n-1)/k\). Reducing \(k/n\) leaves the same profile shape and height ordering, so a repeated proportion was covered at its smaller denominator. For each of 5971 reduced triples \((n,k,h)\), the limiting sign of \(I_0\) either rules out a strict endpoint peak or allows the least integer \(b_0\ge h\) with \(I_0(b_0)<0\) to be located by doubling and bisection. There are 2924 such least shifts. Every larger \(b\) only decreases \(I_y\) for each \(y\). The replay signs 8662 later increments below a certified tail at those least shifts, and the sole positive test is \((n,k,h,b_0,y)=(94,1,54,54,1)\).

The replay shortens the tail where possible. Jensen gives \(A_d(u)<(d-1/2)/u\) and \(\log(1+h/u)=\int_0^h(u+t)^{-1}dt\ge h/(u+h/2)\). Also \(B(t)\le 1/(2t)+1/[6t(t-1)]\le1/[2(t-1/2)]\) for \(t\ge2\), by bounding the terms after the first term of its series \(\sum_{j\ge1}1/[j(j+1)t^j]\). With \(s=b-1/2\), these give
\[
 I_y(b)<\frac1{2u}\left(\frac{dh}{u+h/2}-\frac{s}{u+s}\right).
\]
When \(s>dh\), the bracket is nonpositive for \(u\ge sh(d-1/2)/(s-dh)\). The rational score tail from Section 1 handles the rest. The largest tail offset used was 135. At \(n=94\), \(I_1\) stays positive at \(b=55\) and is negative at \(b=56\). Following monotonicity this leaves exactly the two histograms stated above. At \(b=54\), the strict peaks are 54 and 56, and the interior-minus-endpoint height is in \([-0.0129018479685,-0.0129018479684]\). At \(b=55\), the peaks are 55 and 57, with difference in \([-0.0432478194493,-0.0432478194492]\). Both endpoint wins are unique. Each comparison and exclusion uses interval arithmetic. [Coverage and interval values](2026-11-29-binom-peaks-theory-data/results.json) · [Replay](2026-11-29-binom-peaks-theory-data/check.py)

**Open.** Whether a two-valued sample ever gives exactly equal separated global peaks is unknown. The exact inequalities classify any given histogram including equality, while the asymptotic sign result applies only in the open ranges specified above.

## 4. Sufficient conditions and small samples

**Proved, counts near the mean.** If \(\mu\) is an integer, or if \(c=\lceil\mu\rceil\) with \(\delta=c-\mu\) fails
\[
\Pr(X<c)<\delta<\Pr(X\le c),
\]
then both \(\ell'\) and \(\Delta\) have at most one zero. Indeed there is no positive-to-negative sign change of \(K\) at \(c\). For \(c>1\) its left and right limits there are \(\delta-\Pr(X<c)\) and \(\delta-\Pr(X\le c)\), respectively. For \(c=1\) the left limit is \(\Pr(X>0)-\mu\le0\). With the downward change absent, \(K\) has at most two sign changes. Section 1 then gives the one-zero bound. In particular this covers noninteger means with no observation at their ceiling. A single zero together with the strict negative tail implies a decreasing profile or an increasing branch followed by a decreasing one, with at most one adjacent integer tie at the top.

**Proved, upper excesses.** If the strict count test does hold, define
\[
L=\delta-\Pr(X<c),\qquad R=\Pr(X\le c)-\delta,\qquad
J(x)=\int_x^\infty K(t)\,dt\quad(x\ge0).
\]
Extend \(J\) by zero for \(x<0\), using \(\int K=0\). Then
\[
J(c)=E(X-c)_+-\frac{(1-\delta)^2}{2},\qquad
J(c-L)=J(c)+\frac{L^2}{2}.
\]
The first formula integrates the survival functions over \(x\ge c\), where \(c\ge1\). The second integrates the linearly increasing positive piece of \(K\) on \((c-L,c)\), whose area is \(L^2/2\). After the jump, \(K\) is negative on \((c,c+R)\), followed by nonnegative values. In order, \(K\) has possible signs \(+,-,+,-,+\), with the middle positive piece ending at \(c\). Since \(J'=-K\), \(J\) starts at zero, is nonpositive until the initial decrease ends, has its next local maximum at \(c-L\), and its subsequent local minimum at \(c\). For \(x\ge c+R\), \(J\ge0\) by the nonnegative upper tail of \(K\). If \(J(c)\ge0\), the local minimum and all later values are nonnegative, giving at most one sign change. If \(J(c-L)\le0\), all earlier values are nonpositive, and \(J\) again has at most one sign change. Integrating by parts gives \(W(t)=t\int e^{tx}J(x)\,dx\). The sign-variation lemma twice, first for \(J\) and then for the transforms in \(z\), gives the one-zero bound whenever either inequality holds.

For \(c=m\), \(J\le0\) everywhere when \(J(c-L)\le0\), since there is no positive upper piece of \(K\), and \(J\) increases to zero after \(c\). If the strict count test fails with \(c=m\) and \(\mu+1>m\), \(K\) has just its initial nonnegative piece and its final nonpositive piece, giving \(J\le0\) as well. In each case \(J\) is nonzero because \(\int J=W'(0)=-g/2\). Thus the score and difference are strictly negative throughout. In particular \(m-\mu\le1/2\) forces strict decrease. In a two-valued sample with \(0<d<1\), \(L=d-\pi\) whenever the count test holds, so \(2d\le1+\pi\) gives \(L\le1-d\) and forces the same result.

**Proved, finite reduction by length alone.** For a sample outside both one-zero tests let \(q=\#\{X_i<c\}\), \(j=n(c-\mu)\), and \(A=\sum_i(X_i-c)_+\). Necessarily \(q<j\) and there are at most \(n-j-1\) observations strictly above \(c\). The two strict excess inequalities read
\[
2nA<(n-j)^2<2nA+(j-q)^2 .
\]
So \(A<n/2\), and the total deficit below \(c\) is \(A+j<n\). The second bound follows from \(A+j<(n-j)^2/(2n)+j=n/2+j^2/(2n)<n\). Thus at each fixed length there are finitely many relative histograms left, regardless of the absolute observation values. The replay enumerates them by partitioning \(A+j\) into \(q\) positive lower deficits and \(A\) into at most \(n-j-1\) positive upper excesses, filling the remaining positions with \(c\).

For a relative histogram let \(D=m-X\), \(d=E D\), and \(H_D=\max D\). The smallest translate \(b=m\) that is nonnegative and strictly underdispersed is \(b_0=\max(H_D,\lfloor d+v\rfloor+1)\), since \(g=b-d-v\). The score tail at \(b_0\) and the strict decrease of each fixed-offset increment in \(b\) exclude every larger offset at all translations. For each earlier offset \(y\) the replay determines the least \(b\ge b_0\) giving a strictly negative increment, or certifies that no such \(b\) exists using its limiting value. To exclude a negative increment followed by a positive one, it suffices at each \(y\) to test \(I_y\) at the smallest such \(b\) for all preceding offsets. A smaller \(b\) has no earlier negative increment, and a larger \(b\) can only decrease \(I_y\). This proves coverage of all shifts, including ones beyond the finite observations in the earlier sweeps.

**Certified numerically.** For \(2\le n\le20\) the replay checks 8522 remaining relative histograms and visits 106676 offsets below their certified tails. It finds no negative increment followed by a positive one. The others satisfy the proved one-zero criteria. Thus for any underdispersed integer sample of length at most 20 the integer profile is weakly unimodal, allowing equal neighboring values. This extends the earlier bounded-value sweeps in length and removes their cap on observations. Together with Section 3 it gives \(21\le n_{\min}\le94\) for unrestricted strict integer bimodality. [Replay and per-length coverage](2026-11-29-binom-peaks-theory-data/results.json) · [Earlier bounded-value sweeps](2026-11-29-binom-unimodal-report.md#sweep-coverage)

**Open.** The smallest bimodal sample over all histograms and a stronger general lower bound on its length remain unknown here. The finite reduction applies at each length, but the number of relative histograms grows with length.

## 5. What the fitter can use

**Proved.** After confirming \(g>0\), test the ceiling-of-mean inequalities in Section 4 with the count, sum and cumulative frequencies. In the remaining cases test the two excess inequalities using one more histogram sum, \(\sum_i(X_i-c)_+\). These are integer comparisons for integer observations. The fitter can verify the conditions without evaluating the likelihood or summing over all levels up to \(m\). If either one-zero criterion succeeds, \(\Delta\) is either negative throughout or changes from positive to negative at most once. A certified negative endpoint increment gives the unique endpoint maximizer. Otherwise, bracket the crossing by doubling or by using the rational signed tail and bisect on integer increments. A strict sign change between adjacent increments gives one maximizing size. An exactly zero increment at the falling crossing gives both adjacent sizes. The global branch-and-bound is unnecessary when these tests and the necessary signs close.

**Proved.** When \(m\le\mu+1\), a certified strictly positive endpoint increment also suffices for this search. The two-zero bound and the negative tail then allow only a single simple zero on the feasible ray, since a tangency adds at least two zeros or a second sign crossing contradicts the signs at the ends. If a later positive increment is found after a negative endpoint increment in this regime, that positive point and the negative tail bracket the sole falling crossing. Compare its integer peak, including any adjacent tie, with the endpoint. In the general regime, if four certified probes display \(+,-,+,-\), each of the two falling intervals can similarly be bisected and the resulting maxima compared. With three sign crossings already bracketed, no unprobed segment can contain a competing peak. Treat equality with exact comparisons or the existing unresolved-certificate path.

**Open.** Coverage on production histograms and numerical cost are unmeasured. An implementation would need checked integer accumulation for the gates and the existing margins for likelihood comparisons. Cases with insufficient signs or budget can use the current global cover and its uncertified fallback. The two-interior witness shows why an unconditional search that stops at the first downturn remains unsafe. [Current global certificate and fallback](2026-11-29-binom-scan-report.md#outcomes-and-work-budget)

## Proposed project wording

**Gap note**

> An underdispersed nonconstant integer sample has at most two strict local maxima of the fully profiled binomial size likelihood. Both can be interior. One zero, 3766 copies of 1999 and 150 copies of 2000 give strict integer peaks at 2001 and 2003, with 2003 the unique global size. The continuous score and the real forward difference each have at most three zeros, counting multiplicity. Two-valued samples can have an endpoint peak and one interior peak. The smallest such sample has 94 observations.

**Atlas, binom / all free / uniqueness**

> Keep the finite Poisson-cutoff argmax characterization, including the all-zero, constant and escape cases. For positive-variance underdispersed data the integer profile has at most two strict local maxima, at most two contiguous runs of co-winners and at most four maximizing sizes in total. Two strict interior local maxima can occur. The ceiling-of-mean and upper-excess tests identify cases with a single maximizing size or two adjacent equal maximizers. The existence of nonconstant distinct global co-winners and their possible spacing remain open.

[Gap note](../../roadmap/2026-11-29-binom-unimodality-gap.md) · [Atlas](../existence-atlas/atlas.csv)

## Replay

The workstation replay uses only Python's standard library. At each sampled integer offset, let \(D_i=b-X_i\), \(u=y+1\), \(z=b+y\), \(K_1=nu+\sum_i D_i\) and \(K_0=K_1-n\). The total increment is the exact linear form
\[
 K_1\log K_1-K_0\log K_0-n\log n-\sum_i\log(u+D_i)
                 +nz[\log z-\log(z+1)] .
\]
For the infinite-shift limit, the last term is replaced by \(-n\). The script encloses each integer logarithm with the correctly rounded 60-digit Decimal result and converts it to a binary grid of step \(2^{-100}\). The absolute Decimal rounding error is less than one grid unit, since every logarithm argument is positive and has at most 256 bits. Interval combinations and all tail inequalities then use exact integers and fractions. The replay raises an error for an unresolved sign. The archived run resolved every interval sign. [Replay source](2026-11-29-binom-peaks-theory-data/check.py) · [Archived output](2026-11-29-binom-peaks-theory-data/results.json)

~~~sh
d=dev/research/evaluations/2026-11-29-binom-peaks-theory-data
/tmp/umvl-cpu/run nice -n 10 python3 -B "$d/check.py"
~~~
