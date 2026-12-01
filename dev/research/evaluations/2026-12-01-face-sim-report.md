# Escapes under Poisson and normal truth

## Main findings

**Both Student t fitters sometimes recommend the wrong limit.** On 44 of the 12,000 shared normal samples, both `mllst` and `mlstd` returned `use mlnorm` with `certified = FALSE` even though a finite t fit strictly improves on the normal likelihood. There were 2 such samples at $n=25$, 13 at $n=400$, and 29 at $n=1600$. Exact integer arithmetic on the binary64 observations establishes a positive normal-face profile derivative on every one. A direct base-R density evaluation gives a positive finite likelihood gain in every case. The largest witnessed $2\log\mathrm{LR}$ among these recommendations was 0.0005813 (seed 716968). [Exact derivative signs](2026-12-01-face-sim-data/exact-student-signs.csv) · [Finite witnesses](2026-12-01-face-sim-data/student-stops.csv)

A shorter reproducer is seed 706921. Both fitters recommend the normal. The largest likelihood lower bound on either certificate nomination grid occurs at $\nu=1000$ and is below the normal likelihood by about $8.06\times10^{-6}$. A feasible point at $\nu\approx1674$ gives $2\log\mathrm{LR}\approx0.000166$. The certificate's positive-derivative tail branch requires a prior positive witness. Here the grid supplies none, the certificate returns a tie, and the binding recommends the best retained candidate, the normal. This mechanism also prevents inferring consistency of the fitter's escape decisions from the cone limit. Under normal truth, the improving degrees of freedom on the interior branch are typically of order $\sqrt n$, while this nomination grid has a fixed upper endpoint. [Grid replay](2026-12-01-face-sim-data/inspection-706921.txt) · [Certificate source](../../../univariateML-cpp/include/cppunivariate/distributions/lst/certificate.hpp)

```r
library(univariateML)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(706921)
x <- rnorm(400)
tryCatch(mllst(x), error = identity)
tryCatch(mlstd(x), error = identity)
m <- mean(x)
s <- sqrt(mean((x - m)^2))
tau <- 0.000597364550939087
a <- s * exp(-tau)
2 * sum(dt((x - m) / a, df = 1 / tau, log = TRUE) - log(a) -
        dnorm(x, m, s, log = TRUE))
```

**The t fitters also stopped numerically on 362 calls across 183 distinct samples.** All were numerical evaluation errors and every one admits a finite likelihood witness above the normal fit. At $n=1600$ the two fitters each stopped on the same 84 samples (2.8%). For seed 716007, both all-free routines converge in nomination to $\nu\approx736.21$ but fail the root-box inclusion at stage 2. An independent likelihood evaluation gives a feasible $2\log\mathrm{LR}\approx0.004499$. The all-free dispatch returns the failed certificate without trying a fallback. Open implementation question: which enclosure or refinement in stable seam coordinates can justify the requested coefficient tolerance for these nominations? The stage is isolated for this sample. The replays establish likelihood improvement across the failure set, while global optimality and coefficient accuracy of the witnesses remain open. [Every numerical failure](2026-12-01-face-sim-data/failures.csv) · [Seeded replay](2026-12-01-face-sim-data/replay.R) · [Root-box inspection](2026-12-01-face-sim-data/inspection-716007.txt)

**The true boundary law agrees with the broad simulation pattern.** All 45,000 negative-binomial fits agreed with the exact escape criterion, with zero failures. At $n=25$, the simulated escape fractions for Poisson means 0.5, 2 and 10 were 0.6223, 0.6110 and 0.5990. The corresponding finite-sample calculations give 0.620723, 0.609017 and 0.596210. At $n=6400$ the fractions were 0.5137, 0.5090 and 0.4953. The observed proportions in all three LR tails increased from $n=25$ to $n=6400$ for each mean. At the largest size the empirical 10% tail ranged from 9.03% to 10.47%. [Exact finite-sample calculations](2026-12-01-face-sim-data/poisson-exact.csv)

**Under normal truth, the approach is from above for the mathematical t MLE.** The first correction is $+1.4658/\sqrt n$. The observed nonpositive-score fraction went from 0.6997 at $n=25$ to 0.5250 at $n=1600$. An independent score-only check at $n=6400$ gave 0.51532 (Monte Carlo SE 0.00224) against the first-order approximation 0.51832. The reported normal recommendations went from 0.7003 to 0.5347 through $n=1600$. Their apparent proximity to the theoretical approximation partly reflects the wrong recommendations. The observed Student LR tails are conservative at small sizes, and numerical failures leave materially wider ranges for the tails at $n=1600$. Another 12 `mlstd` calls at $n=25$ gave valid $t_2$ escapes with infinite standard deviation and a finite likelihood. [Large-sample score check](2026-12-01-face-sim-data/normal-score-6400.csv) · [Other escapes](2026-12-01-face-sim-data/other-escapes.csv)

**The nuisance limit depends on the scale coordinate.** The Poisson mean and both t locations have the limit-model normal law. The population SD in `mlstd` has that same property. The ordinary t scale in `mllst` has a nonnormal limit given by an independent normal minus a scaled positive part of a standard normal. At $n=1600$, the empirical scaled ordinary-scale error had mean −0.318, SD 0.839 and correlation −0.491 with the supplied LR, against limit-law targets −0.326, 0.853 and −0.512. In the population SD coordinate the corresponding empirical values were −0.020, 0.711 and −0.004, against targets 0, 0.707 and 0. [Numerical targets](2026-12-01-face-sim-data/limits.csv)

## Derivation

The parameter spaces below include the limiting laws for taking suprema. The recorded R outcomes use the public fitters' conventions for reporting those laws. The relevant all-free rows are `nbinom` with a Poisson face, `lst` with a normal face and the attained $\nu=1$ member, and `std` with normal and $t_2$ faces. [Existence atlas](../existence-atlas/atlas.csv) · [Negative binomial dossier](../../../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md) · [Location-scale t dossier](../../../univariateML-cpp/include/cppunivariate/distributions/lst/README.md) · [Mean/SD t dossier](../../../univariateML-cpp/include/cppunivariate/distributions/std/README.md)

### One nonnegative coordinate

Let $b$ be the free nuisance vector and $\tau\ge0$ the face coordinate. Write the per-observation information as
$$
 I=\begin{pmatrix}A&c\\ c^T&d\end{pmatrix},\qquad J=d-c^TA^{-1}c .
$$
In the local quadratic likelihood, the nuisance update for a fixed shape update $h$ is $A^{-1}(W_b-ch)$, where $(W_b,W_\tau)\sim N(0,I)$. Thus the efficient score $W_\tau-c^TA^{-1}W_b=\sqrt J Z$ is independent of $W_b$, and
$$
 \sqrt n\hat\tau\Rightarrow Z_+/\sqrt J,\qquad
 \sqrt n(\hat b-b_0)\Rightarrow A^{-1}W_b-A^{-1}c Z_+/\sqrt J,\qquad
 2\log\mathrm{LR}\Rightarrow Z_+^2 ,
$$
where $Z\sim N(0,1)$ and $Z_+=\max(Z,0)$. The LR limit is $\tfrac12\chi^2_0+\tfrac12\chi^2_1$. The face probability follows from the sign of the derivative at the restricted optimum once the global maximizer is localized in a strictly concave neighborhood. The sign converges after scaling to that of the efficient Gaussian score. An atom in the weak limit of $\sqrt n\hat\tau$ alone would be insufficient to prove convergence of the probability of exactly zero. [Chernoff (1954)](https://doi.org/10.1214/aoms/1177728725) · [Self and Liang (1987)](https://doi.org/10.1080/01621459.1987.10478472)

### Negative binomial at the Poisson face

Use mean $\mu>0$ and $\tau=1/\mathrm{size}$. The package's probability is $p=(1+\mu\tau)^{-1}$. For a count $x$ the log mass is
$$
 x\log\mu-\log(x!)+\sum_{j=0}^{x-1}\log(1+j\tau)
 -(1/\tau+x)\log(1+\mu\tau).
$$
Differentiating at $\tau=0$ gives the scores $(X-\mu)/\mu$ and $((X-\mu)^2-X)/2$. The Poisson factorial moments give
$$
 I=\operatorname{diag}(1/\mu,\mu^2/2).
$$
This is finite and positive definite for each tested mean. The mean is orthogonal to the face direction and is exactly $\bar X$ in the profile at every size. The closure fit has $\sqrt n(\hat\mu-\mu)\Rightarrow N(0,\mu)$ independently of the limiting shape and LR.

For localization, the sample mean lies in a positive compact interval with probability tending to one. As $\tau\to\infty$, the probability of a count equal to one, $\mu(1+\mu\tau)^{-1/\tau-1}$, goes to zero uniformly over that interval. A positive empirical frequency of ones thus excludes sufficiently large $\tau$. On the remaining compact set the log mass has a polynomial envelope in $x$, and the expected log mass has its unique maximum at the Poisson truth by the KL inequality and identifiability. Near zero, the log formula has continuous one-sided derivatives with polynomial envelopes, using $\log(1+a\tau)/\tau=\int_0^a (1+u\tau)^{-1}\,du$. Poisson moments control the likelihood expansion and the uniform Hessian law of large numbers.

Let $S=\sum_i X_i$ and $Q=\sum_i\binom{X_i}{2}$. With positive $S$, the dossier's population-divisor variance criterion is exactly $2nQ\le S^2$. The all-zero sample is an attained point mass. Conditional on $S=s$, the observations have the allocation law of $s$ independent balls in $n$ equally likely bins. An exact escape probability at every $n$ and $\mu$ is
$$
 e^{-n\mu}\sum_{s=1}^{\infty}\mu^s
 \sum_{q=0}^{\lfloor s^2/(2n)\rfloor}
 [z^s w^q]\left(\sum_{k\ge0}\frac{z^k w^{\binom{k}{2}}}{k!}\right)^n .
$$
The inner coefficients sum over ordered count allocations, including equality at the variance threshold. The numerical values above use an equivalent recursion for the joint mass of $(S,Q)$ at $n=25$. The omitted total-count mass has a Poisson Chernoff bound below $2\times10^{-15}$ in each cell. The decimal evaluation uses long-double arithmetic. [Recursion and truncation bound](2026-12-01-face-sim-data/poisson-exact.cpp)

### Student t at the normal face

Use $\tau=1/\nu$, location $m$, and ordinary t scale $s$. Write the local location coordinate as $(m-m_0)/s_0$ and the log-scale coordinate as $\eta=\log(s/s_0)$. For $Z=(X-m_0)/s_0\sim N(0,1)$, the three scores are
$$
 Z,\qquad H_2(Z)=Z^2-1,\qquad
 \frac{Z^4-2Z^2-1}{4}=H_2(Z)+\frac{H_4(Z)}4 ,
$$
where $H_4(z)=z^4-6z^2+3$. The unnormalized log kernel $-(1/\tau+1)\log(1+\tau z^2)/2$ has derivative $(z^4-2z^2)/4$ at zero. Normalization subtracts its normal expectation $1/4$. The normal Hermite moments yield
$$
 I_{\rm lst}=\begin{pmatrix}1&0&0\\0&2&2\\0&2&7/2\end{pmatrix},\qquad
 J=3/2 .
$$
The determinant is 3. In the `std` coordinate $\ell=\log(\mathrm{sd}/s_0)=\eta-\tfrac12\log(1-2\tau)=\eta+\tau+O(\tau^2)$, the fixed-$\ell$ shape score is $H_4/4$. Hence $I_{\rm std}=\operatorname{diag}(1,2,3/2)$ in these dimensionless coordinates.

With mutually independent $U\sim N(0,1)$, $V\sim N(0,1/2)$ and $Z\sim N(0,1)$, the joint limit of the scaled location error, scaled ordinary-scale error, scaled population-SD error and scaled shape is
$$
 \bigl(U,\ V-Z_+/\sqrt{3/2},\ V,\ Z_+/\sqrt{3/2}\bigr).
$$
The LR tends to $Z_+^2$. The two scale errors are in units of $s_0$ and are equivalent to the corresponding log-scale errors at first order. On the normal branch ordinary scale has the normal-model limit. Over both branches its limit has negative mean and is nonnormal.

For global localization in the ordinary-scale coordinates, `lst` uses $\nu\in[1,\infty]$ and the likelihood closure of `std` uses $\nu\in[2,\infty]$. The standardized log kernel is bounded above by $-\log(1+z^2/2)$ throughout both ranges. For $\nu\ge2$ this follows from monotonicity of $\nu\log(1+z^2/\nu)$, and for $1\le\nu\le2$ it follows directly. The normal also satisfies the bound. With probability $1-O(n^{-K})$ for each fixed $K$, more than half the empirical mass lies at distance at least some fixed $\epsilon>0$ from every possible location. To obtain this event, cover all intervals of width $2\epsilon$ by a finite mesh of larger intervals of normal probability less than $1/2$, including two tail bins, and apply concentration to their counts. Together with the scale term $-\log s$, the kernel bound then excludes sufficiently small $s$ uniformly in $m$ and $\nu$. It also excludes arbitrarily large scales and, for scales in a compact interval, arbitrarily distant locations, using the positive empirical fraction in a fixed bounded interval.

On the resulting compact set, the log density is continuous including $\tau=0$ and has an envelope $C(1+X^2)$. A finite cover and high-moment bounds on the pointwise moduli of continuity give uniform convergence at any fixed error threshold with failure probability $O(n^{-K})$. KL separation therefore localizes the global fit to any fixed neighborhood of the normal. On a sufficiently small neighborhood of the seam the log kernel and its derivatives have polynomial envelopes. For example, use the integral representation for $\log(1+\tau z^2)/\tau$. For differentiating the normalizer one can bound the unnormalized density by $(1+\delta z^2)^{-1/(2\delta)}$ on $0\le\tau\le\delta$ and choose $\delta$ small enough to integrate the required polynomial multiples. The negative expected Hessian at the truth is the information by differentiating normalization. Uniform convergence of the sample Hessian, by the same finite-cover argument, then gives local strict concavity with the stated high probability. The linear term in the log likelihood is $O_p(\sqrt n)$ and the local quadratic bound is of order $-n\|\theta-\theta_0\|^2$, yielding $\sqrt n$ localization and the uniform quadratic approximation used above.

### Direction of the t correction

With $s_N^2=n^{-1}\sum_i(X_i-\bar X)^2$ and $z_i=(X_i-\bar X)/s_N$, the exact restricted profile derivative is $n(\overline{z^4}-3)/4$ in both t parameterizations. In the preceding strictly concave neighborhood the normal wins exactly when this derivative is nonpositive. Outside the neighborhood, a negative derivative alone is insufficient, and the dossier records a counterexample. Global localization and local strict concavity make the probability difference $o(n^{-1/2})$ under normal truth. [Normal-seam expansion and counterexample](2026-11-04-t-cert-report.md)

To compute the first-order correction, affine-standardize the truth and write $A_j=n^{-1}\sum_i H_j(X_i)$ for $j=1,\dots,4$, with $H_1(x)=x$ and $H_3(x)=x^3-3x$. Expanding the centered fourth moment divided by the square of the empirical variance gives
$$
 \overline{z^4}-3=A_4-4A_1A_3-3A_2^2-2A_2A_4+O_p(n^{-3/2}).
$$
The Gaussian limit of the vector $\sqrt n A$ has independent coordinates with variances $1,2,6,24$. At $\sqrt n A_4=0$ the conditional mean of the quadratic term in these scaled coordinates is $-6$. The linear term has third moment $E[H_4(X)^3]=1728$, from the $H_4$ coefficient $72$ in $H_4^2$. The smooth-function Edgeworth expansion at zero includes both the conditional shift and the skewness term. The moment conditions hold by Gaussian integrability, and the joint Cramér condition follows from the oscillatory decay of nonconstant polynomial phases, uniform over unit coefficient directions. Thus
$$
 P(\text{normal face})
 =\tfrac12+\frac{\phi(0)}{\sqrt n}
       \left(\frac{6}{\sqrt{24}}+\frac{1728}{6\,24^{3/2}}\right)
       +o(n^{-1/2})
 =\tfrac12+\frac{3\sqrt3}{2\sqrt{\pi n}}+o(n^{-1/2}).
$$
The leading correction is positive. Its accuracy is visibly limited at $n=25$. [Bhattacharya and Ghosh (1978)](https://users.ssc.wisc.edu/~behansen/718/BhattacharyaGhosh1978.pdf)

## Simulation and interpretation

Each cell uses 3,000 independent samples, giving escape-frequency Monte Carlo SE at most 0.00913. The Poisson grid is $\mu\in\{0.5,2,10\}$ at $n=25,100,400,1600,6400$. The Student grid is $N(0,1)$ at $n=25,100,400,1600$, paired between `mllst` and `mlstd`. The full-fit $n=6400$ t cell was dropped. A 20-sample pilot took 71.8 seconds there, projecting about three hours for that cell alone. The score check at that size used 50,000 independent draws. The retained $n=1600$ pair of fitters took 2,010 seconds for its 3,000 samples. All runs were on the workstation.

The reference fits are `mlpois` and `mlnorm`. The tables assign LR zero to a reported focal escape and use the limit likelihood in the $t_2$ payload for the other escape. Among available LR values, the largest absolute discrepancy from independent base-R density evaluation was $2.94\times10^{-9}$, and no finite fit was worse than its normal or Poisson reference at the $10^{-8}$ LR threshold. The NB mean recovered from the two fitted coefficients differed from the Poisson mean by at most $3.78\times10^{-11}$. The recorded finite t fits all had positive face derivatives in this grid.

Tail probabilities use all $B=3000$ samples as the denominator. If $a$ available LRs exceed the cutoff and $f$ LRs are missing, the table shows $[a/B,(a+f)/B]$. These are missing-outcome bounds for the recorded procedure. The uncertified normal recommendations still contribute reported zeros. The QQ curves use available LR values and can be affected by the failure selection. The chi-bar reference cutoffs are $\Phi^{-1}(p)^2$ for $p=0.90,0.95,0.99$, with nominal exceedance probabilities 0.10, 0.05 and 0.01.

The nuisance summaries use $\sqrt n(\hat\mu-\mu)/\sqrt\mu$ for the Poisson mean, $\sqrt n\hat m$ for normal-truth locations, and $\sqrt n(\hat s-1)$ or $\sqrt n(\widehat{\mathrm{sd}}-1)$ for the two scales. On a normal or Poisson escape they use the corresponding restricted fit. They summarize available finite errors, so the `std` scale summary excludes the infinite SDs at $t_2$ as well as numerical stops. The empirical correlation and moments describe the retained data. Weak convergence alone does not imply moment convergence, particularly near the $t_2$ face. In the tables, truth 0 denotes $N(0,1)$.

![Likelihood-ratio QQ curves against the chi-bar mixture by truth and sample size. The atom at zero is retained.](2026-12-01-face-sim/lr-qq.png)

![Nuisance QQ curves against the respective limit laws. Sample colors follow the LR figure.](2026-12-01-face-sim/nuisance-qq.png)

## Escape outcomes

| Fitter | Truth | n | Normal/Poisson escape | Estimate | Other escape | Failure | Face frequency | MCSE | Nonpositive score | t correction |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| nbinom | 0.5 | 25 | 1867 | 1133 | 0 | 0 | 0.6223 | 0.0089 | 1867 | — |
| nbinom | 0.5 | 100 | 1779 | 1221 | 0 | 0 | 0.5930 | 0.0090 | 1779 | — |
| nbinom | 0.5 | 400 | 1659 | 1341 | 0 | 0 | 0.5530 | 0.0091 | 1659 | — |
| nbinom | 0.5 | 1600 | 1572 | 1428 | 0 | 0 | 0.5240 | 0.0091 | 1572 | — |
| nbinom | 0.5 | 6400 | 1541 | 1459 | 0 | 0 | 0.5137 | 0.0091 | 1541 | — |
| nbinom | 2 | 25 | 1833 | 1167 | 0 | 0 | 0.6110 | 0.0089 | 1833 | — |
| nbinom | 2 | 100 | 1664 | 1336 | 0 | 0 | 0.5547 | 0.0091 | 1664 | — |
| nbinom | 2 | 400 | 1614 | 1386 | 0 | 0 | 0.5380 | 0.0091 | 1614 | — |
| nbinom | 2 | 1600 | 1528 | 1472 | 0 | 0 | 0.5093 | 0.0091 | 1528 | — |
| nbinom | 2 | 6400 | 1527 | 1473 | 0 | 0 | 0.5090 | 0.0091 | 1527 | — |
| nbinom | 10 | 25 | 1797 | 1203 | 0 | 0 | 0.5990 | 0.0089 | 1797 | — |
| nbinom | 10 | 100 | 1616 | 1384 | 0 | 0 | 0.5387 | 0.0091 | 1616 | — |
| nbinom | 10 | 400 | 1618 | 1382 | 0 | 0 | 0.5393 | 0.0091 | 1618 | — |
| nbinom | 10 | 1600 | 1518 | 1482 | 0 | 0 | 0.5060 | 0.0091 | 1518 | — |
| nbinom | 10 | 6400 | 1486 | 1514 | 0 | 0 | 0.4953 | 0.0091 | 1486 | — |
| lst | 0 | 25 | 2101 | 888 | 0 | 11 | 0.7003 | 0.0084 | 2099 | 0.7932 |
| lst | 0 | 100 | 1894 | 1071 | 0 | 35 | 0.6313 | 0.0088 | 1894 | 0.6466 |
| lst | 0 | 400 | 1685 | 1264 | 0 | 51 | 0.5617 | 0.0091 | 1672 | 0.5733 |
| lst | 0 | 1600 | 1604 | 1312 | 0 | 84 | 0.5347 | 0.0091 | 1575 | 0.5366 |
| std | 0 | 25 | 2101 | 876 | 12 | 11 | 0.7003 | 0.0084 | 2099 | 0.7932 |
| std | 0 | 100 | 1894 | 1070 | 0 | 36 | 0.6313 | 0.0088 | 1894 | 0.6466 |
| std | 0 | 400 | 1685 | 1265 | 0 | 50 | 0.5617 | 0.0091 | 1672 | 0.5733 |
| std | 0 | 1600 | 1604 | 1312 | 0 | 84 | 0.5347 | 0.0091 | 1575 | 0.5366 |

## Likelihood-ratio tails

| Fitter | Truth | n | LR > 1.6424 | LR > 2.7055 | LR > 5.4119 |
| --- | --- | --- | --- | --- | --- |
| nbinom | 0.5 | 25 | 0.0583 | 0.0273 | 0.0057 |
| nbinom | 0.5 | 100 | 0.0680 | 0.0323 | 0.0053 |
| nbinom | 0.5 | 400 | 0.0847 | 0.0410 | 0.0090 |
| nbinom | 0.5 | 1600 | 0.0833 | 0.0383 | 0.0070 |
| nbinom | 0.5 | 6400 | 0.0903 | 0.0457 | 0.0083 |
| nbinom | 2 | 25 | 0.0680 | 0.0317 | 0.0050 |
| nbinom | 2 | 100 | 0.0847 | 0.0430 | 0.0110 |
| nbinom | 2 | 400 | 0.0833 | 0.0403 | 0.0057 |
| nbinom | 2 | 1600 | 0.0890 | 0.0400 | 0.0070 |
| nbinom | 2 | 6400 | 0.0990 | 0.0463 | 0.0060 |
| nbinom | 10 | 25 | 0.0543 | 0.0220 | 0.0053 |
| nbinom | 10 | 100 | 0.0920 | 0.0463 | 0.0080 |
| nbinom | 10 | 400 | 0.0877 | 0.0427 | 0.0087 |
| nbinom | 10 | 1600 | 0.0977 | 0.0500 | 0.0093 |
| nbinom | 10 | 6400 | 0.1047 | 0.0523 | 0.0117 |
| lst | 0 | 25 | 0.0533–0.0570 | 0.0233–0.0270 | 0.0053–0.0090 |
| lst | 0 | 100 | 0.0690–0.0807 | 0.0353–0.0470 | 0.0077–0.0193 |
| lst | 0 | 400 | 0.0840–0.1010 | 0.0387–0.0557 | 0.0090–0.0260 |
| lst | 0 | 1600 | 0.0790–0.1070 | 0.0397–0.0677 | 0.0067–0.0347 |
| std | 0 | 25 | 0.0533–0.0570 | 0.0230–0.0267 | 0.0050–0.0087 |
| std | 0 | 100 | 0.0690–0.0810 | 0.0353–0.0473 | 0.0077–0.0197 |
| std | 0 | 400 | 0.0840–0.1007 | 0.0387–0.0553 | 0.0090–0.0257 |
| std | 0 | 1600 | 0.0790–0.1070 | 0.0397–0.0677 | 0.0067–0.0347 |

## Scaled nuisance errors

| Fitter | Truth | n | Location mean | Location SD | Scale mean | Scale SD | Scale/LR correlation |
| --- | --- | --- | --- | --- | --- | --- | --- |
| nbinom | 0.5 | 25 | 0.0144 | 1.0049 | — | — | — |
| nbinom | 0.5 | 100 | 0.0166 | 0.9937 | — | — | — |
| nbinom | 0.5 | 400 | -0.0111 | 0.9739 | — | — | — |
| nbinom | 0.5 | 1600 | 0.0117 | 1.0072 | — | — | — |
| nbinom | 0.5 | 6400 | 0.0165 | 1.0017 | — | — | — |
| nbinom | 2 | 25 | -0.0182 | 0.9778 | — | — | — |
| nbinom | 2 | 100 | 0.0006 | 0.9933 | — | — | — |
| nbinom | 2 | 400 | -0.0027 | 0.9887 | — | — | — |
| nbinom | 2 | 1600 | 0.0065 | 1.0106 | — | — | — |
| nbinom | 2 | 6400 | -0.0181 | 1.0184 | — | — | — |
| nbinom | 10 | 25 | -0.0030 | 0.9974 | — | — | — |
| nbinom | 10 | 100 | 0.0075 | 1.0194 | — | — | — |
| nbinom | 10 | 400 | 0.0038 | 1.0080 | — | — | — |
| nbinom | 10 | 1600 | 0.0103 | 1.0215 | — | — | — |
| nbinom | 10 | 6400 | 0.0102 | 0.9874 | — | — | — |
| lst | 0 | 25 | -0.0153 | 0.9972 | -0.3728 | 0.8241 | -0.4958 |
| lst | 0 | 100 | 0.0042 | 1.0136 | -0.3363 | 0.8235 | -0.5148 |
| lst | 0 | 400 | -0.0346 | 1.0061 | -0.3080 | 0.8420 | -0.4835 |
| lst | 0 | 1600 | -0.0261 | 0.9918 | -0.3176 | 0.8395 | -0.4913 |
| std | 0 | 25 | -0.0153 | 0.9970 | -0.0640 | 0.8952 | 0.3072 |
| std | 0 | 100 | 0.0039 | 1.0136 | -0.0674 | 0.7010 | 0.0646 |
| std | 0 | 400 | -0.0339 | 1.0066 | -0.0159 | 0.7194 | 0.0240 |
| std | 0 | 1600 | -0.0263 | 0.9916 | -0.0196 | 0.7106 | -0.0042 |

## Reproduce and verify

Baseline `a47db991ade7e77b846a1ece5e04d6c42194cb0b`, R 4.6.1. The compressed rows retain one outcome per call, including seeds, certification flags, messages, coefficients and likelihoods. In the raw Student files, a stop other than the focal normal escape is initially recorded in the failure bucket. The audit recovers the $t_2$ payload and the summary moves those rows to the other-escape column. [Simulation script](2026-12-01-face-sim-data/simulate.R) · [Stop audit](2026-12-01-face-sim-data/check-stops.R) · [Tables and figures script](2026-12-01-face-sim-data/summarize.R) · [Paired discrepancies](2026-12-01-face-sim-data/student-disagreements.csv)

From the repository root:

```sh
D=dev/research/evaluations/2026-12-01-face-sim-data
mkdir -p build/tmp build/scratch build/face-lib "${D%-data}"
export TMPDIR="$PWD/build/tmp" JUST_TEMPDIR="$PWD/build/tmp"
export XDG_RUNTIME_DIR="$PWD/build/tmp" MAKEFLAGS=-j1
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
/tmp/umvl-cpu/run nice -n 10 sh -c 'just regen && R CMD INSTALL --library=build/face-lib univariateML-r'

/tmp/umvl-cpu/run nice -n 10 Rscript "$D/simulate.R" counts 3000 "$D"
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/simulate.R" normal 3000 "$D" 25,100,400,1600
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/score-check.R" "$D/normal-score-6400.csv"

/tmp/umvl-cpu/run nice -n 10 sh -c '
  g++ -std=c++17 -O2 "$1/poisson-exact.cpp" -o build/scratch/poisson-exact &&
  build/scratch/poisson-exact > "$1/poisson-exact.csv"
' sh "$D"
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/check-stops.R" "$D"
/tmp/umvl-cpu/run nice -n 10 python3 "$D/exact-student-signs.py" "$D"
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/summarize.R" "$D" "${D%-data}"
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/test-study.R" "$D"
/tmp/umvl-cpu/run4 nice -n 10 just test-changed --no-long-double
```

To time the 20-sample Student pilot, use
`/tmp/umvl-cpu/run nice -n 10 Rscript "$D/simulate.R" normal 20 build/scratch`.
The grid and root-box replays use the C++ certificate directly:

```sh
/tmp/umvl-cpu/run nice -n 10 g++ -std=c++17 -O2 -IunivariateML-cpp/include \
  "$D/inspect-certificate.cpp" -o build/scratch/inspect-certificate
/tmp/umvl-cpu/run nice -n 10 bash -o pipefail -c '
  for pair in "706921 400" "716007 1600"; do
    read -r seed n <<< "$pair"
    Rscript -e "set.seed($seed); writeLines(sprintf(\"%.17g\", rnorm($n)))" |
      build/scratch/inspect-certificate || exit
  done
'
/tmp/umvl-cpu/run nice -n 10 Rscript "$D/replay.R" normal 1600 0 716007
```

The final study assertions and the existing R development-tier tests for the three fitters passed on the workstation (554 expectations, zero failures or warnings, eight full-tier skips). The final changed-family recipe selected zero families because the deliverables change only research and evaluation files.
