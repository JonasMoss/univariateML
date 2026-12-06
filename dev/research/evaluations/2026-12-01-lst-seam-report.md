# Student-t fitters at the normal seam

## TASK-629 · Wrong normal recommendation

The nomination grid stopped at $\nu=1000$. On seed 706921, both fitters lacked a finite witness above the normal, which the positive-derivative tail comparison needed before it could close. The comparison returned a tie and the binding selected the retained normal candidate. The all-free fitter now excludes the normal whenever the inward derivative is resolved positive. When the grid lacks an improving point, the normal-face expansion supplies a reciprocal-shape nomination and backtracking searches for a strictly positive likelihood gain. Seed 706921 now certifies at $\nu\approx2047.246$ in both parameterizations. [Original grid inspection](2026-12-01-face-sim-data/inspection-706921.txt) · [Replay rows](2026-12-01-lst-seam-data/replay.csv)

## TASK-630 · Root inclusion and accuracy stops

Seed 716007 originally reached $\nu\approx736.21$ in nomination and failed stage-2 root inclusion. The old inclusion used $\nu/\nu_0$ and a scale coordinate involving $\sqrt{\nu}$. At an interior stationary point the profile curvature in $\nu/\nu_0$ is the curvature in $\tau$ multiplied by $(d\tau/d(\nu/\nu_0))^2$, of order $\nu_0^{-2}$. The normal seam thus weakened the curvature used by inclusion and amplified score and enclosure error. The all-free certificate now attempts isolation in $(m,\log s,\tau)$ for nominations with df at least 64. A verified basin may include the full collar through $\tau=0$ and the finite intervals outside it use the existing global comparison. Seed 716007 now certifies at $\nu\approx736.209$. [Original root-box inspection](2026-12-01-face-sim-data/inspection-716007.txt) · [Replay rows](2026-12-01-lst-seam-data/replay.csv)

An initial replay with mean/SD refinement still stopped on four `std` calls, even though each paired `lst` fit certified. Both refinements now work in ordinary log scale near the seam and `std` checks the Newton correction in mean/SD units. When the all-free certificate remains open, including default-budget exhaustion, the fitters can polish the best retained improving nomination. The fallback requires the local accuracy check to succeed and verifies that the represented point beats the normal and that the retained witness does not refute it. The returned estimate carries `certified = FALSE`. [Reciprocal-shape enclosure](../../../univariateML-cpp/include/cppunivariate/distributions/lst/certificate.hpp) · [Coefficient refinement and fallback](../../../univariateML-cpp/include/cppunivariate/distributions/lst/accuracy.hpp)

## Normal-face expansion and nomination

Let $m_0$ and $s_0$ be the normal MLEs and put $z_i=(x_i-m_0)/s_0$, $M_j=n^{-1}\sum_i z_i^j$. Use nuisance coordinates $b=((m-m_0)/s_0,\log(s/s_0))$ with $s$ the ordinary t scale. Write $P(\tau)$ for the total profiled log likelihood at $\tau=1/\nu$. At the face $M_1=0$ and $M_2=1$. The derivative there is $S=P'(0)=n(M_4-3)/4$.

The negative log likelihood Hessian at the face has nuisance block $A=n\,\mathrm{diag}(1,2)$, mixed column $c=n(M_3,M_4-1)^{\mathsf T}$, and shape entry $d=n(M_6/3-M_4/2)$. The nuisance score vanishes at the normal fit. Since $A$ is positive definite, the implicit nuisance root has $b(\tau)=-A^{-1}c\,\tau+O(\tau^2)$. Thus
$$
P(\tau)-P(0)=S\tau-\tfrac12K\tau^2+O(\tau^3),\qquad
K=d-c^{\mathsf T}A^{-1}c.
$$
At normal population moments, $K/n=3/2$ and the nuisance drift is $(0,-1)$. Under normal truth, an inward score is typically of order $\sqrt n$, so the quadratic maximizing $\tau$ is of order $n^{-1/2}$. Its reciprocal can exceed the largest df on the grid.

The search starts at $\min(10^{-3}, S/K)$, using the numerical Schur complement when positive and $3n/2$ otherwise. Each trial evaluates a nuisance profile and a lower bound on its gain. In exact arithmetic, $S>0$ gives $P(\tau)-P(0)>0$ for every sufficiently small positive $\tau$, so halving eventually enters an improving interval. If $M$ bounds the absolute profile curvature there, $P(\tau)-P(0)\ge S\tau-M\tau^2/2$, which is positive for sufficiently small $\tau$. Implementation acceptance requires the gain to separate at finite precision within the work allowance and numerical shape domain. A positive lower score bound independently removes the normal from the eligible outcomes. A score interval containing zero uses the existing comparison rules.

## Root and basin enclosure

Write $q=(x-m)^2/s^2$, $u=\tau q$, $D=1+u$ and $C(\tau)=\log t_{1/\tau}(0)-\log\phi(0)$. The log kernel is $-\tfrac12(1+\tau)q\int_0^1(1+ut)^{-1}\,dt$. Put $J_j^{(p)}(u)=\int_0^1t^j(1+ut)^{-p}\,dt$. The shape score and diagonal Hessian for the negative log likelihood contain the following terms per observation.
$$
g_\tau=-C'(\tau)+\tfrac12\{q/D-q^2 J_1^{(2)}(u)\},\qquad
H_{\tau\tau}=-C''(\tau)+q^3J_2^{(3)}(u)-\tfrac12(q/D)^2.
$$
The remaining Hessian entries come from differentiating the rational nuisance scores. The moments are finite and decreasing on $u\ge0$. At small $u$ their alternating binomial series has a first-omitted-term bound. At larger $u$ they use the log remainder $\log(1+u)-u/(1+u)$. The normalizer derivatives use the existing asymptotic enclosure for $-C'$ at positive $\tau$, its exact face value $1/4$, and the analytic bound $0\le C''\le\tau/4$. The box score and Hessian have finite limits at zero. The integral and remainder bounds follow the Student certificate derivation. [Box likelihood, scores and curvature](2026-11-25-tcert-math-report.md#3-box-likelihood-scores-and-curvature)

For a point $p$, interval Hessian $H(B)$ on the proposed root box and numerical inverse $E$, the test uses
$$
 |E g(p)|+\sup|I-EH(B)|\,\rho<\rho
$$
componentwise, with $\rho$ the box radii. The mean-value integral for the gradient makes $x\mapsto x-Eg(x)$ a self-map and a contraction in the radius-weighted maximum norm. This proves existence and uniqueness of the stationary point in the box. The reciprocal image of the shape interval encloses $\nu$. The log-scale image gives $s$, and standard deviation is $s/\sqrt{1-2\tau}$ for $\tau<1/2$.

The larger box must have a positive-definite negative log likelihood Hessian throughout. Across its shape interval the nuisance score at the center is bounded by the central score plus the mixed Hessian times the shape displacement. A score norm below the least nuisance curvature times the ball radius gives inward descent on the boundary. The fixed-shape uniqueness theorem identifies the enclosed nuisance maximum at each shape. The Schur complement gives strict profile concavity, so the enclosed stationary point beats the whole basin. A basin reaching zero includes the normal and replaces the separate tail comparison. Finite shape intervals outside the basin retain the global profile bounds.

The local accuracy check uses derivatives in $\tau$ with a divided-log series regular at zero. For `std` it maps a step $(\Delta\eta,\Delta\tau)$ to the log-SD correction $\Delta\eta+\Delta\tau/(1-2\tau)$. It measures the shape correction relative to $\tau$, the first-order relative correction for $\nu$. Root inclusion and global comparisons use the package's practical binary64 margins. The replay independently checks the fitted likelihood against the normal through base R's density functions.

## Face-sim replay

The replay regenerates the union of the previously failing samples and the exact-positive samples with wrong normal recommendations. It fits both public R models on all 227 samples, including four paired calls that already succeeded in the original run. The before counts come from the face-sim run at `a47db991`. The fix was developed from `63bfb90e`. [Face-sim report](2026-12-01-face-sim-report.md) · [Exact derivative signs](2026-12-01-face-sim-data/exact-student-signs.csv) · [Original failures](2026-12-01-face-sim-data/failures.csv) · [Replay script](2026-12-01-lst-seam-data/replay.R) · [Per-call results](2026-12-01-lst-seam-data/replay.csv)

| $n$ | Calls | Wrong normal before | Wrong normal after | Numerical stops before | Numerical stops after | Certified finite after |
|---:|---:|---:|---:|---:|---:|---:|
| 25 | 26 | 4 | 0 | 22 | 0 | 26 |
| 100 | 72 | 0 | 0 | 71 | 0 | 72 |
| 400 | 128 | 26 | 0 | 101 | 0 | 128 |
| 1600 | 228 | 58 | 0 | 168 | 0 | 228 |
| **Total** | **454** | **88** | **0** | **362** | **0** | **454** |

Every fitted point gave a strictly higher log likelihood than the fitted normal when reevaluated with base R's `dt` and `dnorm`. The table below gives representative gains in total log likelihood, rounded to the precision shown. [Per-call results](2026-12-01-lst-seam-data/replay.csv)

| Seed | $n$ | df | Log likelihood gain |
|---:|---:|---:|---:|
| 686161 | 25 | 4912.169 | $7.8641\times10^{-7}$ |
| 696112 | 100 | 440.476 | $2.4708\times10^{-4}$ |
| 706921 | 400 | 2047.246 | $8.7448\times10^{-5}$ |
| 708418 | 400 | 888.934 | $3.0875\times10^{-4}$ |
| 716007 | 1600 | 736.209 | $2.2496\times10^{-3}$ |

## Regression tests and validation

Both R test files and the C++ Student tests cover seeds 686161, 696112, 706921 and 716007. They check that the fit is finite and certified and that its independently reevaluated likelihood beats the normal. The additional `std` R regression covers 708418. The C++ budget test forces the certificate to stop after retaining an improving point and checks that each all-free fallback returns a checked, uncertified estimate. Both dossiers describe the changed all-free behavior. [C++ tests](../../../univariateML-cpp/include/cppunivariate/distributions/lst/test.cpp) · [lst R tests](../../../bindings/r/distributions/lst/test.R) · [std R tests](../../../bindings/r/distributions/std/test.R)

| Check | Machine | Result |
|---|---|---|
| Face-sim replay | Workstation, R 4.6.1 | 454/454 certified finite fits, all above the normal |
| `just test-changed --no-long-double` | Workstation, GCC 15.2 | Native C++ 8/8 and double-only C++ 8/8. R 1,984 passed, 19 skipped, zero failures or warnings. JavaScript build passed and 261/261 tests passed. |
| `just cpp-test` | Workstation, GCC 15.2 | 137/137. Simbox was unreachable and returned 75. |
| `just quality lst std` | Workstation | Both passed symbolic likelihood, score/Hessian and multistart oracle checks. |
| `just site-check` | Workstation | Dossier data generation and WASM preparation passed. The Astro build stopped with exit 127. |

## Open

The full site build and its link checker require the worktree's `site/node_modules`. That directory was absent, and `npm run build` reported `astro: not found`.


## Review fixes and final checks (2026-12-06)

The review fixes are in this branch: the absolute-scale change to `Sum::get`
is reverted, and `joint_fallback` takes only the best retained candidate. The
final checks were interrupted by a reboot and rerun by the coordinator on
2026-12-06 after merging master (`e001bb45`) into the branch. Master had not
touched lst, std or their bindings since the branch point.

| Check | Result |
|---|---|
| `just test-changed master` | C++ 8/8; R `[ FAIL 0 \| WARN 0 \| SKIP 19 \| PASS 1984 ]`; JavaScript passed |
| `just quality lst std` | both pass |
| Face-sim replay (`replay.R`) | 454/454 finite and certified; every fit beats the normal (gain > 0) |

The before/after counts in the replay table above therefore hold after the
revert.
