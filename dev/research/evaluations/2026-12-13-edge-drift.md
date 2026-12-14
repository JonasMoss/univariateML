# Local maxima when the edge shapes drift through one

Written proof, 13 December 2026. This extends the
[Pareto unit theorem](2026-12-13-pareto-unit.md) and the
[beta edge theorems](2026-12-13-beta-edges.md). It has not been
formalized in Lean.

At one free edge with true shape $1+h/\sqrt n$, the limiting probability
of a nearby peak is $\Phi(h/\sqrt v)$, where $v$ is the asymptotic
variance of the scaled regular shape fit at the unit law. The saddle
survives on the same event. Even for negative fixed $h$ that event has
positive limiting probability. The shift also changes the likelihood
difference conditional on survival.

## Experiment

Use a fixed reference law with at least one free unit edge. Here
**unit** always refers to the reference law. Keep the true support
and all held coefficients fixed. In the regular chart of the relevant
theorem let the row of $n$ independent observations have common truth
$$
 \theta_n=\theta_0+d_n/\sqrt n,\qquad d_n\to d,\qquad Pd=h.
$$
The rows of $P$ select the increments of the free unit shapes. Take
$Pd_n=h$ for exact shapes $1+h_j/\sqrt n$. The same result allows
$o(n^{-1/2})$ errors. Use the following conventions.

* For Feller–Pareto and Pareto III and IV use the chart with
  $\delta=\gamma p-1$ first, so $P=e^T$. Here the drifting shape
  is $\gamma p$. The threshold is free in the fit.
* For generalized beta take the three masks with $q,b$ free and at
  least one of $p,a$ held. Select $q$ and measure clearance in log
  distance as in [equation (12)](2026-12-13-beta-edges.md#generalized-beta-with-a-free-upper-endpoint).
* For nonstandard beta use the normalized interval and select each
  free shape at a moving unit endpoint. Write $H_j$ for the outward
  displacement called $h_j$ in the beta proof. Any regular displacement
  in $\theta$ has zero drift. The opposite endpoint may be fixed,
  forced to contact by a held unit shape, another free unit edge, or
  moving with reference shape $k_j>1$. Treat forced contacts on the
  same face as in the beta theorem.

Use the original unrestricted fits on these slices. In particular,
a drifting shape remains free on both sides of one. This argument
does not cover drifting holds, the aliased all-free generalized beta,
or drifts diverging on the $\sqrt n$ scale.

## Joint theorem

Compute the regular score $S_n$ divided by $\sqrt n$, information $I$
per observation and all scaling constants **at the reference law**.
Put
$$
 V_n=I^{-1}S_n,\qquad Z_n=PV_n,\qquad A=PI^{-1}P^T.
$$
For the limit draw $V\sim N(0,I^{-1})$ and put $Z=h+PV$.
For Pareto use $r_j=r$ and $F_j=F$ from its
[statement](2026-12-13-pareto-unit.md#statement), including the
two-term loss at $\gamma_0=1/3$. For beta use $r_j=3/2$ and
$F_j(w)=Cw$, with $C=1/B(k_1,k_2)$ for nonstandard beta and
$C=p_0a_0$ for generalized beta.

For each subset $S$ of free unit edges let $R$ be its complement
among those edges. Given $z$, retain $S$ precisely when
$$
 x_S=A_{SS}^{-1}z_S>0,\qquad b_R=z_R-A_{RS}x_S>0.
$$
Inequalities are componentwise. Omit empty blocks and set
$x_R=w_S=0$, $w_j=F_j^{-1}(b_j)$ for $j\in R$.

In any sufficiently small fixed open ball about the reference truth,
with probability tending to one there is exactly one stationary point
for each subset retained using $Z_n$ and no others. It has $|S|$
positive Hessian directions and all others negative. Only the empty
subset gives a peak. The same conclusion holds for balls of the same
fixed radius centered at the row truth. These counts concern finite
smooth stationary points on the feasible domain after any forced
contact. They give no count outside the ball.

The joint limit uses $z=Z$ for every branch. For its fitted regular
coordinates $\hat\theta_S$ and clearances $t_j$,
$$
 \sqrt n(\hat\theta_S-\theta_n)\ \Rightarrow\
 V-I^{-1}P^Tx,\qquad
 -\log t_j/\sqrt n\ \Rightarrow\ x_j,\qquad
 n^{r_j}t_j\ \Rightarrow\ w_j.
$$
Centering instead at $\theta_0$ adds $d$ to the first limit. In
particular the scaled shape error relative to row truth is $-h_j$
on an exponential edge. Each branch law conditions on its retention
inequalities. For any collection of branches or total count, impose
the corresponding joint event of positive limiting probability.

The following limits hold jointly and are shared across branches.

* $n(\hat\mu-\mu_0)$ for Pareto, $-n\log(\hat b/b_0)$ for generalized
  beta, and $-n\hat H_j$ for each moving nonstandard beta unit edge
  (including a forced contact) have exponential limits of rates
  $\exp A_0$ in the Pareto log density, $p_0a_0$, and $C$ respectively.
* At an opposite moving nonstandard beta edge with $k_j=2$,
  $\sqrt{n\log n}\,\hat H_j$ tends to $N(0,2/C)$. For $1<k_j<2$,
  $n^{1/k_j}\hat H_j$ tends to the Poisson score zero in
  [equation (3)](2026-12-13-beta-edges.md#joint-limit-and-stationary-point-rule)
  with intensity $C y^{k_j-1}dy$.

These fast limits are mutually independent and independent of $V$,
so conditioning on the branch pattern leaves their laws unchanged.
An opposite moving edge with $k_j>2$ belongs to the regular vector
and can be correlated with the shape fit.

## Counts and likelihood differences

Whenever the peak and a nonempty $S$ coexist, their barrier
$2(L_{\rm peak}-L_S)$ has joint limit
$$
 B_S=Z_S^T A_{SS}^{-1}Z_S
$$
under the same conditioning. This compares stationary heights. The
unrestricted likelihood still diverges at a free edge on every
nondegenerate sample.

**One free unit edge.** Write $v=A_{11}$ and $a=h/\sqrt v$.
There are two points for $Z>0$ and none otherwise. Given the pair,
for $s\ge0$ the limiting barrier distribution function is
$$
 \Pr(B\le s\mid Z>0)
 =\frac{\Phi(\sqrt s-a)-\Phi(-a)}{\Phi(a)}.
$$
Indeed $Z/\sqrt v$ is normal with mean $a$ and variance one, restricted
to positive values. This gives $\chi^2_1$ at $h=0$.

**Two free unit edges.** In the nonstandard beta model set
$\rho=\pi^2/6-1$, $\sigma=(1-\rho^2)^{-1/2}$. Write
$\Phi_2(u,v;r)$ for the standard bivariate normal distribution
function with correlation $r$. The peak probability and four-point
probability are respectively
$$
 p=\Phi_2(h_1/\sigma,h_2/\sigma;\rho),\qquad
 f=\Phi_2(h_1-\rho h_2,h_2-\rho h_1;-\rho).
$$
The probabilities of zero, two and four points are $1-p,p-f,f$.
Indeed $A^{-1}$ has unit diagonal and off-diagonal $-\rho$.
The [uniform reference geometry](2026-12-13-beta-edges.md#uniform-truth-all-parameters-free)
requires $Z>0$ for the peak and $A^{-1}Z>0$ for four points.
The respective covariances are $A$ and $A^{-1}$.

The single exponential branch $S=\{i\}$ requires $Z_i>0$ and
$Z_j-\rho Z_i>0$ for the other edge $j$. The two quantities are
independent normals, so this branch has probability
$\Phi(h_i/\sigma)\Phi(h_j-\rho h_i)$. Given its existence the
one-edge barrier formula holds with $a=h_i/\sigma$. Further conditioning
on total count may change that law. For both exponential edges the
barrier given four points is $\|W\|^2$ for
$W\sim N(A^{-1/2}h,\mathrm{Id})$ restricted to $A^{-1/2}W>0$,
using the symmetric square root. At zero drift the restriction affects
only direction and the law is $\chi^2_2$. With drift, the cone
restriction must in general be kept.

## Proof of transfer

Let $P_n^0$ and $Q_n$ denote the reference and drifting sample laws.
Only fixed-support parameters vary in the likelihood ratio. Taylor
expansion under $P_n^0$ gives local asymptotic normality
$$
 \log\frac{dQ_n}{dP_n^0}
 =d_n^T S_n-\tfrac12 d_n^T I d_n+o_p(1).
$$
For Pareto the uniform third derivative bound is $O(1+|\log Y|)$
in the reference chart. For nonstandard beta the log gaps enter
linearly in the shapes and the log beta normalizer is smooth. For
generalized beta use (12) at zero endpoint shift. The first three
$a$ derivatives of $\log(1-e^{-aY})$ are locally uniformly bounded
and the linear tail term has integrable derivatives. Thus the Taylor
remainder is $O_p(n^{-1/2})$ for bounded drift and the Hessian LLN
uses the fixed-support information identity. Even when $I$ includes
a regular endpoint, only its shape block enters the quadratic form.

Under $P_n^0$ the reference proofs give joint convergence of $V_n$,
the fast variables, branch indicators and marked locations and
[height differences](2026-12-13-beta-edges.md#a-reusable-profile-result-and-the-heights-of-the-saddles)
(with arbitrary fixed values for absent branches). The limiting
likelihood ratio is
$$
 M=\exp(d^T I V-d^T I d/2).
$$
It is positive with mean one. The sample ratios also have mean one,
hence are uniformly integrable by convergence in law and convergence
of means. This gives contiguity of $Q_n$ to $P_n^0$ and transfers
every vanishing failure probability, including failure to exclude
additional roots. For bounded continuous tests of the joint vector,
truncate the ratio, pass to the joint limit, then remove the truncation.
The resulting weight $M$ shifts $V$ to $d+V$ by completing the square
and leaves all independent fast variables untouched. Thus the bases of
the branch tests shift by $Pd=h$, even though subtracting the row
truth cancels $d$ in the regular errors. Hyperplane boundaries have
zero probability under the shifted normal, giving the conditional
limits by division. Finally, sandwich a moving ball between concentric
fixed balls of half and twice its radius. Both have the same branch
counts with high probability. This proves the result. $\square$

## Numerical check of the score predictors

Run the [seeded beta check](2026-12-13-edge-drift-check.py) from the
repository root.

```sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 dev/research/evaluations/2026-12-13-edge-drift-check.py
```

For 20,000 independent beta samples per row, the peak predictor tests
$I^{-1}S_n>0$ and the four-point predictor tests $S_n>0$, both at
the uniform reference. The limit columns integrate the conditional
normal probability against the normal density numerically.

| $h$ | $n$ | Peak predictor | $p$ | Four-point predictor | $f$ |
|---|---:|---:|---:|---:|---:|
| $(0,0)$ | 1,024 | 0.36590 | 0.36156 | 0.13890 | 0.13844 |
| $(1,1)$ | 1,024 | 0.67590 | 0.67628 | 0.31705 | 0.31712 |
| $(-1,-1)$ | 1,024 | 0.12805 | 0.12100 | 0.04115 | 0.03966 |
| $(1,-1)$ | 64 | 0.17740 | 0.21737 | 0.03380 | 0.03275 |
| $(1,-1)$ | 1,024 | 0.20790 | 0.21737 | 0.03440 | 0.03275 |

For opposite drifts the peak frequency at $n=64$ is about four
percentage points below its limit. These simulations only check the
score inequalities. They do not locate or count sample stationary points.

The [general count and barrier calculation](2026-12-13-edge-counts.md)
gives the smallest peak-to-saddle loss. For the two drifting beta
shapes, the conditional survival probability at twice-loss $s\ge0$ is
$\Phi_2(h_1/\sigma-\sqrt{s},h_2/\sigma-\sqrt{s};\rho)/p$.
To plot the equal-drift probabilities with Matplotlib, run

```sh
python3 -c 'import runpy; runpy.run_path("dev/research/evaluations/2026-12-13-edge-drift-check.py")["plot_drift"]("beta-drift.png")'
```
