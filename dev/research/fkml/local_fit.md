# Interior FKML maxima on ordinary samples

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
The [standalone R interface](fkml.R) attempts two additional proofs when
the free fit on $[-1,1]^2$ returns an unverified interior candidate and
the sample size is between 3 and 10,000. Neither requires a rank bound.

```r
source("dev/research/fkml/fkml.R")
set.seed(114)
fit <- mlfkml_certified(rnorm(100), nodes=30000L, shape_only=FALSE)
fit$coefficients
print(fit$local$bounds, digits=14)
fit$boundary
fit$certified
```

The small budget deliberately triggers an uncertified-fit warning.

* A populated `local` proves a strict local maximum. Its `bounds` enclose
  that stationary point, and `logLik_bounds` enclose the log likelihood
  at the returned floating-point representative. The representative
  satisfies the requested coefficient tolerance relative to the local
  solution. Its likelihood supplies a global lower bound.
* `boundary$excluded == TRUE` proves existence and that **every** global
  maximizer has both shapes strictly between −1 and 1. Failure or lack
  of budget leaves the local certificate intact. The boundary search
  uses the balance of `nodes` after the rank-based tree.
* An interior competitor could still have higher likelihood or tie the
  local maximum. The [interior search](peaks.md) uses the remaining
  budget to exclude that possibility. Until it succeeds the status
  remains `uncertified`.

## Verifying the stationary point

The [worker](local_fit.cpp) uses the arithmetic assumptions in
[stationary exclusion](exclusion.md). It receives native binary64 data
and the numerical fit directly from R. Fix reference location and scale
$m,s$ from that fit and put $z=(x-m)/s$. In affine coordinates
$t=(m-\mu)/\sigma$, $r=s/\sigma$, each observation solves

$$
G=Q(p,a,b)-t-rz=0,\qquad D=Q_p=p^{a-1}+(1-p)^{b-1}.
$$

The log likelihood contribution is $\log r-\log s-\log D$.
Reflection exchanges $a,b$ and negates the target. Choose the orientation
numerically to work near the smaller tail. At a trial probability $p_0$,
evaluate $G$ over the parameter box. Since $D\ge2$, the interval
$p_0-G(p_0)[0,1/2]$ contains the solution whenever it exists. Requiring
that interval strictly inside $(0,1)$ also proves existence by the
derivative bound and continuity. Further mean-value steps bound $D$
along the entire path from $p_0$ to the current root enclosure.

For $L=\log p$, shape $a$ and $v=aL$, the primitive
$(p^a-1)/a$ and its first two shape derivatives are

$$
L^{k+1}J_k(v),\qquad J_k(v)=\int_0^1 y^k e^{vy}dy,
\quad k=0,1,2.
$$

For $|v|\le2$ integrate the exponential series through degree 28.
The omitted absolute error in each integral is at most
$e^2 2^{29}/29!<10^{-20}$. This includes zero shape.
Away from zero use $J_0=(e^v-1)/v$ and $J_k=(e^v-kJ_{k-1})/v$.
The reflected primitive uses $\log(1-p)$.

With subscripts denoting partial derivatives at fixed $p$, implicit
differentiation gives

$$
p_i=-G_i/D,\qquad
p_{ij}=-(G_{ij}+D_i p_j+D_j p_i+D_p p_i p_j)/D.
$$

The total first and second derivatives of $D$ are
$T_i=D_i+D_p p_i$ and
$T_{ij}=D_{ij}+D_{ip}p_j+D_{jp}p_i+D_{pp}p_i p_j+D_p p_{ij}$.
Thus the negative log denominator has score $-T_i/D$ and Hessian
$T_iT_j/D^2-T_{ij}/D$. Add the derivatives of $n\log r$.

Up to seven numerical Newton steps suggest a center $c$. Use the
interval Hessian $H$ on a box of radius $10^{-8}$ in all four coordinates.
On a single-contact face the radius is four times the larger absolute
bound on the two free Newton corrections, clipped to $[10^{-12},10^{-8}]$.
This limits interval widening when the other extreme is close to contact.
Interval symmetric elimination verifies negative definiteness. For
the computed point preconditioner $C$, require
$\|I-CH\|_\infty<1$ and strict containment of

$$
c-C\nabla\ell(c)+(I-CH)(B-c) \subset \operatorname{int} B.
$$

The map $\theta\mapsto\theta-C\nabla\ell(\theta)$ is a contraction on
the box, and the norm test also forces $C$ nonsingular. Its fixed point
is the unique score zero there and is a strict maximum. Intersect with
successive images and transform outward to $\mu=m-st/r,\sigma=s/r$.
Check the [accuracy contract](../../design/accuracy-contract.md) against
every point in the coefficient enclosure. Recheck support and likelihood
at the actual returned representative.

## Excluding the entire boundary

[Boundary search](boundary.hpp) rescales the observed range to $[0,1]$.
The candidate's lower log likelihood bound increases by $n\log W$ for
original span $W$. Require the result strictly above zero, the log
likelihood of the span uniform. Write $m,s$ now for any competing
location and scale on the normalized sample.

The standardized density satisfies $1/D\le1/2$ and
$1/D\le1/(1+Q^2)$. Indeed when $Q<0$, its magnitude is at most
$\int_p^1 u^{a-1}du\le(1-p)p^{(a-1)/2}$ by the
[chord inequality](global_uniform.md). The other summand in $D$ is
at least one. Reflect when $Q>0$. Thus the observed density is at most
$\min(1/(2s),s/(x-m)^2)$ away from $x=m$.

This excludes $s>1/2$ and then $m\notin[-1,2]$. Set $k=\lfloor n/4\rfloor$
and let $h$ be a positive lower bound on the minimum distance between
order statistics $k$ ranks apart. At most $k$ observations lie strictly
within $h/2$ of the location. For $s\le s_0=2^{-24}$ require
$4s_0/h^2<1/(2s_0)$ and
$(2s_0)^{-k}(4s_0/h^2)^{n-k}<\exp(L)$ for the verified normalized
log likelihood lower bound $L$. This upper bound on likelihood
decreases toward zero as scale shrinks. The gap check also implies
strict sub-half multiplicities, hence [attainment](subsets.md).

For a [lower shape fit](lower_face.md) keep all edges in the global search.
For an interior fit cover $a=1$ and $a=-1$ for all $b\in[-1,1]$ and repeat on reflected
data for the other two edges. On $a=1$ the density is nonincreasing,
so moving right up to contact $m=s$ cannot decrease likelihood. On
$a=-1$ search both location and scale. For each shape interval $[l,h]$
initially split probability into 1,024 uniform bins. A bin $[u,v]$ covers standardized
positions between $Q(u,a,h)$ and $Q(v,a,l)$ because the quantile
decreases in $b$. Throughout the bin

$$
\log D \ge \log\big(v^{a-1}+(1-u)^{h-1}\big).
$$

Use infinite outer bounds at unbounded ends and include exact contacts.
Monotone outward rounding of the position ranges allows binary search.
Lower the tabulated penalties monotonically toward their minimum from
both ends. This gives a conservative minimum over all bins compatible
with a standardized observation interval. The tail inequality above
tightens distant bins. Apply first to groups of sorted observations and
then to individual ones. Reject boxes only when infeasible or when their
log likelihood upper bound falls strictly below the candidate lower bound.
On the heavy-tail edge from depth 2, use the
[summed tangent bound](peaks.md) with a 256-bin tail table instead.
The fixed shape has zero radius, so the same bound applies. Test
the whole nuisance rectangle before testing its four children.
Subdivide surviving boxes in location, scale and the free shape. Exhausting
the depth or node limit gives no exclusion claim.

## Reproduction

Run `bash dev/research/fkml/verify.sh` from the root. A
[55-digit replay](local_check.py) solves the score equations using
numerical derivatives of the quantile on 50 logistic draws with opposite
fitted shape signs. The maximum absolute coefficient discrepancy was
$6.73\cdot10^{-16}$. The [boundary check](boundary_test.cpp) challenges
the tabulated bounds at 393,122 long-double points, including contacts.
These comparisons check the implementation separately from the interval
arguments. The R regression also exercises the one-node and precision
failure paths.

Run `Rscript dev/research/fkml/local_sweep.R` to repeat the 15-case
check. Restart R's seed 114 at each size and draw the normal, symmetric
half-shape FKML and logistic samples successively. The table reports
whether **both** the local maximum and boundary exclusion checks passed.

| Size | Normal | FKML (0.5, 0.5) | Logistic |
|---:|:---:|:---:|:---:|
| 30 | Yes | Edge candidate | Yes |
| 50 | Yes | Edge candidate | Yes |
| 100 | Yes | Edge candidate | Yes |
| 250 | Yes | Yes | Yes |
| 500 | Yes | Yes | Yes |

The three edge candidates now have [contact proofs](contact_fit.md).
All fifteen fits certified globally within the default
100,000 nodes. The nonnegative quadrant needed no nuisance box fallback
in any of the fifteen searches. The [directional bound](peaks.md) brought
the size-30 normal sample below budget. These selected inputs
share random streams across sizes and do not estimate success frequency.
