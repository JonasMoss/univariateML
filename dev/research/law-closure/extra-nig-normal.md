# Normal truth in a constrained NIG family

[Law inventory](README.md) · [NIG holds](extra-nig.md) ·
[Normal likelihood chart](../evaluations/2026-12-13-nig-normal.md)

The [normal closure rules](mixtures.md#normal-inverse-gaussian-on-every-held-slice)
leave exactly two of the twelve extra masks. Each holds **one**
physical coefficient, either tilt $\beta$ or scale $\delta$.
Both allow every normal $N(M_0,s_0^2)$, $s_0>0$. With tilt held the
normal wins half the time asymptotically. With scale held an ordinary
fit wins with probability tending to one. Its tail coefficients
$\alpha$ and $|\beta|$ have order $n^{3/2}$ even though the
standardized shape perturbation has order $1/\sqrt n$.

## A restriction theorem at the normal

Use the physical location $\mu$, which need not equal the mean $M$.
For $\gamma=\sqrt{\alpha^2-\beta^2}$, write
$$
 M=\mu+\beta\delta/\gamma,\quad s^2=\delta\alpha^2/\gamma^3,\quad
 c=(M-M_0)/s_0,\quad d=\log(s/s_0),\quad
 T=1/(\delta\gamma),\quad A=\sqrt T\,\beta/\alpha,\quad B=T-A^2.
$$
The normal has $A=B=0$. In the interior the inverse is
$$
 \alpha=\frac{\sqrt T}{sB},\qquad \beta=\frac A{sB},\qquad
 \delta=\frac{s\sqrt B}{T},\qquad \mu=M-\frac{sA}{T}.             \tag{1}
$$
Here $B>0$. The remaining boundary $B=0,A\ne0$ describes the
one-sided inverse Gaussians. Neither new mask admits them.

**Theorem.** Suppose the closed likelihood on a slice attains the
ordinary supremum with probability tending to one and all winners
are consistent at this normal in $(c,d,A,B)$. Assume its local
image, identifying repeated laws, has a smooth chart
$$
 (c,d,A,B)=\Phi(y),\qquad \Phi(0)=0,\qquad P=D\Phi(0)
$$
of full column rank, with continuous local inverse, on a full box or
a box intersected with $y_j\ge0$. Require three bounded derivatives
locally, interpreted from within at a face. For independent observations
from the normal, put $X_i=(X_i^{\rm orig}-M_0)/s_0$ and
$$
 S=(H_1,H_2,H_3/2,H_4/8)^\top,\quad
 I=\operatorname{diag}(1,2,3/2,3/8),\quad
 Z_n=\frac1{\sqrt n}\sum_i S(X_i)\Rightarrow Z\sim N(0,I),
$$
with probabilists' Hermite polynomials. Write $J=P^\top I P$ and
let $v(z)$ maximize $v^\top P^\top z-v^\top Jv/2$ on the full
linear space or the indicated half-space. With probability tending
to one the global law is unique, and for every measurable choice
with arbitrary fallback on exceptional samples,
$$
 \sqrt n\,\hat y=v(Z_n)+o_P(1),\qquad
 2(L_{\max}-L_{\rm truth})=v(Z_n)^\top Jv(Z_n)+o_P(1).
$$
Here $L$ is total log likelihood. On the half-space the exact
indicator of $y_j=0$ agrees with that of
$(J^{-1}P^\top Z_n)_j<0$ with probability tending to one.

**Proof.** Apply the [one-sided log bound](../evaluations/2026-12-13-nig-normal.md#2-a-one-sided-bound-before-knowing-the-rate)
in the ambient four coordinates. This bound is needed because the
density can approach a support cutoff before the fit is localized.
Taylor expansion of $\Phi$ gives the corresponding bound in $y$.
The additional Hessian term $\sum S_i(x)D^2\Phi_i(0)$ has expectation
zero and the upper remainder has an integrable polynomial envelope
times $\|y\|^3$. By the LLN and the positive minimum eigenvalue of
$J$, comparison with truth bounds all winning $\sqrt n\|y\|$ in
probability. On bounded scaled boxes $\max_i |X_i|=O_P(\sqrt{\log n})$
puts the entire sample in the smooth region of the same bound.
The chain rule and the polynomial derivative bounds there give
uniform convergence of the scaled Hessian to $-J$. Thus the objective
on these boxes has the stated quadratic approximation also in first
derivatives, and is strictly concave with probability tending to one.
Quadratic separation yields the estimator and value claims.

On the half-space profile out all coordinates except $j$ in the
quadratic. At the exact restricted optimum with $y_j=0$ the scaled
inward derivative is
$(J^{-1}P^\top Z_n)_j/(J^{-1})_{jj}+o_P(1)$, by the restricted
score equations. Here one may maximize on a large local box, since
the same tightness argument applies to the restricted comparison with
truth. Strict concavity gives the exact sign decision apart from a
vanishing probability of a score near zero or a winner outside the
box, taking the box large. This proves the theorem.

## Tilt held

For fixed $\beta=\beta_*$ of either sign, including zero, use
$y=(c,d,B)$ with $B\ge0$ and $A=\beta_*sB$. These equations and (1)
give the entire local family. The final column of $P$ is
$(0,0,\beta_*s_0,1)^\top$, orthogonal for $I$ to the other two
columns. By [global confinement](extra-nig.md#global-attainment-and-consistency)
and the theorem above, put
$$
 R=\beta_*s_0 Z_3+Z_4,\quad j=\tfrac32\beta_*^2 s_0^2+\tfrac38,
 \qquad V=R_+/j,\quad C=Z_1,\quad D=Z_2/2 .
$$
Jointly,
$$
 \left(\sqrt n(\hat c,\hat d,\hat A,\hat B),
       \mathbf1_{\{\mathrm{normal}\}},\,2(L_{\max}-L_N)\right)
 \Rightarrow
 \left((C,D,\beta_*s_0 V,V),\mathbf1_{\{R<0\}},R_+^2/j\right)
$$
where $L_N$ is the best normal value. This follows by subtracting
the quadratic optimized at shape zero. On strict normal selection the
finite likelihood has only a supremum. On the ordinary branch,
conditional on $R>0$ in the limit,
$$
 n^{-1/4}(\hat\alpha,\hat\delta)
   \Rightarrow (1/s_0,s_0)/\sqrt V,\qquad
 \sqrt n\,(\hat\mu-M_0+\beta_*s_0^2)/s_0
   \Rightarrow C-2\beta_*s_0 D+(\beta_*s_0)^3V.
$$
Indeed $\mu=M-\beta_*s^2/(1+\beta_*^2s^2 B)$, which also defines
the limiting location on the normal face.

## Physical scale held

Let $\delta=\delta_*>0$. The equality in (1) imposes
$B=(\delta_*/s)^2 T^2$. Put $a=(\delta_*/s)^2$. The unique small
solution of $T=A^2+aT^2$ is
$$
 T=\frac{2A^2}{1+\sqrt{1-4aA^2}},\qquad
 B=aT^2=a A^4+O(A^6).
$$
Thus $y=(c,d,A)$ ranges over a **full** box. Every $A\ne0$ gives
an ordinary fit including the correct held scale, and the two
orientations at $A=0$ are the same normal law. The chart is smooth
there even though the physical coefficients diverge. The derivative
of $B$ vanishes. The same global and restriction theorems give, with
$U=Z_3/(3/2)$,
$$
 \left(\sqrt n(\hat c,\hat d,\hat A),\ n^2\hat B,\
  2(L_{\max}-L_N)\right)
 \Rightarrow
 \left((C,D,U),(\delta_*/s_0)^2 U^4,\tfrac32 U^2\right).
$$
The gain tends to $\chi^2_1$ with no mass at zero, so the ordinary
maximum is attained with probability tending to one. In particular
the two signs of tilt each occur with limiting probability one half.

All the following limits hold jointly. Since $U\ne0$ almost surely,
$n\hat T\Rightarrow U^2$. Substitution in (1) gives
$$
 \begin{aligned}
 n^{-3/2}(\hat\alpha,\hat\beta)
   &\Rightarrow \frac{s_0}{\delta_*^2 |U|^3}
          (1,\operatorname{sign}U),\\
 (\hat\mu-M_0)/\sqrt n&\Rightarrow -s_0/U,\\
 \hat\gamma/n&\Rightarrow 1/(\delta_*U^2),\\
 (\hat\alpha-|\hat\beta|)/\sqrt n&\Rightarrow 1/(2s_0|U|).
 \end{aligned}
$$
The last line uses the exact cancellation
$\alpha-|\beta|=1/\{s(\sqrt T+|A|)\}$. These are pointwise
statements for fixed positive physical scale, with no assertion
about clipping, numerical cancellation or search budgets.
