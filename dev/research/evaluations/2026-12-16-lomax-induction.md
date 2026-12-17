# Constructing all Lomax maximum counts by a smooth induction

For [#80](https://github.com/JonasMoss/univariateML/issues/80). This written proof gives a second route to the Lomax sharpness result in [How many Pareto fits can win on k levels?](2026-12-16-pareto-peaks.md). A change of variables makes the equations smooth even as one observation tends to zero and its associated rate tends to infinity. We can then use the ordinary implicit function theorem at each step.

**Theorem.** For every $k\ge 1$ there are positive integer frequencies on $k$ distinct positive real levels for which exactly $k-1$ distinct finite Lomax fits maximize the likelihood. All tie the optimized exponential limit. With these same frequencies, suitable nearby levels realize any nonempty subset of these $k$ alternatives as the winners, continuing the finite fits to their nearby stationary points. Thus every finite count from $0$ to $k-1$ occurs. The observations need not be algebraic. The construction is unconditional.

## What Lean verifies

* [`global_bound`](../../lean/UnivariateML/Family/LomaxPeaks.lean) bounds the full set of maximizing shape-rate pairs and proves it finite. [`stationary_finite` and `enumerate`](../../lean/UnivariateML/Family/LomaxEnumeration.lean) give an exact comparison rule for any nonempty positive sample. Numerical isolation of the roots and deciding equality of their heights are separate questions.
* [`all_counts` and `sharp`](../../lean/UnivariateML/Family/LomaxSharp.lean) construct ordinary samples, allowing repeated observations. For a given number of distinct levels one common sample size works for every count at the exponential height. The theorem `all_counts_above` realizes every positive count strictly above that height. The construction uses positive real observations and requires no arithmetic conjecture.
* [`Chart.solve`](../../lean/UnivariateML/Family/LomaxMap.lean) applies the implicit function theorem to the extended equations. [`Chart.step`](../../lean/UnivariateML/Family/LomaxStep.lean) fixes a single sufficiently large integer and keeps a neighborhood of attainable heights and scores. [`saturated_at`](../../lean/UnivariateML/Family/LomaxSaturation.lean) identifies the full winning set.

Lean orders the rates from largest to smallest. Its `grow N` uses $N$ copies of the old sample and one new constant block, so its $N+1$ corresponds to $N$ below. In the [rescaled formulas](../../lean/UnivariateML/Family/LomaxScale.lean), `tiny` is the new observation $b$, the argument named `b` is $e^{-d}$, and `D,Y` stand for $L,W$. The proof of the counts does not require a fixed ordering of the old observations or a prescribed subset of labels.

## Profile and root count

Write $E$ for averaging with normalized frequencies $p_i$, let $m=Ex$, and put $r=e^z$. At rate $r>0$ the unique maximizing shape is $1/A$, where
$$
 A=E\log(1+rx),\qquad U=E(1+rx)^{-1}.
$$
The mean log likelihood at this shape, minus the optimized exponential height $-1-\log m$, is
$$
 F(r)=\log(rm)-A-\log A,\qquad
 \frac{d}{dz} F(e^z)=\frac{V(r)}{A},\qquad V(r)=(A+1)U-1 .
$$
These coordinates agree with [LomaxTwoPoint](../../lean/UnivariateML/Family/LomaxTwoPoint.lean), where $A$ is called `Ar` and $V=UH$. The profile extends continuously by $F(0)=0$ since $A/r\to m$. It tends to $-\infty$ as $r\to\infty$ since $A-\log r\to E\log x$.

There are at most $2k-2$ **distinct** positive stationary rates. To see this, write $H=A+1-1/U$, $a_i=1/x_i$, $D=\prod_i(r+a_i)$, $D_i=\prod_{j\ne i}(r+a_j)$ and $Q=\sum_i p_i a_i D_i$. Then $U=Q/D$ and for $r\ge 0$,
$$
 H'(r)=\frac{P(r)}{D(r)Q(r)^2},\qquad
 P=\Big(\sum_i p_iD_i\Big)Q^2-D\sum_i p_i a_iD_i^2 .
$$
The degree of $P$ is at most $3k-2$. Its values
$$
 P(-a_i)=p_i^3a_i^2D_i(-a_i)^3
$$
are nonzero and alternate in sign along the ordered poles, since the number of negative factors of $D_i(-a_i)$ is the number of poles to its right. Hence there are at least $k-1$ distinct negative roots. Also $P(0)=0$ since $U(0)=1$ and $A'(0)=-U'(0)=m$. This leaves at most $2k-2$ distinct positive roots of $H'$. Rolle's theorem starting at $H(0)=0$ gives the same bound for positive roots of $H$ and hence for positive stationary rates. In particular, $j\ge 1$ finite global fits require at least $2j-1$ distinct stationary rates by Rolle between consecutive equal heights. Thus $j\le k-1$.

## What to preserve in the induction

Anchor the largest level at $1$ and write the levels in decreasing order. Use the other $k-1$ levels and $k-1$ increasing log rates $z_j$ as the $2(k-1)$ unknowns $y$. Form the vector of residuals
$$
 R_k(y)=\big(F(e^{z_j}),V(e^{z_j})\big)_{1\le j<k} .
$$
The induction hypothesis gives positive integer frequencies and a continuously differentiable choice $y=S_k(t)$ for all sufficiently small target vectors $t$, with
$$
 R_k(S_k(t))=t .
$$
This local right inverse gives a nonsingular system at $t=0$ by the chain rule, since the dimensions agree. For $k=1$ take a single observation equal to $1$. The unique map between zero spaces gives the required right inverse.

Suppose we have $S_k$ and write $y_0=S_k(0)$. For a large integer $N$ give a new smallest observation $b$ weight $\epsilon=1/N$, multiplying the old normalized weights by $1-\epsilon$. In integer counts, multiply each old count by $N-1$ and give the new level the old total count. Introduce two new unknowns $h,d$ and set
$$
 K=\log N+\log\log N+h,\qquad T=NK,\qquad
 b=e^{-T},\qquad z_*=T+\log K+d .
$$
For bounded $h,d$ the new level tends to zero and the new log rate tends to infinity.

## Smooth extension of all equations

Replace the three quantities
$$
 \epsilon=\frac1N,\qquad u=\frac1{\log N},\qquad v=\frac{\log\log N}{\log N}
$$
by **independent** real parameters near $(0,0,0)$. All identities with the sample below hold on the sequence of actual parameter triples. Off this sequence we need only smooth extensions of the residuals.

Let $C=1+v+uh$ and define
$$
 \phi(t)=
 \begin{cases}
   e^{-1/t} & t>0,\\
   0 & t\le 0.
 \end{cases}
$$
This function is smooth at every real argument (Mathlib's `expNegInvGlue.contDiff`). Put
$$
 b=\phi(\epsilon u/C),\qquad
 b_1=\phi\big(\epsilon u/(C-\epsilon)\big),\qquad
 w=b\,u e^{-d}/C,\qquad
 m_*=(1-\epsilon)m+\epsilon b .
$$
On the actual sequence $C=uK$, $T=C/(\epsilon u)$, $b_1=N e^{-T}$ and $w=e^{-z_*}$. The identity for $b_1$ uses $(C-\epsilon)/(\epsilon u)=T-\log N$.

At each old rate, replace $A,U,m$ by
$$
 (1-\epsilon)A+\epsilon\log(1+rb),\qquad
 (1-\epsilon)U+\frac{\epsilon}{1+rb},\qquad m_* .
$$
These substitutions are smooth around the original solution and give the old residuals at $(0,0,0)$ independently of $h,d$.

At the new rate write $A_*,U_*$ for the averages on the enlarged sample. In the following formulas $E$ continues to average over **old** observations only. Define
$$
 \begin{aligned}
 G&=(1-\epsilon)E\log(x+w)+\epsilon\log(1+u e^{-d}/C),\\
 L&=(1-\epsilon)C+\epsilon\big(v+u\log C+ud+uG\big),\\
 W&=(1-\epsilon)b_1\frac{e^{-d}}C\,E\frac1{x+w}
          +\frac1{u+C e^d}.
 \end{aligned}
$$
Then on the actual sequence
$$
 A_*=z_*-K+G,\qquad L=\epsilon u A_*,\qquad W=\frac{U_*}{\epsilon u}.
$$
Indeed the individual logarithms are $z_*+\log(x+w)$ on the old sample and $z_*-T+\log(1+u e^{-d}/C)$ on the new level. For $L$ use $u\log K=v+u\log C$. For $W$ the old reciprocal terms are $w/(x+w)$ and the new term is $1/(1+Ke^d)$.

Consequently the new height and score equations have the exact expressions
$$
 F_*=h+\log m_*-G-\log L,\qquad V_*=(L+\epsilon u)W-1 .
$$
Here $K+\log(\epsilon u)=h$ on the actual sequence. All denominators and logarithm arguments in the extended expressions are positive in a neighborhood of the base point, including for sufficiently small signed perturbations of the three parameters. At their origin $L=1$, $G=E\log x$ and $W=e^{-d}$. The new residuals become
$$
 h+\log m-E\log x,\qquad e^{-d}-1.
$$

## Solving the equations and preserving regularity

We can make the limiting map exactly the identity. In the extended system use unknowns $(t,a,c)$ near zero and substitute
$$
 y=S_k(t),\qquad h=a+E\log x-\log m,\qquad d=-\log(1+c).
$$
Here $x,m$ are the old levels and mean at $S_k(t)$. Write $\Psi(\lambda,t,a,c)$ for the resulting residual vector, with $\lambda=(\epsilon,u,v)$. The formulas at zero parameters give
$$
 \Psi(0,t,a,c)=(t,a,c)
$$
on a neighborhood. Thus the derivative with respect to the unknowns is the identity at the origin. Apply the implicit function theorem to
$$
 \Psi(\lambda,t,a,c)-s=0
$$
with parameters $(\lambda,s)$. We obtain a continuously differentiable solution $(t,a,c)$ near zero, equal to zero at the origin. Equivalently one can use the inverse function theorem on $(\lambda,t,a,c)\mapsto(\lambda,\Psi(\lambda,t,a,c))$, whose derivative there is block triangular with identity diagonal.

Choose a sufficiently large integer $N$ and specialize to its actual triple $\lambda$. At target $s=0$ the old levels stay positive and both old orderings persist by continuity. The quantities $h,d$ remain bounded along the sequence, so $b$ lies below all old levels and $z_*$ above all old log rates. Keep this $N$ fixed. Mapping the solution at target $s$ back to the levels and log rates defines $S_{k+1}(s)$, continuously differentiable near zero. The strict orderings and positivity persist for sufficiently small $s$. The exact identities on the actual sequence give $R_{k+1}(S_{k+1}(s))=s$. This completes the induction.

## Globality and every intermediate count

Keep one fixed witness rate in each gap between successive candidates, including the first gap from zero. Require the profile at each witness to be negative at target zero. There is nothing to check at one level. For the induction step, first choose a fixed rate $M$ above all the old rates with $F(M)<0$, using the losing right tail. At every old witness and at $M$ the new profile converges to its previous value. The old rates converge to their previous positions and the new rate tends to infinity. Thus the old witnesses still work, and $M$ is a witness for the new gap. This is the [ordering argument](../../lean/UnivariateML/Family/LomaxGeometry.lean) used in Lean.

The map $S_k$ now lets us prescribe all sufficiently small height differences $F(r_j)=\delta_j$ while keeping all $V(r_j)=0$. The ordered rates and levels vary continuously. For small enough changes all the fixed witnesses remain in their gaps and strictly below every candidate height, with $F(0)=0$ unchanged.

Each closed gap therefore has a minimum in its interior. These $k-1$ stationary minima and the $k-1$ designated stationary points exhaust the stationary rate bound. Every finite global maximum must occur at a designated rate, since each minimum loses to both its neighbors. The extended profile attains a maximum by continuity at zero and the loss in the right tail. Hence its winning heights are exactly the largest entries of $(0,\delta_1,\ldots,\delta_{k-1})$. This also handles $k=1$, with the endpoint alone.

To retain the endpoint, prescribe zero for selected finite winners and a small negative value for the rest. To exclude the endpoint, give the selected nonempty set of finite winners a common small positive height and all others zero. The unique optimizing shape at each rate transfers the counts to the two-parameter Lomax likelihood. The endpoint itself contributes no finite fit.
