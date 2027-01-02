# The cutoff is a supremum over limit experiments

Part of [Uniform Wilks sets](README.md). [Checks](check_limits.py). Written 2027-01-02. Not reviewed.

**Status.** Written proofs. Lemma 1 is the usual subsequence argument for uniform size, and the form of the limits in Proposition 1 is classical (Le Cam). We recall both and have not looked them up for this chapter. Theorem 26 and the two ways to check its condition (S) are proved here.

**Answer.** Take any sequence of truths, drifting or not. After rescaling by $\sqrt n\times$ Hellinger distance, a subsequence of the models tends to a limit experiment, which is a product of a Gaussian and a Poisson part. If suprema over the model and over the null are not lost on the way, then
$$D_\varphi\Rightarrow2\Bigl\{\sup_T\log L-\sup_F\log L\Bigr\},\tag{1}$$
where $T$ is the limit of the model and $F$ the limit of the null. The smallest uniformly valid cutoff is the supremum of the 95 percent quantiles of these laws.

- That $c^*$ is the supremum of the quantiles of the limit laws of $D_\varphi$ needs **no** conditions.
- That the limit laws are those of the limit experiment needs two: far fits lose, and **(S)** the suprema are nearly attained on finite nets.
- (S) is not a formality. There is a model with continuous densities, log-likelihoods and bracketing numbers as good as one likes for [Theorem 13](finiteness.md#the-theorem), whose limit experiment gives $5.99$ and whose cutoff is $10.60$ ([example](#why-s-is-needed)).
- No continuity or smoothness of $\varphi$ is needed.

## The cutoff and the limit laws

Let $M_n$ be models, possibly changing with $n$, and $D_n$ any statistic with values in $[0,\infty]$. Let $\mathcal L$ be the set of all weak limits in $[0,\infty]$ of the laws of $D_{n}$ under $p_{n}$, over all sequences $p_n\in M_n$ and all subsequences of $n$. For a law $L$ let $q(L)=\inf\{c:L(c,\infty]\le\alpha\}$. A cutoff $c$ is *valid* if $\limsup_n\sup_{p\in M_n}P_p(D_n>c)\le\alpha$.

**Lemma 1.** Put $c^*=\sup_{\mathcal L}q(L)\in[0,\infty]$. Every $c>c^*$ is valid and no $c<c^*$ is. If $0<c^*<\infty$ there is a worst sequence: an $L\in\mathcal L$ with $L[c^*,\infty]\ge\alpha$.

*Proof.* Laws on the compact space $[0,\infty]$ are weakly compact, so every sequence has a subsequence with a limit in $\mathcal L$.
If $c<c^*$, some $L\in\mathcal L$ has $L(c,\infty]>\alpha$. The set is open, so the rejection probability stays above $\alpha$ along the sequence that gives $L$.
If $c>c^*$ is not valid, some sequence has $P(D_n>c)\to\beta>\alpha$. A further limit $L$ has $L[c,\infty]\ge\beta$. But $q(L)<c$, so $L(c',\infty]\le\alpha$ for some $c'<c$, a contradiction.
For the last part, $\mathcal L$ is closed by a diagonal argument. Take $L_k$ with $q(L_k)\to c^*$ and a weak limit $L$. For $c<c^*$, $L_k(c,\infty]>\alpha$ for large $k$, so $L[c,\infty]\ge\alpha$. Let $c\uparrow c^*$. $\square$

So the problem is to find the limit laws.

## The limit experiments

Let $p_n\in M_n$ be the truths, $X_1,\dots,X_n$ independent from $p_n$, and for $p\in M_n$
$$d_n(p,p')=\sqrt n\,h(p,p'),\quad h^2=\int(\sqrt p-\sqrt{p'})^2,\qquad\ell_n(p)=\sum_i\log\frac{p(X_i)}{p_n(X_i)},\quad L_n=e^{\ell_n}.$$
Write $B(r)=\{d_n(p,p_n)\le r\}$.

**Proposition 1.** Let $p_n^1,\dots,p_n^m\in B(r)$. Along a subsequence $(L_n(p_n^j))_j$ converges in law to some $(L_j)_j$ with $EL_j\le1$, and all $d_n$ among the points converge. The limit has the form
$$\log L_j=-d_j^2+G_j-\tfrac14\operatorname{Var}G_j+\int y_j\,(N-\nu)(dy)+\int\{2\log(1+\tfrac{y_j}2)-y_j\}\,N(dy),\tag{2}$$
where $d_j=\lim d_n(p_n^j,p_n)$, $G$ is a centred Gaussian vector and $N$ an independent Poisson process with intensity $\nu$ on $[-2,\infty)^m\setminus\{0\}$, with $\operatorname{Var}G_j+\int y_j^2d\nu\le4d_j^2$.

*Proof.* Put $Y_{ij}=2\{\sqrt{p_n^j/p_n}(X_i)-1\}\ge-2$. Then $E\,Y_{ij}^2\le4h^2\le4r^2/n$ and $nEY_{ij}=-d_n(p_n^j,p_n)^2$. The vectors $Y_i$ are a null array with bounded total variance. So along a subsequence $\sum_iY_i$ tends to an infinitely divisible vector with Gaussian part $G$ and Lévy measure $\nu$. The means converge as well, because $nE|Y_{ij}|1\{|Y_{ij}|>K\}\le4r^2/K$.
Now $\ell_n(p_n^j)=\sum_iY_{ij}+\sum_ig(Y_{ij})$ with $g(y)=2\log(1+y/2)-y$. Near $0$, $g(y)=-y^2/4+O(|y|^3)$. The sum over $|Y_{ij}|\le\epsilon$ tends to $-\frac14\operatorname{Var}G_j$ plus an error that vanishes with $\epsilon$, by the law of large numbers for the truncated squares. The larger terms converge to the sum over the points of $N$, jointly. At $y=-2$ the limit is $\log L=-\infty$, which is allowed. $EL_j\le1$ is Fatou's lemma. $\square$

Thus there are two sources of randomness.

- **Gaussian part.** Many observations, each with little to say. If $nP\{|\sqrt{p/p_n}-1|>\epsilon\}\to0$ for the members in question, there is no other part. Then $\log L_j=\langle Z,v_j\rangle-\frac12|v_j|^2$ with $d_j=|v_j|/2$.
- **Poisson part.** A bounded number of observations that each change the likelihood by a factor. Walls, knees and rare counts are of this kind.

Countably many sequences converge together along a diagonal subsequence. Let $T$ be the completion, in the limit $d$, of a family of limit points. The map $t\mapsto L_t$ extends to $T$, continuously in $L^1$. Indeed
$$E|L_n(p)-L_n(p')|\le\int|\textstyle\prod p-\prod p'|\le2\,d_n(p,p'),$$
since the squared Hellinger distance of the products is at most $n\,h^2$.

For an uncountable index set $\sup_TL$ depends on the version of the process. The **essential supremum** does not: it is the smallest random variable that almost surely dominates each $L_t$, and it is the supremum over some countable set. All suprema in the limit are meant this way.

## The theorem

Let $\varphi$ be any function on $M_n$, $F_n=\{p\in M_n:\varphi(p)=\varphi(p_n)\}$ and $D_n=2\{\sup_{M_n}\ell_n-\sup_{F_n}\ell_n\}$. Two conditions, for the sequence $p_n$:

- **(T), tight.** $\sup_{M_n}\ell_n$ is bounded in probability, and for every $\delta>0$ there is $r$ with $\limsup_nP(\sup_{M_n\setminus B(r)}\ell_n\ge0)\le\delta$.
- **(S), separable.** For $S_n=M_n$ and for $S_n=F_n$: for all $r,\epsilon,\delta>0$ there are $m$ and sets $S_n'\subset S_n\cap B(r)$ of at most $m$ points with
$$\limsup_nP\Bigl(\sup_{S_n\cap B(r)}\ell_n>\max_{S_n'}\ell_n+\epsilon\Bigr)\le\delta.$$

**Theorem 26 (limits).** Let (T) and (S) hold. Then every subsequence has a further subsequence along which (1) holds. Here $T\supset F$ are the sets of limits of $d_n$-bounded sequences in $M_n$ and in $F_n$, and $L$ is a process of the form (2). Both suprema are finite and nonnegative.

Hence, if (T) and (S) hold for all sequences of truths,
$$c^*=\sup\;\bigl\{95\%\text{ quantile of }2(\sup\nolimits_T\log L-\sup\nolimits_F\log L)\bigr\},\tag{3}$$
over all limit experiments $(T,F,L)$ of the model.

*Proof.* Use (S) for $r=\epsilon^{-1}=\delta^{-1}=k$, $k=1,2,\dots$. Adding points to $S_n'$ does no harm, so the nets may be taken nested in $k$ and may contain $p_n$. By Proposition 1 and a diagonal argument, all net points converge together along a subsequence, in $d_n$ and in the law of $L_n$. Let $T_k\supset F_k$ be the limits of the nets, and
$$A_k=\max_{T_k}\log L\ge0,\qquad B_k=\max_{F_k}\log L\ge0 .$$
These increase to some $A,B$. By (T), $A_k$ is bounded in probability uniformly in $k$, so $B\le A<\infty$.

By (T), with probability at least $1-\delta$ no fit outside $B(k)$ has $\ell_n\ge0$ when $k$ and $n$ are large, while $\ell_n(p_n)=0$. So both suprema are attained inside, up to any error. By (S) they differ there from the maxima over the nets by at most $1/k$, with probability at least $1-2/k$ in the limit. The maxima over the nets converge jointly to $(A_k,B_k)$ by the continuous mapping theorem. Let $k\to\infty$ (Billingsley, Theorem 3.2): $D_n\Rightarrow2(A-B)$.

It remains that $A=\sup_T\log L$ and $B=\sup_F\log L$. The inequalities $\le$ are clear. Let $t\in F$ be the limit of $p_n'\in F_n\cap B(r)$. Pass to a further subsequence along which $L_n(p_n')$ converges jointly with the nets. By (S) and the portmanteau theorem, for $k\ge r$
$$P\{\log L_t>\max_{F_k}\log L+1/k\}\le\liminf_nP\{\ell_n(p_n')>\max\ell_n+1/k\}\le1/k.$$
So $\log L_t\le B$ almost surely. The same works for $T$. Equation (3) is Lemma 1. $\square$

The limit of the null is a set of limits of points of the null. This is the continuity problem of the earlier chapters, and (S) for $F_n$ is all that is left of it. Nets must lie **in the null**.

**Corollary (Gaussian limits).** If the Poisson part vanishes, then $T$ and $F$ are closed subsets $K_F\subset K$ of a Hilbert space and
$$D_n\Rightarrow\operatorname{dist}(Z,K_F)^2-\operatorname{dist}(Z,K)^2 .$$
So everything in the [criterion](criterion.md) is geometry of $K$ and $K_F$.

*Proof.* $\log L_v=\langle Z,v\rangle-\frac12|v|^2=\frac12|Z|^2-\frac12|Z-v|^2$, read with $Z$ projected on a finite-dimensional space that contains the net, and then in the limit. $\square$

## Checking (T)

**Proposition 2.** (N) and (F$_\lambda$) of [Theorem 13](finiteness.md#the-theorem) give (T) for every sequence of truths, if the integrals in (F$_\lambda$) are at most $1-\eta$ for a fixed $\eta>0$.

*Proof.* The proof of Theorem 13 bounds $E\sup\prod(p/p_0)^\lambda$ over the near fits with $\sqrt n\,h\ge r$ by the tail of a convergent series, which tends to $0$ as $r\to\infty$, uniformly in $n$ and $p_0$. The far fits give at most $(1-\eta)^{n-n_1}A\to0$. Use Markov's inequality. The first half of (T) is Theorem 13 itself. $\square$

The stronger form of (F$_\lambda$) costs nothing in Lemmas 1 and 2 of that chapter. Outside a large compact set of parameters the integrals there are at most $\frac12$, and inside they are at most $1-c_\lambda s_1^2+\varepsilon^\lambda$.

## Checking (S)

**Proposition 3 (equicontinuity).** Let $S_n\cap B(r)$ be totally bounded in some metric, uniformly in $n$. Suppose that for some $\gamma>0$ the processes $L_n^\gamma$ are asymptotically equicontinuous in probability on it. Then (S) holds for $S_n$.

*Proof.* Take a $\rho$-net. With high probability $\sup L_n^\gamma\le\max_{\rm net}L_n^\gamma+\epsilon$. The supremum is at least $1$, as $p_n\in S_n$. So its logarithm exceeds that of the maximum by at most $C_\gamma\epsilon$. $\square$

With $d$ coordinates $t$, Kolmogorov's criterion $E|L_n^{1/m}(t)-L_n^{1/m}(t')|^m\le C|t-t'|^{q}$ with $q>d$ is enough. This is the route of Ibragimov and Has'minskii for regular models. It fails at walls, where $L_n$ jumps.

**Proposition 4 (concavity).** Let $S_n\cap B(r)\subset C_n\subset S_n\cap B(r')$ for some $r'$. In suitable coordinates let $C_n$ be a convex subset of a bounded set in $\mathbb R^d$, the bound and $d$ not depending on $n$, and let $\ell_n$ be concave on it, with the value $-\infty$ allowed. Suppose that for every $\delta$ there are $\rho,K>0$ such that with probability at least $1-\delta$, for large $n$, $C_n$ contains a random ball of radius $\rho$ on which $\ell_n\ge-K$. If $\sup\ell_n$ is bounded in probability, then (S) holds.

*Proof.* Let $b$ be the ball, $0<s<1$ and $p\in C_n$. As $C_n$ is convex, $(1-s)p+s\,b$ is a ball of radius $s\rho$ in $C_n$. A net of mesh $s\rho$, whose size depends on $s\rho$ and the bound only, has a point $p'$ in it. By concavity $\ell_n(p')\ge(1-s)\ell_n(p)-sK$. For $\ell_n(p)\ge0$ the loss is at most $s\{\sup\ell_n+K\}$, which is small for small $s$. $\square$

In (S) the net may use $r'$ in place of $r$, since the proof of the theorem only needs nets in some ball. Walls are no obstacle here: the maximum may sit on the edge of the region where $\ell_n$ is finite, and the net approaches it from inside. For a null the ball is taken inside the null, in its own dimension.

## Why (S) is needed

**Example (spike).** For $\theta\in\mathbb R$ let $X-\theta$ have density proportional to
$$e^{-y}\{1+9\cdot1(y<\omega_n)\},\qquad y>0,$$
with $\omega_n\to0$ very fast, say $\omega_n=e^{-n}$. Let the null be a fixed $\theta_0=0$.

- *Limit experiment.* The spike has mass about $9\omega_n$ and $n\omega_n\to0$. So the limit is the shifted exponential: $L_t=e^t1\{t<U\}$ with $U$ exponential and $t=n\theta$. This gives $D=2U$, which is $\chi^2_2$ with cutoff $2\log20=5.99$.
- *The statistic.* Put $\theta=X_{(1)}$. The smallest observation falls in the spike of the fitted density, although it is not in the spike of the true one. So
$$D_n\Rightarrow2U+2\log10,\qquad c^*=2\log20+2\log10=10.60 .$$
The cutoff $5.99$ has size $\frac12$.
- *(N) and (F) hold.* For $\theta$ in an interval of length $\epsilon$ there is an upper bracket with squared Hellinger error at most $C\epsilon$, with $C$ not depending on $\omega_n$: if $\epsilon\ge\omega_n$, a spike of height $10$ over the whole interval costs a multiple of its length, and if $\epsilon<\omega_n$ the bracket differs from a member's own spike only on pieces of length $\epsilon$. In the other direction $h^2\ge c|\theta-\theta'|$ for $|\theta-\theta'|\le1$, because of the wall. So (N) holds with $d=2$. For fits with $|\theta|$ large use the same brackets on unit intervals, whose integrals in (F$_\lambda$) decay exponentially in $|\theta|$.

So finite complexity makes the cutoff finite, but does not make the limit experiment right. What fails is (S): no finite set of $\theta$ chosen in advance contains one with its spike on an observation. In words, the fit uses a feature of the density too narrow to be seen in the limit. The collapse of a mixture component or of the Student t on one observation is the extreme form.

## Use

To find $c^*$ for a parameter of a given family:

1. List the sequences of truths up to symmetry, and their limit experiments. Proposition 1 says what to look for: which members have likelihood ratios with few large terms, and which have many small ones.
2. Find the limit of the null for each.
3. Check (T), usually by Lemma 1 or 2 of [finiteness](finiteness.md#checking-the-two-conditions), and (S).
4. Take the largest quantile.

**A worked example.** The exponential with free shift $\theta$ and rate $a$. By symmetry one truth is enough, $\theta=0$ and $a=1$. With $t=n\theta$ and $a=1+b/\sqrt n$ the limit is
$$\log L=\bigl(t\ \text{if }t\le U,\ \text{else}-\infty\bigr)+bG-\tfrac12b^2 .$$
This is a Poisson factor times a Gaussian factor. Near the truth take the coordinates $a$ and $a\theta$, suitably scaled. The log-likelihood $n\log a-a\sum x_i+na\theta$ is concave in them, and the constraint $a\theta\le a\,x_{(1)}$ is linear. So Proposition 4 applies to the model and, with $a$ or $\theta$ held, to the nulls. The cutoffs are $5.99$ for $\theta$, $3.84$ for $a$ and $7.81$ for both, since $\chi^2_2+\chi^2_1=\chi^2_3$.

**How the other chapters fit.** They proved (1) family by family. This is where their limits stand in the list.

| Limit experiment | Examples |
|---|---|
| Gaussian, $K$ with flat faces | [criterion](criterion.md), [Gompertz and smooth functions](interest.md), [Student t](student-t.md) with $\nu\ge1$ |
| Gaussian, $K$ curved or singular | $\omega$ at zero slant in the [skew normal](skew-normal.md), the [GB2](gb2.md) at the lognormal |
| Gaussian for an index times Poisson for the rest | [gamma](gamma.md), [Lomax](lomax.md), [vanishing index](vanishing-index.md), [lost knee](lost-knee.md), [GB2 with a vanishing tail](gb2-knee.md), the half-normal end of the [skew normal](skew-normal.md), the uniform end of the [generalized Pareto](generalized-pareto.md) |
| Poisson only | [rare counts](rare.md) in one-parameter families |
| None: (T) fails | [Student t](student-t.md) without a bound, [negative binomial with extra zeros](finiteness.md#too-few-informative-observations) |

In the last row Lemma 1 still holds, with $c^*=\infty$.

The theorem does not replace those proofs. Their work is steps 1 and 3, above all the uniform control near the knee.

**Prior work, from recall.** Andrews, Cheng and Guggenberger reduce the uniform size of a test to limits along drifting sequences, which is Lemma 1. Le Cam's theory gives compactness of experiments and Proposition 1, also in work by Strasser and by Janssen, Milbrodt and Strasser. Convergence of the likelihood ratio statistic to that of the limit experiment is classical for regular models and for the non-regular ones of Ibragimov and Has'minskii. We have not searched for a statement with arbitrary nulls and drifting truths like Theorem 26.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- (S) for knees from one general argument. There $L_n$ is continuous except at walls, and in the chapters this is handled by hand. A combination of Propositions 3 and 4 should do it.
- A condition for (S) in terms of brackets alone. By the example it must limit how much one observation can gain over a small Hellinger ball.
- A way to list all limits of a family automatically, at least for densities $e^{-r}$ with a compact set of shapes.
