# A recipe for any function of any family

Part of [Uniform Wilks sets](README.md). [Simulation](check_recipe.py). Written 2027-01-02. Reviewed once by an independent AI agent, corrections included.

**Answer.** [Theorem 27](interest.md#any-function-one-limit-per-family) turns the cutoff of any function into geometry, once conditions (H1) to (H3) hold for the family. This chapter gives conditions that are easy to check and imply them. The recipe:

1. Transform the data so that the family is simple, usually by a logarithm.
2. Use the group of the family to normalize the truths. List the limits of the normalized truths, the edges included.
3. Put each limit under a type: [regular](#the-regular-type), [endpoint](#the-endpoint-type), [one count](#the-one-count-type), [vanishing index](vanishing-index.md#every-function-of-the-parameters) or [lost knee](lost-knee.md#every-function-of-the-parameters).
4. For a function, find the limits $F$ of its level sets in each type. The cutoff is the largest 95 percent quantile of $D(F)$.

Steps 1 to 3 are done once per family. They are complete for the families [below](#families). The full-vector cutoff is valid for every function.

**Status.** Theorems 29 to 32 have written proofs. Theorem 29 is a short corollary. Theorem 30 is standard in substance: van der Vaart (*Asymptotic Statistics*, 1998), Theorems 5.39 and 16.7, made uniform over truths and with edges. The limit in Theorem 31 is that of Chernozhukov and Hong, see [prior work](limits.md#prior-work). The constants $6.06$ and $5.14$ and the Poisson value $6.185$ are computed. (The Poisson law has atoms, so in use round $6.185$ up to $6.19$.)

## Gluing

A **type** is a limit process $\ell$ on a space $H$ for which every closed set is [visible](interest.md#visibility-is-automatic-for-walls).

**Theorem 29 (gluing).** Let $\mathcal T$ be a set of types, each of which arises. Suppose every sequence of truths $p_n\in M$ has a subsequence and one-to-one bimeasurable maps $\tau_n$ of the data such that $\tau_nM$ with the truths $\tau_np_n$ satisfies (H1) to (H3) with a limit $\ell\in\mathcal T$.

1. For every function $\varphi$ on $M$, $c^*(\varphi)=\sup_{\ell\in\mathcal T}c_\ell(\varphi)$. Here $c_\ell(\varphi)$ is the supremum of the 95 percent quantiles of $D(F)$ over the limits $F$ of the level sets along sequences with limit $\ell$. With finitely many types the supremum over them is a maximum.
2. $c^*(\varphi)\le\sup_{\ell}q(D_\ell(\{o\}))$, with equality if $\varphi$ is one-to-one. This is the **full-vector cutoff**.
3. Let $M'\subset M$, for example with some parameters held or bounded, and let the truths lie in $M'$. If $M'$ has the limit $T'$ in the local coordinates, the statistic within $M'$ tends to $2\{\sup_{T'}\ell-\sup_F\ell\}$, with $F$ the limit of the level sets within $M'$.
4. If $\tau$ is a fixed one-to-one map, $\tau M$ has the same types as $M$.

*Proof.* A one-to-one map leaves all likelihood ratios unchanged, if the versions of the densities are mapped along. So $D_\varphi$ is the same in $\tau_nM$, for the function $\varphi\circ\tau_n^{-1}$, and Theorem 27 allows functions that change with $n$. This gives 1 and 4. In 2 a one-to-one $\varphi$ has $F_n=\{o_n\}$. For 3, the proof of Theorem 27 finds the limit of the supremum over any sets $F_n\ni o_n$ with a visible limit. Use it for $M'$ and $F_n$ jointly. $\square$

**The group moves the function.** A group with $gM=M$ normalizes the truths, and $\ell$ is then the same for all of them. But the function becomes $\varphi\circ g_n^{-1}$, so its level sets must be followed over the whole group. The power family shows that this matters. It has one truth up to the group. At every fixed truth its mean has the limit $\chi^2_1$, and yet the mean needs $6.06$ ([below](#endpoint-families)).

**Lemma 1 (level curves).** Let the local coordinates be Euclidean with $T_n$ convex, and let $\varphi_n(t)=\varphi(p_{n,t})$ be $C^1$ with nonzero gradient. Suppose the angle between $\nabla\varphi_n(t)$ and $\nabla\varphi_n(o_n)$ tends to zero uniformly on compact sets, and let $a$ be the limit of the directions of $\nabla\varphi_n(o_n)$. If $T_n\to\mathbb R^d$ and $o=0$, then $F=a^\perp$. If $T$ is a half-space with a normal not parallel to $a$, then $F=T\cap(o+a^\perp)$.

*Proof.* Let $w\perp a$. On a fixed ball the gradient stays within a small angle $\epsilon_n$ of $a$. So $\varphi_n$ increases from $o_n$ in directions $w+ca$ and decreases in directions $w-ca$ when $c>2\epsilon_n|w|$. By continuity the level set has a point between, and no point of the ball farther than $O(\epsilon_n)$ from the hyperplane. In a half-space do this at inner points, along segments in $T_n$, and take closures. $\square$

In a regular Gaussian type this gives $\chi^2_1$ and $3.84$ without an edge, and the [one-face cutoff](criterion.md#case-2-one-smooth-face) $c(\rho)\le4.23$ with one. Scaling $\varphi_n$ is not needed, and the gradient may tend to zero or infinity as long as its direction settles.

## The regular type

Write $s=\sqrt f$, and $\|\cdot\|$ for the norm of $L^2(\nu)$. The models $M_n$ may depend on $n$, as they do after a transformation that is not a symmetry. Near the truth $M_n$ consists of densities $f_{n,\theta}$ with $\theta\in\Theta_n$, and it may have any other members. The truths $\theta_n$ converge to $\theta_*\in\mathbb R^d$. Let $B$ be a closed ball around $\theta_*$ with $\Theta_n\cap B$ closed, convex and containing a ball of a fixed radius, and let $\sqrt n(\Theta_n-\theta_n)\to T$. A subsequence always has such a limit.

- **(A1) Smooth roots.** $|s_{n,\theta}(x)-s_{n,\theta'}(x)|\le|\theta-\theta'|\,G(x)$ on $\Theta_n\cap B$, with $\int G^2<\infty$. At each $\theta$ the root is differentiable in $\theta$ for almost every $x$, with gradient $\dot s_{n,\theta}$. If $\theta_n'\to\theta_*$, then $s_{n,\theta_n'}\to s_*$ and $\dot s_{n,\theta'_n}\to\dot s_*$ almost everywhere.
- **(A2) Positive limit, information.** $s_*>0$ almost everywhere, and $I=4\int\dot s_*\dot s_*^\top$ is nonsingular.
- **(A3) Far fits lose.** For each $\varepsilon>0$, $P(\ell_n\ge0$ for some member of $M_n$ other than the $f_{n,\theta}$ with $|\theta-\theta_n|<\varepsilon)\to0$.

Here $2\dot s$ is the score times $s$. So (A1) asks for scores that are continuous in the parameters, with $\text{score}^2f$ locally dominated by an integrable function. A kink at one point of $x$ is allowed.

**Theorem 30 (regular type).** (A1) to (A3) imply (H1) to (H3) in the coordinates $h=\sqrt n(\theta-\theta_n)$, with
$$\ell(h)=\Delta\cdot h-\tfrac12h^\top Ih\ \text{ on }T,\quad-\infty\text{ elsewhere},\qquad\Delta\sim N(0,I).$$
Every closed set is visible. If the edges of $\Theta_n$ are flat in $\theta$, $T=\{h:b_j\cdot h\ge-\delta_j\}$ with $\delta_j=\lim\sqrt n\operatorname{dist}_j\in[0,\infty]$, where $\operatorname{dist}_j=b_j\cdot\theta_n-\beta_j$ for the edge $b_j\cdot\theta\ge\beta_j$.

*Proof.* Write $s_n=s_{n,\theta_n}$, $u=\theta-\theta_n$ and $Y_i(\theta)=2\{s_{n,\theta}/s_n-1\}(X_i)$. The gradient is bounded by a multiple of $G$, since the admissible directions contain a ball. So almost sure convergence gives convergence in $L^2$.

*Expansion.* On a segment the root is Lipschitz, so it is the integral of its derivative, and $|u\cdot\dot s|\le|u|G$. By Fubini $s_{n,\theta}-s_n=\int_0^1u\cdot\dot s_{n,\theta_n+vu}dv$ almost everywhere. Hence, uniformly in $\theta\to\theta_*$,
$$\|s_{n,\theta}-s_n-u\cdot\dot s_n\|=o(|u|),\qquad E\,Y_i(\theta)=-\|s_{n,\theta}-s_n\|^2=-\tfrac14u^\top Iu+o(|u|^2).\tag{1}$$
The second identity uses that both masses are one. It also shows $\int\dot s_ns_n=0$, as the admissible $u$ span $\mathbb R^d$.

*Integrability.* Let $g_i=G(X_i)/s_n(X_i)$. Then $E\,g_i^21\{g_i^2>K\}\le\int G^21\{G^2>Kf_n>0\}$. Since $f_n\to f_*>0$, this is small for large $K$, uniformly in large $n$. So $\max_ig_i=o_P(\sqrt n)$ and $n^{-1}\sum g_i^2=O_P(1)$.

*Fluctuations.* The functions $2s_{n,\theta}/s_n$ with $|\theta-\theta_n|\le\delta$ are Lipschitz in $\theta$ with the constant $2g$. By van der Vaart (1998), Example 19.7 and Corollary 19.35,
$$E\sup_{|u|\le\delta}\Bigl|\sum_i\{Y_i(\theta)-EY_i(\theta)\}\Bigr|\le C\sqrt n\,\delta.\tag{2}$$
The constant depends on $d$ and $\int G^2$ only. For pairs $\theta,\theta'$ with $\sqrt n|u|,\sqrt n|u'|\le R$ and $\sqrt n|\theta-\theta'|\le\eta$ the same results give at most $J(\eta)$ for the difference, with $J(\eta)\to0$ as $\eta\to0$.

*(H1), (H2).* Let $|h|\le R$. Since $\max_i|Y_i|\le2Rn^{-1/2}\max g_i\to0$, $\ell_n=\sum Y_i-\frac14(1+o_P(1))\sum Y_i^2$. By (1), $\sum Y_i-\sum EY_i-\Delta_n\cdot h\to0$ in $L^2$ at each $h$, where $\Delta_n=n^{-1/2}\sum2\dot s_n/s_n(X_i)$. The bound $J$ makes this uniform in $h$. By (1) also $\sum EY_i\to-\frac14h^\top Ih$, and $\sum Y_i^2\to h^\top Ih$ by the law of large numbers, uniformly since its increments are at most $C_R|h-h'|n^{-1}\sum g_i^2$. So $\ell_n=\Delta_n\cdot h-\frac12h^\top Ih+o_P(1)$ uniformly on bounded sets of $T_n$, and $\Delta_n\Rightarrow N(0,I)$ by Lindeberg's theorem. This implies (H1) and (H2), because $T_n\to T$.

*(H3).* Since $\log y\le2(\sqrt y-1)$, $\ell_n\le\sum Y_i$. By (1) and (A2) $nEY_i\le-cn|u|^2$ for $|u|\le\varepsilon$. By (2) and Markov's inequality the probability of $\ell_n\ge0$ somewhere with $2^jR\le\sqrt n|u|\le2^{j+1}R$ is at most $C2^{j+1}R/(cR^24^j)$. The sum over $j$ is at most $C'/R$. Fits with $|u|\ge\varepsilon$ are excluded by (A3). The limit is continuous on $T$, so all closed sets are visible. $\square$

**None of the conditions can be dropped.**

- *The envelope in (A1).* Let $f_\theta=(1-\theta^4)\{1+\theta(2x-1)\}$ on $[0,1]$ plus a spike of mass $\theta^4$ on $[\theta,\theta+w]$, $w=e^{-1/\theta^2}$, for $0\le\theta\le\frac12$. At $\theta=0$ the model is differentiable in quadratic mean with information $\frac13$. Put $\theta$ at the smallest observation, which is of order $1/n$. The spike gains $\theta^{-2}$, of order $n^2$, and $D\to\infty$.
- *$s_*>0$.* For a Bernoulli variable with success probability $\theta^2$ the roots $(\sqrt{1-\theta^2},\theta)$ are smooth, and $I=4$ at $\theta=0$. But truths with $n\theta_n^2\to\kappa$ have Poisson limits. This is the [one-count type](#the-one-count-type).
- *Nonsingular $I$.* The folded normal at $\mu=0$ in the coordinates $(\mu,\sigma)$. Other coordinates repair it [below](#regular-families).
- *(A3).* The [Student t](student-t.md) without a lower bound on $\nu$. Each truth satisfies (A1) and (A2), and the cutoff is infinite.

**Lemma 2 (far fits).** Given (A1) and (A2), suppose the $f_{n,\theta}$ contain every member near the limit: if $g_n\in M_n$ tends to $f_*$ in $L^1$ along a subsequence, then there $g_n=f_{n,\theta'_n}$ with $\theta'_n\to\theta_*$. Then (A3) holds if one of these does.

1. *Concavity.* In some coordinates $M_n$ is convex and $\ell_n$ concave, and $\theta\mapsto f_{n,\theta}$ is a homeomorphism from $\Theta_n\cap B$ that maps $\{|\theta-\theta_n|<\varepsilon\}$ to an open part of $M_n$ for small $\varepsilon$.
2. *Log-concave densities.* All members of all $M_n$ are log-concave densities on the line.
3. *Power tails.* $M$ is a location-scale family, or part of one, with a compact set of shapes, $(\eta',x')\mapsto g_{\eta'}(x')$ continuous at $(\eta,x)$ for every $\eta$ and almost every $x$, and $g_\eta(x)\le C(1+|x|)^{-1-\gamma}$, $\gamma>0$. Different parameters give different laws.

*Proof.* (1) If $\ell_n\ge0$ at a far member, then $\ell_n\ge0$ on the segment to the truth. It crosses $|\theta-\theta_n|=\varepsilon$, which the proof of (H3) excludes. (2) and (3) If the far members are covered by sets with upper brackets $U_i$, all $\int U_i^\lambda f_n^{1-\lambda}\le1-\eta$ and $\sum_i(\int U_i^\lambda f_n^{1-\lambda})^{n_1}\le A$, then the probability in (A3) is at most $A(1-\eta)^{n-n_1}$. Lemmas 1 and 2 of [finiteness](finiteness.md#checking-the-two-conditions) give such covers. Identifiability and compactness keep the far members at a positive Hellinger distance from the truth, uniformly in $n$. In (3) the compact part is covered by suprema over small boxes, by dominated convergence. $\square$

So identifiability has to hold on the closure: no other member may come close to the limit law. Two examples show what the conditions do. For $N(\mu,1)$ with $\mu\in\mathbb R$ and truth $0$, the patch $\Theta_n=[0,\infty)$ satisfies (A1) and (A2) but misses the fits with $\mu<0$. In (3) continuity in $\eta$ alone is not enough: a shape whose density jumps up on a dense open set of small mass can be shifted to put every observation there.

**Corollary 1 (location-scale families).** Let $f>0$ be a density on $\mathbb R$ whose root $s$ is locally absolutely continuous, with $s'$ continuous except at finitely many points, and let $\sup_{|m|\le\epsilon,\,|a-1|\le\epsilon}(1+|x|)|s'(ax+m)|$ and the same supremum of $s$ be square integrable. Let $f$ be log-concave or $f\le C(1+|x|)^{-1-\gamma}$. Then the location-scale family of $f$ has one type: $\ell=\Delta\cdot h-\frac12h^\top Ih$ on $\mathbb R^2$.

*Proof.* The group leaves one truth, $(0,1)$. (A1) is clear. If $I$ were singular, $af'+b(f+xf')=0$ with constants $(a,b)\ne0$, so $(a+bx)f$ would be constant, and $f$ would not be integrable. Use Lemma 2. $\square$

**Functions in such a family.** The full vector needs $\chi^2_2$, hence $5.99$. Let $\varphi$ be an increasing function of $\mu+\kappa(\sigma)$ with $\kappa$ of class $C^2$. In units of the truth the normal to its level curve has the direction $(1,\kappa'(\sigma))$. It turns by at most $\sigma|\kappa''|/(1+\kappa'^2)$ per relative change of $\sigma$. So by Lemma 1, over **all** truths at once,
$$\sigma|\kappa''(\sigma)|\le C\{1+\kappa'(\sigma)^2\}\quad\Longrightarrow\quad c^*=3.84.\tag{3}$$

- *Quantiles* have $\kappa=z\sigma$. So does the mean of the data on this scale.
- *$P(X>x_0)$ at a fixed $x_0$.* Its level sets are the exact lines $\mu+z\sigma=x_0$. So $3.84$ is right for every $x_0$, however far out. This is the difference from families with a vanishing index or an endpoint.
- *The SD* and $\mu/\sigma$ have exact lines too.
- *Means after a logarithm.* If $\log X$ is in the family, $\log EX=\mu+\kappa(\sigma)$ with $\kappa$ the cumulant function of $f$.

## The endpoint type

Let $M_n$ near the truth consist of $f_\theta=q_\theta1_{[\alpha,\beta]}$ with $\theta=(\alpha,\beta,\eta)$. Here $(\alpha,\beta)$ is free in a neighborhood of its limit, and $\eta\in\Theta_n\subset\mathbb R^d$ as in the regular type. Only one endpoint, or no $\eta$, is allowed.

- **(B1)** $q_\theta>0$ is defined on a fixed interval that contains all $[\alpha,\beta]$ near the limit in its interior, and satisfies (A1) there in all coordinates of $\theta$, with $q_*>0$ almost everywhere. Near the endpoints $q_\theta(x)$ is jointly continuous in $(\theta,x)$, uniformly in $n$ if it depends on $n$, with $q_*(\alpha_*)>0$ and $q_*(\beta_*)>0$.
- **(B2)** The information $I$ for $\eta$ alone is nonsingular at $\theta_*$.
- **(B3)** Far fits lose, as in (A3). Lemma 2, parts 2 and 3, apply unchanged.

**Theorem 31 (endpoint type).** (B1) to (B3) imply (H1) to (H3) in the coordinates $x_1=nq_n(\alpha_n)(\alpha-\alpha_n)$, $x_2=nq_n(\beta_n)(\beta_n-\beta)$ and $h=\sqrt n(\eta-\eta_n)$, with
$$\ell=\sum_{j=1,2}\bigl(x_j\text{ if }x_j\le E_j,\text{ else }-\infty\bigr)+\Delta\cdot h-\tfrac12h^\top Ih\ \text{ on }T.$$
$E_1,E_2$ are standard exponential, $\Delta\sim N(0,I)$, and all are independent. Every closed set is visible.

*Proof.* Let $S_n=[\alpha_n,\beta_n]$ and $Y_i(\theta)=2\{\sqrt{q_\theta}/s_n-1\}(X_i)$. If the fitted support contains the data, $\ell_n=\sum2\log(1+Y_i/2)$, and otherwise $\ell_n=-\infty$. The integrability and fluctuation bounds in the proof of Theorem 30 hold for $Y_i$ on $S_n$. For the means,
$$n\,E\,Y_i(\theta)=n\Bigl\{\int_{S_n}q_\theta-1\Bigr\}-n\int_{S_n}(\sqrt{q_\theta}-s_n)^2 .\tag{4}$$
*(H1), (H2).* Let $x_1,x_2,h$ be bounded. As $f_\theta$ has mass one, $\int_{S_n}q_\theta-1$ is the mass of $q_\theta$ on $S_n$ outside $[\alpha,\beta]$ minus the mass of $f_\theta$ outside $S_n$. By continuity, $n$ times this tends to $x_1+x_2$. In the last term of (4) the endpoints change the root by $O(1/n)G$, so it tends to $\frac14h^\top Ih$. They also change $\sum Y_i^2$ and the centred sums by $o_P(1)$. So $\ell_n=x_1+x_2+\Delta_n\cdot h-\frac12h^\top Ih+o_P(1)$ uniformly, as long as $x_1\le E_{1n}=nq_n(\alpha_n)(X_{(1)}-\alpha_n)$ and $x_2\le E_{2n}$, defined in the same way. These tend to independent exponentials. Given them, the other observations are independent from $f_n$ cut to a slightly shorter interval. By Cauchy–Schwarz this moves the mean of $\Delta_n$ by at most $\sqrt n\,\{O_P(1/n)\,o(1)\}^{1/2}\to0$, so $\Delta_n$ is independent of them in the limit. The $E_j$ have no atoms, which gives (H2).

*(H3).* A competitor has $\alpha\le X_{(1)}$ and $\beta\ge X_{(n)}$. So an endpoint moves inwards by at most $K/n$ with high probability. Let $\theta'$ have that endpoint moved back to the truth. This changes $nEY_i$ by $O(K)$. For $\theta'$ the support contains $S_n$, and
$$-EY_i(\theta')=\int_{S_n}(\sqrt{q_{\theta'}}-s_n)^2+\int_{S_n^c}f_{\theta'}\ge c\,|\eta-\eta_n|^2+c\,|\alpha'-\alpha_n|+c\,|\beta'-\beta_n| .$$
The mass outside is at least $c$ times the shift. If $|\eta-\eta_n|$ is large compared with the shifts, the first integral gives the rest by (B2), and otherwise $|\eta-\eta_n|^2$ is negligible. Let $\delta^2$ be the sum $|\eta-\eta_n|^2+|\alpha-\alpha_n|+|\beta-\beta_n|$. On the shell $\sqrt n\,\delta\in[2^jR,2^{j+1}R]$ the mean of $\sum Y_i$ is at most $-cR^24^j+CK$, and its fluctuation is $O_P(2^jR)$ as in (2). Sum over $j$. Visibility is [Lemma 2 of chapter 3](interest.md#visibility-is-automatic-for-walls). $\square$

**Corollary 2.** Let $f$ be a density on $(0,\infty)$ with $0<f(0+)<\infty$ that satisfies the conditions of Corollary 1 there. Then the family with free lower endpoint and scale has one type: $\ell=(x$ if $x\le E$, else $-\infty)+\Delta h-\frac12Ih^2$.

*Proof.* The group leaves one truth. Extend $s$ to $x<0$ near $0$ by reflection. The envelope condition makes $s'$ bounded near $0$, so (B1) holds. If $I=0$, then $f+xf'=0$, so $xf$ is constant and $f$ is not integrable. Use Lemma 2. $\square$

*Where it stops.* If the density vanishes at the endpoint, other rates appear. If it is infinite there, the likelihood is unbounded. The [generalized Pareto](generalized-pareto.md) at $\xi=-1$ fails the joint continuity, since $q_\theta$ vanishes at the endpoint for every $\xi>-1$. Its limit is nevertheless of this form, with $T$ a half-line, but that needs the longer proof there.

**Level sets with one endpoint and one $\eta$.** Scale $h$ so that $I=1$. The endpoint is learned at rate $1/n$ and $\eta$ at rate $n^{-1/2}$. So a fixed function that moves with $\eta$ has $F=\{h=0\}$ at a fixed truth.

| Limit null | Law | Cutoff |
|---|---|---:|
| $x=0$ | $\chi^2_2$ | $5.99$ |
| $x=c\,h$, $0<|c|<\infty$ | that of the [gamma tail probability](interest.md#the-gamma) | at most $6.06$, reached at $|c|\approx1.06$ |
| $h=0$ | $\chi^2_1$ | $3.84$ |
| $\{o\}$ | $\chi^2_3$ | $7.81$ |

**Two endpoints, no $\eta$.** The full vector has $D=2(E_1+E_2)\sim\chi^2_4$, so $9.49$. If $x_1+x_2=0$ on the null, as for a held width, the null gains nothing and the law is again $\chi^2_4$. If the null is $(1-p)x_1=px_2$ with $0\le p\le1$, then
$$D=2\Bigl\{E_1+E_2-\min\Bigl(\frac{E_1}p,\frac{E_2}{1-p}\Bigr)\Bigr\}\sim\chi^2_2\quad\text{for every }p.$$
Indeed $P(D>c)=e^{-c/2}\{p+(1-p)\}$: when $E_2/(1-p)$ is the larger term, $\frac12D=E_2-E_1(1-p)/p$, and $E\,e^{-E_1(1-p)/p}=p$.

## The one-count type

**Theorem 32 (one count).** Consider a one-parameter exponential family with statistic $t(X)$, an open natural interval, and cumulant function $K(\eta)$ that is infinite at finite ends of it. Suppose

- **(C1)** $|K'''|\le C\,K''(1+\sqrt{K''})$ everywhere, and
- **(C2)** if $K''(\eta_n)\to0$, the law tends to an atom $t_0$ at an end of the support of $t(X)$. Given $t(X)\ne t_0$, it tends to a second atom $t_1$, and $K''/P(t(X)\ne t_0)$ stays in a compact subset of $(0,\infty)$.

Include the point masses at $t_0$. Let $p=P(t(X)\ne t_0)$ and $np_n\to\kappa\in[0,\infty)$, in the situation of (C2). Then (H1) to (H3) hold with $m=np\ge0$ and $\ell(m)=J\log(m/\kappa)-(m-\kappa)$, where $J$ is Poisson with mean $\kappa$. For $\kappa=0$ this is $-m$. If $nK''(\eta_n)\to\infty$, they hold with $x=\sqrt{nK''(\eta_n)}(\eta-\eta_n)$ and $\ell(x)=Zx-\frac12x^2$.

*Proof.* By (C2) $nK''$ is bounded if and only if $np$ is, so the two cases cover all sequences, along subsequences. *Few counts.* All members with $np\le M$ have $p\to0$. So $\eta$ tends to the same end, where $K''\to0$ as well, and (C2) applies to them too. With probability tending to one $J$ observations have $t(X)=t_1$, and the rest $t_0$. The likelihood is then $(1-p)^{n-J}\{p(1+o(1))\}^J$ uniformly for $m$ bounded, which gives the limit. At $m=M$ large it is below the truth's with probability near one. It is concave in $\eta$, and $p$ is monotone in $\eta$, so this holds for all $m\ge M$.
*Many counts.* As a function of $x$ the log-likelihood is $Zx$ minus a convex function with second derivative $K''(\eta)/K''(\eta_n)$. By (C1) $\log K''$ changes by at most $C(1+2\sqrt{K''(\eta_n)})R/\sqrt{nK''(\eta_n)}\to0$ for $|x|\le R$. The same bound keeps $\eta$ inside the natural interval. So the ratio tends to one, the moment generating function of $Z$ tends to that of $N(0,1)$, and concavity gives (H3). $\square$

So $c^*$ for a one-to-one function is the largest 95 percent quantile of the Poisson statistic, $6.185$ by [the computation for the Poisson mean](counts.md#one-parameter-families). It is valid for every other function.

| Family | $K''$ | $K'''/K''$ | $t_0,t_1$ |
|---|---|---|---|
| Poisson | $\mu$ | $1$ | $0,1$ |
| binomial, known size $m$ | $m\pi(1-\pi)$ | $1-2\pi$ | $0,1$ and $m,m-1$ |
| geometric, negative binomial with known size $r$ | $\mu(1+\mu/r)$ | $1+2\mu/r$ | $0,1$ |
| zeta with exponent $s$ | order $2^{-s}$ at $\infty$, $(s-1)^{-2}$ at $1$ | bounded, and order $(s-1)^{-1}$ at $1$ | $\log1,\log2$ |

This settles the limit $n\to\infty$ that [the chapter on counts](counts.md#one-parameter-families) left open for these families. The logarithmic family fails (C1) as $q\to1$: with $L=-\log(1-q)$ the ratio $K'''/K''$ is of order $\sqrt{L\,K''}$. Truths with $L$ of order $n$ have another limit, close to that of a vanishing index.

## Families

In each row all sequences of truths are covered, including those that approach an edge after normalization. Point masses as truths are left out for continuous data, since $D$ is not defined there. All other families are not claimed.

### Regular families

| Family | Normal form | Types: $T$ | Any function |
|---|---|---|---:|
| `norm`, `logis`, `gumbel`, `laplace`, `cauchy`, `slash` | Corollary 1 | $\mathbb R^2$ | $5.99$ |
| `lnorm`, `llogis`, `weibull`, `invweibull`, `logitnorm` | the same for $\log X$, or $\log\{X/(1-X)\}$ | $\mathbb R^2$ | $5.99$ |
| `exp`, `rayleigh`, `invexp` | `weibull`, `invweibull` with the shape held | $\mathbb R$ | $3.84$ |
| `gompertz` | [Theorem 6](gompertz.md) | $\mathbb R^2$; half-plane at $b=0$ | $5.99$ |
| `lst` with $\nu\ge\nu_*$, `std` with $\nu\ge2$ | [Theorem 18](student-t.md) | $\mathbb R^3$; half-space at $1/\nu=0$ and at the bound | $7.81$ |
| `foldnorm` | below | $\mathbb R^2$; half-plane at $\mu=0$ | $5.99$ |

**What was checked.** For Corollary 1: all are log-concave except `cauchy` and `slash`, whose tails are of order $x^{-2}$. For `laplace` $\sqrt f$ is Lipschitz with a kink at one point, the scores are $\operatorname{sign}z$ and $|z|-1$, and nothing else is needed. For `gompertz` and `lst` the cited proofs establish conditions 1 to 3 of a [regular limit](interest.md#uniform-coverage-for-a-smooth-function), which are (H1) to (H3).

| Function | Cutoff | Why |
|---|---:|---|
| location, scale, shape, fixed quantile, $P(X>x_0)$ in the first two rows | $3.84$ | straight lines, by (3) |
| mean of `norm`, `logis`, `gumbel`, `laplace` | $3.84$ | a straight line |
| mean of `lnorm`, `weibull`, `invweibull`, `llogis`, `logitnorm` | $3.84$ | (3), see below |
| `gompertz`: $b$, mean | $3.84$ | Theorem 6 |
| `gompertz`: $a$; fixed quantile | $3.85$; $c(\rho_p)\le4.23$ | Theorem 6 |
| `gompertz`: $P(X>x_0)$ | $4.23$ | below |
| `lst`, $\nu\ge1$: $\mu,\nu$; $\sigma$; 99% quantile | $3.84$; $3.85$; $4.02$ | Theorem 18 |
| `foldnorm`: $\mu$, $EX^2$; $\sigma$; fixed quantile | $3.84$; $4.23$; at most $4.23$ | below |

- *Means after a logarithm.* $\kappa(\sigma)$ is $\frac12\sigma^2$ for `lnorm`, $\log\Gamma(1+\sigma)$ for `weibull`, $\log\Gamma(1-\sigma)$ for `invweibull` and $\log\{\pi\sigma/\sin\pi\sigma\}$ for `llogis`. For the first two $\sigma|\kappa''|\le1+\kappa'^2$. The last two are smooth at $0$ and have a logarithmic pole at $\sigma=1$, where $\kappa''$ and $\kappa'^2$ are both of order $(1-\sigma)^{-2}$. Close to the pole the level curve has one $\sigma<1$ for every $\mu$, so its limit is still a full line. The mean is infinite for $\sigma\ge1$. Truths there have the null $\{\sigma\ge1\}$, in the limit the plane or a half-plane that contains the truth, and $D$ is at most $\chi^2_1$.
- *`logitnorm`, mean* (not yet reviewed). Let $\Lambda$ be the logistic distribution function and $v=\mu+\sigma Z$. By parts, the normal of $E\Lambda(v)$ is $(1,R)$ in units of $\sigma$, where $R$ is the mean of $Z$ under the density proportional to $\Lambda'(\mu+\sigma z)e^{-z^2/2}$. That density is log-concave with variance $V\le1$, so its third central moment $\kappa_3$ is bounded. Moreover $\sigma\partial_\mu R=V-1$ and $\sigma\partial_\sigma R=-R+\kappa_3+2RV$. So $R$ changes by at most $C(1+|R|)$ per unit of the local scale, for all $(\mu,\sigma)$ at once, and Lemma 1 gives a line.
- *`gompertz`, $P(X>x_0)$.* The level sets are those of $\lambda+\log\int_0^{x_0}e^{bu}du$ with $\lambda=\log a$. The normal is $(1,r)$, where $r$ is the mean of the density proportional to $e^{bu}$ on $(0,x_0)$, and $\partial_br$ is its variance. In units of $1/a_0$, for bounded $b$, the variance is at most $r^2/3$. In the normalization for $b/a\to\infty$ the variable is shifted and the variance is bounded. So Lemma 1 applies for all $x_0$ at once. At $b=0$ the limit is a line or a ray that starts on the face. For $x_0\to\infty$ the normal becomes parallel to that of the face, which Lemma 1 leaves out. But the log-integral is convex in $b$ with slope at least $x_0/2$ on $b\ge0$, so the level curve collapses to $b=b_0$ or to the ray $b=0$, $\lambda\le\lambda_0+\kappa/\sqrt n$. By [Proposition B](faces.md#reduction-to-one-ray) $4.23$ is enough, and it is needed since $|\rho|\to1$ for large $ax_0$.
- *`foldnorm`.* Use $t=\sigma^2+\mu^2$ and $b=\mu^4\ge0$. With $w=\mu^2$ and $F(t,w)$ the density, $\partial_wF=0$ at $w=0$. So $\partial_bF=(2w)^{-1}\partial_wF$ is an average of $\frac12\partial_w^2F$, continuous up to $b=0$ and bounded by a polynomial times a normal density. That is (A1). At $b=0$ the scores are orthogonal Hermite polynomials of degree 2 and 4, and for $\mu>0$ the scores contain $x^2$ and $x\tanh(\mu x/\sigma^2)$, so $I$ is nonsingular. As $\mu/\sigma\to\infty$ use $(X-\mu_0)/\sigma_0$: the limit is the normal family. For far fits, the family is part of the location-scale family of $g_\eta(z)=\{\varphi(z)+\varphi(z+2\eta)\}1\{z\ge-\eta\}$ with $\eta=\mu/\sigma\in[0,\infty]$ and $g_\infty=\varphi$, the normal density. The shapes are compact, $g_\eta\le2\varphi$, and the parameters are identified. So Lemma 2(3) holds for all truths. The null for $\sigma$ flattens to a ray in the face as in the [survey](survey.md#new-arguments). The null for $\mu$ is parallel to the face, and $EX^2=t$ has $\rho=0$ there.

### Inverse Gaussian

This family needs no theorem. Let $W=\sqrt{n\lambda_0}(\bar x-\mu_0)/(\mu_0\sqrt{\bar x})$. The log-likelihood splits into a regular term for $\lambda$, based on $n\lambda_0V\sim\chi^2_{n-1}$, and a term for $\mu$, based on the independent $\bar x$. Use $\delta=\sqrt{n/2}\log(\lambda/\lambda_0)$ and $y=n\lambda_0/\mu\ge0$, with true value $\kappa_n=n\lambda_0/\mu_0\to\kappa$, and $r=\bar x/(n\lambda_0)$. For $\kappa<\infty$
$$\ell=G\delta-\tfrac12\delta^2-\tfrac r2\Bigl(y-\frac1r\Bigr)^2+\tfrac12W^2,\qquad W=\frac{1-\kappa r}{\sqrt r}\text{ up to sign},\quad y\ge0,$$
where $r$ is inverse Gaussian with mean $1/\kappa$ and shape $1$, independent of $G$. For $\kappa=\infty$ the second part is $W'x-\frac12x^2$ on $\mathbb R$, with $x=(\kappa_n-y)/\sqrt{\kappa_n}$ and $W'\sim N(0,1)$. (H1) and (H2) hold since the convergence is uniform on compact sets. (H3) holds since the second part is at most $\frac12W^2$, the first is concave, and $r$ is tight in $(0,\infty)$.

In every limit, and for every $n$, $W^2\sim\chi^2_1$ exactly.

| Function | Cutoff | Why |
|---|---:|---|
| any function | $5.99$ | $D(\{o\})=G^2+W^2\sim\chi^2_2$ for every $\kappa$ |
| mean, $\lambda$ | $3.84$ | $y=\kappa$, $\delta=0$ |
| fixed quantile | $3.84$ | $\delta=0$ if $\kappa<\infty$, else a line |
| $P(X>x_0)$ | at least $5.14$, by computation | $\delta=b(y-\kappa)$ with any $b\in[0,\infty]$ |

- *Quantile.* $\log q_p=\log\lambda+g(\phi)$ with $\phi=\lambda/\mu$ and $g$ smooth up to $\phi=0$, the Lévy law. For $\kappa<\infty$, $\phi=y/n$ changes by $O(1/n)$, which is negligible against $\delta/\sqrt n$. For $\kappa=\infty$ the normal in $(\delta,x)$ has the direction $(\sqrt2(1+\phi g'),-\sqrt\phi g')$. It is never zero, and it is continuous in $\log\phi$ with limits at both ends: $(1,0)$ at $\phi=0$ and that of the normal quantile at $\infty$. Since $\log\phi$ changes by $o(1)$, Lemma 1 applies.
- *Tail probability.* For $x_0/\lambda\to\infty$ and $v=x_0/(n^2\lambda)\to0$, $P(X>x_0)\approx\sqrt{2\lambda/(\pi x_0)}\{1-y\sqrt{\pi v/2}\}$. So the null is $\delta=b(y-\kappa)$ with $b=\lim\sqrt{\pi nv}$. As $\kappa\to0$ and $b\to\infty$ it is the ray $y=0$, $\delta\ge0$, and $D=W^2+(G^-)^2\sim\frac12\chi^2_1+\frac12\chi^2_2$, with cutoff $5.14$. On a grid of $(\kappa,b)$ no other null of this form needs more. So both coefficients are harmless here, and a tail probability is not.

### Endpoint families

| Family | Normal form | Type | Endpoint | Fixed quantile | Mean | $P(X>x_0)$ | Any function |
|---|---|---|---:|---:|---:|---:|---:|
| `pareto` | $\log X$, shifted exponential | one wall, $T=\mathbb R$ | $5.99$ | $3.84$ | $3.84$ | $6.06$ | $7.81$ |
| `power` | $-\log X$, shifted exponential | the same | $5.99$ | $3.84$ | $6.06$ | $6.06$ | $7.81$ |
| `hnorm`, `hcauchy` | Corollary 2 | the same | $5.99$ | $3.84$ | $3.84$ for `hnorm` | $6.06$ | $7.81$ |
| `ht`, $\nu\ge1$ | shape $1/\nu\in[0,1]$ | one wall, $T=\mathbb R^2$ or a half-plane | $5.99$ | at most $4.23$ | | | $9.49$ |
| `unif` | $(0,1)$ | two walls | $5.99$ | $5.99$ | $5.99$ | $5.99$ | $9.49$ |

The scale or index needs $3.84$ in the first three rows. The width and the SD of `unif` need $9.49$. Empty cells are not worked out.

- *`pareto`, `power`.* Let $Z$ have endpoint $a$ and rate $\beta$, with $x=n\beta_0(a-a_0)$ and $h=\sqrt n\log(\beta/\beta_0)$. The $p$-quantile $a+\tau/\beta$, with $\tau>0$ fixed, gives $x=\sqrt n\,\tau h\,(1+o(1))$, so $h=0$. For a tail probability at a fixed $x_0$, $\tau$ may tend to zero with $\sqrt n\,\tau\to c$. Every slanted null occurs, and no others. So $6.06$ is the exact constant here, up to quadrature. If $x_0$ is below the support, the null gives up nothing and $D\to0$.
- *Means.* For `power`, $-\log EX=a-\log\beta+\log(\beta+1)$. This gives $x=ch$ with $c=\lim\sqrt n\,\beta_0/(\beta_0+1)$, which takes every value as $\beta_0\to0$. For `pareto`, $\log EX=a+\log\beta-\log(\beta-1)$ and $c=\lim\sqrt n\,\beta_0/(\beta_0-1)=\infty$ always. Near $\beta_0=1$ the curve is steeper still, and infinite means give a half-plane.
- *`hnorm`, `hcauchy`.* A quantile $\mu+z\sigma$ behaves as above. The density is flat near the endpoint, so small $z$ give the slanted nulls.
- *`ht`.* The information for $(\log\sigma,1/\nu)$ and the envelopes are those of the [Student t](student-t.md) with known location, and Lemma 2(3) holds. Holding $\sigma$ gives $3.85$.
- *`unif`.* The $p$-quantile gives the nulls $(1-p)x_1=px_2$. A tail probability has the same local nulls with $p$ allowed to drift to $0$ or $1$. If $x_0$ is outside the support, $D\to0$.

### Families with a lost knee

The near-exponential edge is the [lost knee type](lost-knee.md#every-function-of-the-parameters), Theorem 33. The other limits are regular.

**Corollary 3.** For `trgamma`, `invtrgamma`, `gengamma`, `burr`, `invburr` and `emg` with all three coefficients free, every sequence of truths has a subsequence under one of these types. Here $k=aw$ is the shape of [lost-knee.md](lost-knee.md#a-finite-cutoff), which is $1/Q^2$ for `gengamma`.

| Edge, with its law | Family | Type |
|---|---|---|
| $k\to0$: power or Pareto, shifted exponential for `emg` | all six, both signs of $Q$ | Theorem 33, $\mu\in[0,\infty]$ |
| $0<k<\infty$ | all six | regular, $\mathbb R^3$ |
| $k\to\infty$: lognormal | `trgamma`, `invtrgamma` | regular, half-space in $\varepsilon=k^{-1/2}$ |
| $Q\to0$: lognormal | `gengamma` | regular, $\mathbb R^3$ |
| $k\to\infty$: Weibull, inverse Weibull | `burr`, `invburr` | regular, half-space in $\eta=1/k$ |
| $k\to\infty$: normal | `emg` | regular, half-space in $b=\lambda^{-3}$ at fixed mean and variance |

*Proof.* After location and scale only $k_0\in[0,\infty]$ is left, which is compact. So there are no other edges except point masses, in agreement with the [law closures](../law-closure/README.md). By Theorem 29 take logarithms and reflections, except for `emg`, and normalize by location and scale. If $k_0\to0$ use Theorem 33. For `gengamma` the members with the other sign of $Q$ are log-concave and stay at a positive distance from the shifted exponential, so Step 1 of Theorem 10 excludes them. If $k_0\to k_*\in(0,\infty]$ use Theorem 30.

- *(A1), transformed gamma.* $Y=\varepsilon^{-1}\log(G_k/k)$ has $\log g_\varepsilon(y)=-y^2\psi(\varepsilon y)+\text{const}(\varepsilon)$ with $\psi(u)=(e^u-1-u)/u^2$. This is smooth through $\varepsilon=0$, and $\varepsilon=Q$ for `gengamma`. Here $|\psi'|\le C\psi$, and $y^2\psi(\varepsilon y)\ge c|y|-C$ locally uniformly. So the scores are at most $C(1+|y|)^4\{1+\psi(\varepsilon y)\}$, and times $\sqrt{g_\varepsilon}$ they are at most $Ce^{-c|y|}$, uniformly near each parameter.
- *(A1), Burr.* With $y=e^t$ the density of $t$ is $y(1+\eta y)^{-1/\eta-1}$. The score for $\eta$ is at most $\frac12y^2+y$. For $\eta\le\eta_1$ the density is at most $y(1+\eta_1y)^{-1/\eta_1}$, which is enough if $\eta_1$ is small. For $\eta$ away from $0$ the scores are at most $C(1+|t|)$ against exponential tails.
- *(A1), ex-Gaussian.* Near $b=0$ use the bound in [Corollary 1 of finiteness](finiteness.md#three-families-over-their-whole-space). Elsewhere the scores are at most quadratic.
- *(A2).* The scores are combinations of $1,e^t,t,te^t$ for a log gamma, and Hermite polynomials of degree 1, 2, 3 at both normal limits. At the Weibull limit they are $1-y$, $1+t(1-y)$ and $\frac12y^2-y$. For finite $\eta$ let $t\to\pm\infty$ in a vanishing combination. For `emg` the derivatives of the log characteristic function are multiples of $u$, $u^2$ and $u/(1-iu/\lambda)$. All are linearly independent.
- *(A3).* All members are log-concave, and the limit laws for different $k\in[0,\infty]$, and for different signs of $Q$, are not related by location and scale. So members that approach the limit law have converging $k$, location and scale. Use Lemma 2(2). $\square$

| Family | Scale or location | Width coefficients | Fixed quantile | Mean |
|---|---:|---:|---:|---|
| `trgamma` | scale $6.85$ | power, $k$: $6.80$ | at most $4.23$ | knee value |
| `invtrgamma` | scale $6.85$ | power, $k$: $6.80$ | at most $4.23$ | $4.23$ |
| `gengamma` | $\mu$: $6.80$ | $\sigma$, $Q$: $6.80$ | $3.84$ | knee value |
| `burr` | scale $6.44$ | power, $k$: $6.95$ | at most $4.23$ | $4.23$ |
| `invburr` | scale $6.44$ | power, $k$: $6.95$ | at most $4.23$ | knee value |
| `emg` | $\mu$: $6.47$ | $\sigma$: $6.94$ | at most $4.23$ | $3.84$ |

These hold over the whole family. The means and $P(X>x_0)$, which needs the knee value in all six, are in the [next subsection](#means-and-tail-probabilities-of-these-families). Numbers above $4.23$ are [simulated](knee-cutoffs.md). The `emg` rate needs $3.84$. Any function needs at most the largest quantile of $\Lambda^{sw}_\mu+\chi^2_1$, which is not computed here and is above $7.81$.

- *Why, in the regular types.* Native coefficients and quantiles are equivariant under the group, so only the shape matters, and they are smooth with nonzero gradient for $0<k<\infty$, and for `gengamma` at $Q=0$. This gives $\chi^2_1$. At the half-spaces $k$, the scale of all four and the power of the transformed gammas have gradients dominated by the edge coordinate. For the transformed gammas the power is $1/w$ with $w=\sigma/\varepsilon$, where $\sigma$ is the limiting SD, and the log scale is $m-w\log k=m+2(\sigma/\varepsilon)\log\varepsilon$. Their nulls are parallel to the face, which gives at most $\chi^2_1$. The Burr power varies along the face, so at most $4.23$. For `emg`, holding $\mu$ or $\sigma$ gives a ray in the face or a parallel plane, as in the [survey](survey.md#new-arguments), so $4.23$.
- *Quantiles.* At the knee the null is $\delta=0$. At a half-space $c(\rho)\le4.23$. At the normal limits, with $z$ the normal quantile, the scores are Hermite polynomials and
$$|\rho|=\frac{|z^2-1|}{\sqrt{6+3z^2+(z^2-1)^2}}.$$
- *The `emg` mean* has $\rho=0$ at the normal limit by [Proposition 5](interest.md#means-need-no-correction), and $\delta=0$ at the knee.

### Means and tail probabilities of these families

Written 2027-01-02, not yet reviewed. This adds the regular types to the [nulls at the knee](lost-knee.md#the-limit-nulls), for all $x_0$ and all truths at once. The **knee value** is the largest 95 percent quantile over the nulls named there.

| Function | Regular types | Nulls at the knee | Whole family |
|---|---:|---|---|
| mean of `invtrgamma`, `burr` | $4.23$ | index, $3.84$ | $4.23$ |
| mean of `trgamma` | $4.23$ | slanted, mean, width, walls above | knee value, at least $6.80$ |
| mean of `gengamma` | $3.84$ | the same, for $Q>0$ | knee value, at least $6.80$ |
| mean of `invburr` | at most $3.86$ | the same, with $W<t$ | knee value, at least $6.95$ |
| $P(X>x_0)$ of `gengamma` | $3.84$ | slanted, tail, width, walls above | knee value, at least $6.80$ |
| $P(X>x_0)$ of the other five | $4.23$ | the same | knee value, at least $6.80$, $6.95$, $6.94$ |

The lower bounds are the [simulated](knee-cutoffs.md) width nulls, for the transformed gammas, the Burrs and `emg`. The value $4.23$ is exact in the limit, and $3.86=c(.78)$ rests on a grid in $w$.

**Coordinates.** All are in units of the truth, so the location is $m$ near $0$ and the scale $e^h$ with $h$ near $0$. The third coordinate $q$ is $Q$, $\eta=1/k$ or $b$.

- *Transformed gammas.* $\log X=\mu+\sigma Y_Q$ with $Y_Q=Q^{-1}\log(G_k/k)$ and $k=Q^{-2}$. `trgamma` is $Q\ge0$, `invtrgamma` is $Q\le0$ and `gengamma` is both. $Y_0$ is normal.
- *Burr.* $\log X=\mu+wt$ with $P(t>\tau)=(1+\eta e^\tau)^{-1/\eta}$. `invburr` is $1/X$.
- *`emg`.* $X=M+S\,(\sqrt{1-c^2}\,N-c+cE)$ with $N$ normal, $E$ exponential and $b=c^3$.

For a tail probability the group and $x_0$ enter only through $y_0=(\log x_0-\mu_0)/\sigma_0\in[-\infty,\infty]$, which is $(x_0-M_0)/S_0$ for `emg`. Burr tails are written for `burr`; `invburr` has the same level sets. For a mean only $\sigma_0$ or $w_0$ enters.

**Lemma 3 (normal parallel to the face).** Let $T_n=\{q\ge0\}$ locally, up to sign, and $\sqrt n\,q_n\to d\in[0,\infty]$. Suppose the normal tends to the $q$ axis as in Lemma 1, and the normal of the function restricted to $q=0$ settles as well. If $d>0$, $F$ is the plane through $o$ parallel to the face. If $d=0$, $F$ is the face or a half-plane in it that contains $o$. In all cases $4.23$ is enough.

*Proof.* As in Lemma 1, $F$ lies in the plane. Let $d=0$, and let $\varphi_n$ decrease in $q$, say. The level is taken above a point of the face, at a local distance that tends to zero, exactly if $\varphi_n$ there is at least its value at the truth. By Lemma 1 on the face this region tends to a half-plane or to everything. For a plane $D\le\chi^2_1$ by Theorem 1. For a half-plane remove the coordinate along its edge. This leaves a ray in the edge of a planar half-plane, and [Proposition B](faces.md#reduction-to-one-ray) applies with $N=2$. $\square$

**Where the normal goes.** Divide it by its entry for $m$, up to sign. In each row the limit is uniform on compact sets of local coordinates, and $|\cdot|\to\infty$ is along any sequence.

| Case | Normal in $(m,h,q)$ | Limit null |
|---|---|---|
| mean, $\sigma_0$ or $w_0$ bounded, away from a pole | continuous, first entry 1 | plane |
| mean, $Q\to0$ and $\sigma_0\to\infty$; $\eta\to0$ and $w_0\to\infty$ | $\to(0,0,1)$ | Lemma 3 |
| mean, $Q\to Q_*>0$, $\sigma_0\to\infty$ | $\to(0,Q_*,-1)$ | $\sigma/Q$ held |
| mean, close to infinite, $q_*\ne0$; `invburr`, $w_0\to1$ | that of the pole | the pole coordinate held |
| tail, $y_0$ bounded | continuous, first entry 1 | plane |
| tail, $q\to0$, $|y_0|\to\infty$, but `burr` only for $y_0\to+\infty$ | $\to(0,0,1)$ | Lemma 3 |
| tail of `burr`, $y_0\to-\infty$, all $\eta\ge0$ | $\to(0,1,0)$ | $w$ held |
| tail, $q\to q_*\ne0$, $|y_0|\to\infty$ | that of one coefficient | `trgamma`: $\sigma/Q$ or $\sigma Q$ held; `burr`: $w$ or $w/k$; `emg`: $\lambda$ or $\sigma$ |

A plane needs $3.84$ without a face and $c(\rho)\le4.23$ with one. So the table gives the cutoffs. `gengamma` has no face, and there Lemma 1 gives planes everywhere.

*Proof, means.* Let $x=\sigma Q$. The mean is finite if $1+x>0$, and $\log EX=\mu+K$ with $K=\log\{\Gamma(k+\sigma/Q)/\Gamma(k)\}+(2\sigma/Q)\log|Q|$. The normal is $(1,K_\sigma,K_Q/\sigma)$. Write $\psi(z)=\log z-\frac1{2z}-R(z)$, where $zR(z)$ is positive and decreasing. Put $g(x)=2x-(2+x)\log(1+x)$, which has the sign of $-x$. Then
$$\frac{K_Q}\sigma=\sigma^2\frac{g(x)}{x^3}-\frac1{2(1+x)}+\frac{(2+x)R(k(1+x))-2R(k)}{\sigma Q^3},\tag{6}$$
and all three terms are at most $0$. Since $|g(x)/x^3|\ge c\min(1,x^{-2})$, $|K_Q/\sigma|\ge c\min(\sigma^2,Q^{-2})$. Also $|K_\sigma|\le\{|\log(1+x)|+1/(k+kx)\}/|Q|$, which by (6) is at most $C(|Q|+1/\sigma)\,|K_Q/\sigma|$. So the normal tends to the $Q$ axis if $Q\to0$ and $\sigma\to\infty$, however close $x$ is to $-1$ and at any rate against $n$. For $Q\to Q_*>0$ and $\sigma\to\infty$ both entries are dominated by $\psi(k+\sigma/Q)$.
For the Burr $K=\log\{\Gamma(1+w)\Gamma(k-w)/\Gamma(k)\}+w\log k$ and $w<k$. With $x=w/k$ the entry for $\eta$ is $w\{-\log(1-x)-x\}/x^2$ plus a term of order $1/(1-x)$, both positive. For $w\ge1$ the entry for $h$ is at most $C\log(2+w)/w$ times this. For `invburr` $w<1$, and the entries are smooth up to $\eta=0$ but for the pole.
*Poles.* Near a pole the function is $-\log z$ plus a $C^1$ function, with $z=k+\sigma/Q$, $k-w$ or $1-w$. So on the level set $\log z$ moves by $O(n^{-1/2})$ and $z$ by $o(n^{-1/2})$, also when $z_0$ is much smaller than $n^{-1/2}$. In the row for Lemma 3 the function is monotone in $q$ and tends to $\infty$ where the mean becomes infinite, so the restriction to finite means cuts nothing off.
*Infinite means.* The null is $\{z\le0\}$, in the limit the model cut with a half-space that contains $o$. For $q\to0$ its edge is parallel to the face, except for `invburr`. Then $D\le\chi^2_1$. For `invburr` it contains the plane $w=w_0$, so $c(\rho)$ is enough. $\square$

*Proof, tails.* *Transformed gammas.* The density $g_Q$ has the exponent $-J(Qy)/Q^2$, $J(u)=e^u-1-u$. Integrate the score for $Q$ over the tail by parts. With $u=Qy$ and $|y|\ge1$ the entry for $Q$ is in absolute value at least
$$Q^{-2}\{u\coth(u/2)-2\}-O(|Q|/|y|+Q^2)\ge c\min(y^2,|y/Q|)-o(1),$$
because $u\coth(u/2)$ increases in $|u|$. The entry for $h$ is $y$. For $Q\to Q_*>0$ the upper tail is dominated by $G_k$ at a large value and holds $\sigma/Q$. The lower tail is $\approx e^{k\log t}/\Gamma(k+1)$ at $t\to0$ and holds $\sigma Q$. Reflect for $Q_*<0$.
*Burr.* With $v=\eta e^\tau$ the normal is $(1,\tau,e^\tau\{(1+v)\log(1+v)-v\}/v^2)$. The last entry is at least $c\min\{e^\tau,\log(1+v)/\eta\}$ for large $\tau$, and $O(e^\tau)$ for $\tau\to-\infty$. For $\eta\to\eta_*>0$ and $\tau\to\infty$ the limit is $(0,1,1/\eta_*)$, which holds the index.
*`emg`.* The characteristic function gives $\partial_bP(X>x_0)=\frac13p''(y)$ exactly, in units of $S$. Here $p$ is the density with a second exponential $cE'$ added, and $g=p+cp'$ is that of $X$. Let $r=(\log p)'$. Then $r'\ge-1/(1-c^2)$, since $p$ is a normal mixture, and the entry for $b$ is
$$\frac{p''}{3g}=\frac{r^2+r'}{3(1+cr)}.$$
For $y\to-\infty$, $r\ge|y|-c$, so this is at least of order $\min(y^2,|y|/c)$. For $y\to\infty$ and $c\to0$, $1/(1+cr)=EV/c$, where $V$ is normal with mean $y+2c-1/c$ and variance $1-c^2$, cut to $V>0$. So $r=-y(1+o(1))+O(c)$ up to $y=1/(2c)$. Beyond it $|r|$ increases, as $p$ is log-concave, and $EV/c\ge\max\{1,(y-1/c)/c\}$. In all cases the entry is much larger than $|y|$. For $c\to c_*\in(0,1)$ use the native $(\mu,\sigma,1/\lambda)$ and the density $g$ of $X$. The normal is exactly $(1,-\sigma g'(x_0)/g(x_0),\lambda V_0)$ with $V_0=E(\text{exponential part}\mid X=x_0)$. It holds $\lambda$ for $x_0\to\infty$ and $\sigma$ for $x_0\to-\infty$. $\square$

**Why $4.23$ is needed.** At the lognormal face the mean has $|\rho|=\sigma_0^2/\sqrt{6+3\sigma_0^2+\sigma_0^4}$, and a tail has the $|\rho|$ of the quantiles above with $z=y_0$. Both tend to $1$. So does $\rho$ for the `burr` mean as $w_0\to\infty$ ($.81$ at $5$, $.98$ at $20$) and for both Burr tails ($.98$ at $y_0=3$). For the `invburr` mean $|\rho|$ grows from $.13$ at $w_0=0$ to $.78$ at $w_0=1$.

**Check.** In arithmetic of 100 digits or more we solved for the level sets at $n=10^6$ and $10^{12}$, and for means and Burr tails also $10^{18}$. Scales were $n^{.1}$ to $n^3$, $Q_0$, $\eta_0$ and $b_0$ were $n^{-.05}$ to $n^{-.5}$, $|y_0|$ was $n^{.02}$ to $n$, and distances to the poles were $n^{-.3}$ to $n^{-2}$. On a ball of radius $2$ the largest distance from the tangent plane was $.02$ at $n=10^6$ and $2\cdot10^{-4}$ at $10^{12}$. The direction itself settles slowly, like $1/\sigma_0$ or $1/|y_0|$, so near a face the limit says little about moderate $n$.

### By transformation

By part 4 of Theorem 29 the [gamma](interest.md#the-gamma) gives `invgamma` ($1/X$), `naka` ($X^2$) and `lgamma` ($\log X$). The [Lomax](lomax.md#every-function) gives `invpareto` ($1/X$). Any function needs $7.81$. The scale or rate needs $5.99$, the index and a fixed quantile need the same as in the parent at level $p$ or $1-p$, and $P(X>x_0)$ needs at least $6.06$.

A mean is another function after a transformation. For `invgamma` with index $\alpha$ it is $3.84$: its logarithm is $-\log\mu_g+\log\{\alpha/(\alpha-1)\}$, with $\mu_g$ the mean of $1/X$. A finite mean has $\alpha>1$, so only the regular limits matter, and the normal turns slowly as in (3). If the true mean is infinite the null is $\{\alpha\le1\}$, and $D$ is at most $\chi^2_1$ in the limit.

**Counts.** `pois`, `geom`, `binom` and `nbinom` with known size, and `zeta` need $6.185$ for every one-to-one function as $n\to\infty$, by Theorem 32. At small $n$ [some need more](counts.md#one-parameter-families).

### Not claimed

| Family | What is missing |
|---|---|
| `gamma`, `lomax` and relatives, $P(X>x_0)$ | a proof that $6.06$ is enough. The types are complete |
| `frechet`, `gev`, `sgomp`, `tlambda`, `ged` | (A1) at the fitted bounds, and at the uniform for the last two |
| `gpd` with known threshold | [Theorem 12](generalized-pareto.md) has the limits but is not written as (H1) to (H3) |
| `lgser` | the limit as $q\to1$ with $-\log(1-q)$ of order $n$ |
| `trgamma`, `gengamma`, `invburr`: mean; all six with a lost knee: $P(X>x_0)$ | a proved number. The cutoff is the largest over the known [nulls at the knee](lost-knee.md#the-limit-nulls), which can only be simulated |
| `gb2` | both shapes to zero. One shape to zero is [done](gb2-knee.md#every-function-of-the-parameters), the lognormal and gamma edges are not checked |
| `sn` and others with a lost knee | their knees do not have the form of Theorem 10 |
| `nbinom` with both coefficients free | rare counts with a second parameter |

## Simulation

Full fits with $n=200$, 95 percent points of $D$. The standard error is about $.05$, $.08$ for the width and $.15$ for `laplace` and `weibull`. At $50$ SDs the grid for the null adds up to about $.1$.

| Function | Simulated | Limit |
|---|---|---:|
| `norm`: $P(X>x_0)$ with $x_0$ at $0$, $5$, $50$ SDs | 3.92, 3.91, 3.94 | 3.84 |
| `lnorm`: mean, $\sigma_0=.05,1,20$ | 3.93, 3.95, 3.90 | 3.84 |
| `laplace`: median, a far quantile | 3.95, 3.70 | 3.84 |
| `weibull`: mean, shape $20$, $1$, $.1$ | 3.85, 3.76, 4.12 | 3.84 |
| `power`: mean, shape $20$, $1$ | 3.85, 3.94 | 3.84 |
| the same, shape $.075$ | 5.83 | 6.06 |
| `pareto`: $P(X>x_0)=.14$ | 3.84 | 3.84 |
| the same, $P(X>x_0)=.93$ | 5.91 | 6.06 |
| `unif`: quantile at $.5$, $.2$, $.01$ | 6.02, 6.03, 6.07 | 5.99 |
| `unif`: width | 9.57 | 9.49 |
| `invgauss`: $P(X>x_0)$, $\kappa=.01$, $b=1$ | 4.84 | 4.89 |

**Slow convergence.** For `gompertz` and $P(X>x_0)$ the cutoff $4.23$ is right only in the limit. With the truth exponential and the null at its limit for large $x_0$, its simulated size is $7.9$ percent at $n=50$, $6.4$ at $n=200$ and $5.2$ at $n=3000$, with standard error $.2$ to $.3$.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- `invgauss`, $P(X>x_0)$ when $\kappa=\infty$ and $x_0$ is extreme: that the level sets become lines for all $x_0$ at once. Then $5.14$ would be enough, up to the grid. Until then $5.99$ is safe.
- Types for an endpoint where the density vanishes, and for the lost knees of two-piece and slant families.
- The [knee values](#means-and-tail-probabilities-of-these-families) of the mean and $P(X>x_0)$: proved bounds in place of simulation. A proof that $|\rho|\le.78$ for the `invburr` mean at the Weibull edge, in place of a grid.
- A proof of $6.06$ for slanted nulls, in place of quadrature.
