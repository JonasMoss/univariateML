# The gamma at every sample size

Part of [Uniform Wilks sets](README.md). [Checks](check_gamma_finite.py). [Interval version](check_gamma_finite_intervals.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

Take $n\ge2$ independent gamma observations, shape and scale both unknown.

**Theorem 23 (gamma, finite $n$).** For the scale and for the mean, for every $n\ge2$, every $c>0$ and every true gamma,
$$P(D>c)\le e^{-c(n-1)/(2n)}.$$
The right side is the limit as the shape tends to $0$. So the smallest valid 95 percent cutoff at sample size $n$ is exactly
$$c_n^*=2\log20\cdot\frac n{n-1}=5.99\,\frac n{n-1}.$$

| $n$ | 2 | 3 | 5 | 10 | 20 | 100 |
|---|---:|---:|---:|---:|---:|---:|
| $c_n^*$ | 11.98 | 8.99 | 7.49 | 6.66 | 6.31 | 6.05 |

It settles a conjecture from an earlier version of [gamma](gamma.md#finite-samples). It also covers the scale of the inverse gamma and the mean square of the Nakagami with all shapes allowed, by taking reciprocals and squares.

**Status.** Steps 1 to 3 are proved by hand for every $n$. With the upper bound (2), also proved by hand, they reduce the theorem to Lemma 1. Lemma 1 has a computer-assisted proof:

- For $n\ge60$ it is reduced by hand to two inequalities in one variable, one on a compact rectangle, and a polynomial one. The polynomial is checked in exact rational arithmetic, the others on grids with monotone bounds between the points.
- For $2\le n\le59$ both ends of the range are done by hand, apart from the one-variable inequality. In between a finite grid is checked, again with monotone bounds.

The grid checks cover every point between the grid points, but the main script uses ordinary floating point. The referee repeated all of them with separate code and outward-rounded intervals, and they pass, with a relative slack of at least $2.4\cdot10^{-6}$ in the middle range and $2.6\cdot10^{-7}$ in (L). That code is kept. Its only numerical assumption is that the elementary functions of numpy are within 8 units in the last place. The scale of the Lomax is only simulated.

## Notation

As in [gamma](gamma.md#step-2-the-likelihood-splits): $W=\log\bar x-\overline{\log x}$, $k(\alpha)=\log\alpha-\psi(\alpha)$, $m(\alpha)=-\alpha^2k'(\alpha)=\alpha^2\psi'(\alpha)-\alpha$ and $N(\alpha)=\alpha\psi(\alpha)-\alpha-\log\Gamma(\alpha)$, so that $dN=-\alpha\,dk$. For $w>0$ let $\alpha(w)$ solve $k(\alpha)=w$; then $\hat\alpha=\alpha(W)$. Put $s(w)=-N(\alpha(w))$. Then
$$s'(w)=\alpha(w),\qquad \alpha'(w)=-\alpha^2/m .$$

Put $q(t)=\frac1{1-e^{-t}}-\frac1t$. Then $k(\alpha)=\int_0^\infty e^{-\alpha t}q(t)\,dt$. Three facts about $q$, with $u=t/2$:

- $q'(t)=\frac14(u^{-2}-\sinh^{-2}u)$ is positive and decreasing from $\frac1{12}$, the second because $(\sinh u/u)^3\ge\cosh u$.
- $t^2q'(t)=1-(u/\sinh u)^2$ increases to $1$.
- $q'(t)\ge\frac1{12}-\frac{t^2}{240}$. Indeed $q'=\sum_j\frac{2(x_j-t^2)}{(x_j+t^2)^2}$ with $x_j=4\pi^2j^2$, and $\frac{1-y}{(1+y)^2}\ge1-3y$.

Since $q$ increases from $\frac12$ to $1$, both $\alpha k(\alpha)=\int e^{-t}q(t/\alpha)dt$ and $m(\alpha)=\int te^{-t}q(t/\alpha)dt$ decrease from $1$ to $\frac12$.

## Step 1. A volume

The density of $W$ is proportional to $\kappa(w)e^{-n\alpha_0w}$ with $\kappa$ free of $\alpha_0$. Let $K(w)=\int_0^w\kappa$ and $h=\kappa/K$.

**$K$ is a volume.** Put $z_i=\log x_i$ and integrate out the translation of $z$. This leaves the density proportional to $e^{-n\alpha_0W(z)}$ on $\mathbb R^n/\mathbb R\mathbf 1$. So $K(w)$ is, up to a constant, the volume of $\{W\le w\}$ in dimension $n-1$. As $W=\log\bar x-\bar z$ is convex in $z$, this set is convex, and by Brunn–Minkowski $K^{1/(n-1)}$ is concave. We only use that $h$ is nonincreasing.

**Lemma 1.** $h(w)\ge(n-1)\,\alpha(w)$ for all $w>0$ and $n\ge2$. Equivalently, $K(w)\,e^{-(n-1)s(w)}$ is nondecreasing.

Steps 2 and 3 derive the theorem from it. Steps 4 to 7 prove it.

## Step 2. The mean

Let $r=\bar x/\mu_0$ and $H=r-1-\log r$. The null fit $\alpha_1$ solves $k(\alpha_1)=V$ with $V=W+H$, and $D=2n\{N(\hat\alpha)-N(\alpha_1)\}=2n\{s(V)-s(W)\}$. By Lemma 1 of [gamma](gamma.md#step-1-the-known-shape-statistic-is-below-chi2_2), $H$ has density proportional to $\omega(x)e^{-n\alpha_0x}$ with $\omega$ decreasing, and it is independent of $W$. So given $V=v$ the density of $W$ is proportional to $\kappa(w)\omega(v-w)$ on $(0,v)$, whatever $\alpha_0$ is. Let $w_*$ solve $2n\{s(v)-s(w_*)\}=c$. Since $\omega(v-w)$ increases in $w$,
$$P(D>c\mid V=v)=P(W<w_*\mid V=v)\le\frac{K(w_*)}{K(v)}\le e^{-(n-1)\{s(v)-s(w_*)\}}=e^{-c(n-1)/(2n)}.\qquad\square$$

## Step 3. The scale

Take $\theta_0=1$. Under the null $L=\overline{\log x}$ is sufficient. Given $L$, put $x=x(w)=e^{L+w}$, the value of $\bar x$ at $W=w$. The density of $W$ is proportional to $\kappa(w)e^{-nx}$, and $D=2nd(w)$ with
$$d(w)=s(w_1)-s(w)+x-\alpha_1,\qquad d'(w)=x-\alpha(w),$$
where $\psi(\alpha_1)=L$ and $w_1$ is the point with $x=\alpha(w_1)=\alpha_1$. So $d$ falls from $\infty$ to $0$ on $(0,w_1)$ and rises to $\infty$ after it. It is enough to show that the integrals
$$T_-=\int_0^w\kappa e^{-nx}\ (w<w_1),\qquad T_+=\int_w^\infty\kappa e^{-nx}\ (w>w_1),$$
times $e^{(n-1)d(w)}$, are largest at $w_1$.

*Left.* We need $\kappa e^{-nx}\ge(n-1)(\alpha-x)T_-$. Integrate $T_-$ by parts and use Lemma 1 twice. It is enough that
$$I:=\int_0^wn\,x(u)\,e^{\Psi(w)-\Psi(u)}du\le\xi:=\frac x{\alpha-x},\qquad \Psi=nx-(n-1)s.$$
Here $I'=nx+\Psi'I$ with $\Psi'=nx-(n-1)\alpha$. Since $\alpha\xi=x+x\xi$, we have $nx+\Psi'\xi=\alpha\xi$. With $y=x/\alpha$, $y'=y(1+\alpha/m)$, and so
$$\xi'=\frac{y(1+\alpha/m)}{(1-y)^2}\ge\frac{y\alpha}{1-y}=\alpha\xi .$$
So $(\xi-I)e^{-\Psi}$ is nondecreasing. It tends to $0$ as $w\to0$, hence $I\le\xi$.

*Right.* Put $Z=\kappa e^{-nx}/\{(n-1)(x-\alpha)\}$. We need $T_+\le Z$, and $-Z'\ge\kappa e^{-nx}$ is enough. That says
$$\frac{\kappa'}\kappa\le(n-1)\alpha+x+\frac{x+\alpha^2/m}{x-\alpha}.$$
As $h$ is nonincreasing, $\kappa'/\kappa\le h$, and $h\le(n-1)\alpha+\tfrac12\alpha$ by (2) below. Here $x>\alpha$. $\square$

## Step 4. Two bounds for $h$

The Laplace transform of $\kappa$ is $n^s\Gamma(s/n)^n/\Gamma(s)$ up to a constant, by the moments of $W$. Its logarithmic derivative is $-\{k(s/n)-k(s)\}$. Hence
$$w\kappa(w)=\int_0^w\rho(x)\kappa(w-x)dx,\qquad\rho(x)=nq(nx)-q(x),$$
and by parts
$$w\,h(w)=\rho(0)+\int_0^w\rho'(x)P(x)\,dx,\qquad P(x)=\frac{K(w-x)}{K(w)}=\exp\Bigl(-\int_{w-x}^wh\Bigr).\tag{1}$$
Here $\rho(0)=\frac{n-1}2$ and $0\le\rho'(x)\le\rho'(0)=\frac{n^2-1}{12}$, by the first two facts about $q$.

**From above.** $h$ is nonincreasing, so $P(x)\le e^{-h(w)x}$, and (1) gives $wh\le h\{k(h/n)-k(h)\}$. Parametrize $w$ by $a>0$ through
$$w=k(a)-k(na).$$
The right side decreases in $a$, so $h(w)\le na=:\beta(w)$. Write $p=1/a$, $\tilde p=1/\alpha(w)$ and $\hat k(p)=k(1/p)$. The function $\hat k$ has derivative $m(1/p)\in(\frac12,1)$, which increases, so it is convex with $\hat k(0)=0$, and $\hat k(\tilde p)=\hat k(p)-\hat k(p/n)$. Superadditivity gives $(1-\frac1n)p\le\tilde p\le p$. Also $p-\tilde p\ge\hat k(p/n)\ge p/(2n)$, which gives
$$(n-1)\alpha\le\beta\le(n-\tfrac12)\alpha .\tag{2}$$

**From below.** Insert $h\le\beta$ in (1). Let $\bar P(x)=\exp(-\int_{w-x}^w\beta)$ for $x<w$ and $0$ after that. As $\int_0^\infty\rho(x)\beta e^{-\beta x}dx=\beta w$ with $\beta=\beta(w)$,
$$w\,h(w)\ge\beta w-\int_0^\infty\rho'(x)\,\{e^{-\beta x}-\bar P(x)\}\,dx .$$
So Lemma 1 holds at $w$ if
$$\int_0^\infty\rho'(x)\,\{e^{-\beta x}-\bar P(x)\}\,dx\le w\{na-(n-1)\alpha(w)\}.\tag{3}$$
This no longer involves $\kappa$. Everything is explicit, since $\int\beta\,dw=N(na)-nN(a)$. Put $M(a)=n\,m(a)-m(na)$. Then $d(1/\beta)/dw=1/M$, and $M\ge\frac{n-1}2$ because $m$ decreases.

## Step 5. Small $w$, for each $n$

Let $c=\frac{n-1}2$. By (1) $h\ge c/w$, so $P(x)\le(1-x/w)^c$, and (1) again gives $h\le c/w+\frac{n-1}6$. Hence $P(x)\ge(1-x/w)^c(1-\frac{n-1}6x)$. With $\rho'(x)\ge\rho'(0)-\frac{n^4x^2}{240}$,
$$\frac{wh}{n-1}\ge\frac12+\frac w6-\frac{(n-1)w^2}{18(n+3)}-\frac{n^4w^3}{15(n^2-1)(n+3)(n+5)} .$$
On the other side $\hat k(p)\le\frac p2+\frac{p^2}{12}$ gives $w\alpha(w)\le\frac14\{1+\sqrt{1+4w/3}\}\le\frac12+\frac w6-\frac{w^2}{18}+\frac{w^3}{27}$. So Lemma 1 holds for
$$w\le w_n:=\frac{2}{9(n+3)}\Big/\Bigl\{\frac1{27}+\frac{n^4}{15(n^2-1)(n+3)(n+5)}\Bigr\}.$$

## Step 6. Small $a$, that is large $w$, for all $n$

As $d(1/\beta)/dw\le1/c$, $\bar P(x)\ge(1-\beta x/c)_+^c$. Let $\Theta_n=\sup_{y>0}y^{-2}\{1-e^y(1-y/c)_+^c\}$ and $\mu(a)=-a\,m'(a)=a^2\int_0^\infty q'(t)t^2e^{-at}dt$. Since $\rho'(x)\le n^2q'(nx)$, the left side of (3) is at most $n\Theta_n\mu(a)$.

For the right side let $a^+=\frac{n}{n-1}a$ and $b=na$. By (2) $a\le\alpha\le a^+$, so $w\alpha\ge a^+k(a^+)$. By convexity of $\hat k$,
$$m(a)\{\tilde p-(1-\tfrac1n)p\}\ge\hat k(p)-\hat k(\tfrac pn)-\hat k(p-\tfrac pn)\ge\tfrac pn\{m(a^+)-b\,k(b)\}.$$
So (3) follows from
$$n\Theta_n\,\mu(a)\,m(a)\le a^+k(a^+)\{m(a^+)-b\,k(b)\}.\tag{L}$$

- *Very small $a$.* Here $\mu(a)\le a$, $m(a)\le 1$, $m(a^+)\ge1-a^+$ and $bk(b)\le1-b\{\log(1/b)-\gamma\}$, with $\gamma$ Euler's constant. So (L) holds if $\log\frac1{na}\ge\gamma+2\Theta_n+\frac1{n-1}$.
- *Monotone in $n$.* With $y=ct$, $2c\,y^{-2}\{1-e^y(1-y/c)^c\}$ has the form $g(t)(1-e^{-cG(t)})/(cG(t))$ for $t<1$, with $g,G\ge0$, and $2/(ct^2)$ for $t\ge1$, so $2c\Theta_n$ and $n\Theta_n$ decrease in $n$. At fixed $a$ the right side of (L) increases in $n$. So (L) at $n=60$ gives (L) for every $n\ge60$.
- *The rest.* For one $n$, (L) is an inequality in one variable on a compact interval. All factors are monotone except $\mu$, and $\mu(a)/a^2$ decreases, so a grid check covers every $a$. At $n=60$ (L) holds for $a\le1.3$. For smaller $n$ it holds for $a\le a_L(n)$, from $a_L=.0018$ at $n=2$ to $1.3$ at $n=59$.

## Step 7. The remaining range

**$n\ge60$ and $a\ge1.3$.** The integrand in (3) is nonnegative and $\rho'\le\rho'(0)$. So the left side is at most $\rho'(0)\,\varepsilon(w)$ with $\varepsilon=\frac1\beta-\int_0^w\bar P$. Differentiation gives $\varepsilon'=\frac1M-\beta\varepsilon$. Let
$$G(a)=\frac{n-1}2+\frac{(n^2-1)(n+1)}{6n(n+3)\,(a+s)},\qquad s=.14 .$$
Then $E=\frac1{\beta(G+1)}$ satisfies $E'\ge\frac1M-\beta E$ if $M-G\ge\frac{-aG'(a)}{G+1}$, and then $\varepsilon\le E$. This condition is needed at all larger $a$ too. It follows from $G+1\ge\frac{n+1}2$, $m(na)\le\frac12+\frac1{6na}$ and
$$m(a)-\frac12\ge\frac{1+s/(n^2a)}{6(a+s)} .$$
For $a\ge2$ the last line follows from $m(a)\ge\frac12+\frac1{6a}-\frac1{30a^3}$. On $[1.3,2]$ it is checked on a grid.

With $v=\frac1n$ and $\Lambda=\frac{(1-v)p^2}{6w}\Big/\Bigl\{1+\frac{(1-v^2)}{3(1+3v)}\,\frac{p}{1+sp}\Bigr\}$, inequality (3) now follows from
$$\hat k(p_0)\le w=\hat k(p)-\hat k(vp),\qquad p_0=\frac{p(1-v)}{1-v\Lambda}.\tag{S}$$

- *$1.3\le a\le2$.* By convexity (S) follows from $\frac{1-\Lambda}{1-v\Lambda}\,m(1/p_0)\ge\frac12+\frac{vp}{12}$. It is checked on boxes covering $p\in[.5,1/1.3]$, $v\in[0,1/60]$. The smallest slack is $7\cdot10^{-4}$.
- *$a\ge2$.* Put $\pi(p)=\frac p2+\frac{p^2}{12}-\frac{p^4}{120}$. Since $\hat k'\ge\pi'$, it is enough that $\pi(p)-\pi(p_0)\ge\frac{vp}2+\frac{v^2p^2}{12}$, with $w$ in $\Lambda$ replaced by a polynomial lower bound. After clearing denominators this is $vp^3$ times a polynomial in $(p,v)$. All its Bernstein coefficients on $[0,\frac12]\times[0,\frac1{60}]$ are positive, in exact arithmetic.

**$2\le n\le59$, $w_n\le w\le W_n$**, where $W_n$ belongs to $a_L(n)$. Put $\bar P(x)=e^{-e}$. Then $x$ is a concave function of $e$, because $dx/de=1/\beta(w-x)$ falls. And $\rho$ is concave: $t^3q''(t)=-2+2u^3\cosh u/\sinh^3u$ decreases, since $3(u\coth u-1)\ge u\tanh u$. So
$$\rho(0)+\int\rho'\bar P=\int_0^\infty\rho(x(e))\,e^{-e}de$$
has a concave integrand factor, and replacing it by chords gives a lower bound $H(w)$ for $wh(w)$ as a finite sum. Both $h$ and $\alpha$ are nonincreasing. So if $H(w_{j+1})/w_{j+1}\ge(n-1)\alpha(w_j)$ at neighbours $w_j<w_{j+1}$, Lemma 1 holds between them. The script verifies this on grids of 230 to 230,000 points. $\square$

## Independent checks

The exact tail, by quadrature over $W$ with $\kappa$ from numerical inversion of its Laplace transform, divided by $e^{-c(n-1)/(2n)}$. It uses none of the bounds above. Entries are for the mean and the scale.

| $n$ | shape | $c=.5$ | $c=c_n^*$ | $c=25$ |
|---:|---:|---:|---:|---:|
| 2 | .001 | .990, .990 | .899, .900 | .629, .629 |
| 2 | 1 | .778, .806 | .616, .674 | .260, .204 |
| 5 | .001 | .978, .978 | .952, .953 | .835, .835 |
| 5 | 1 | .673, .692 | .404, .458 | .373, .433 |
| 20 | .001 | .939, .939 | .912, .912 | .873, .873 |
| 20 | 1 | .629, .635 | .312, .331 | .208, .239 |

Direct fits at $n=5$ and shape $.1$, 8000 samples, agree with the quadrature within two standard errors.

## The Lomax and other families

The Lomax scale has the same corner. A simulation with 40,000 samples per cell at $n=2,3,5$, thirteen indices from $10^{-4}$ to $1000$ and $c$ from $1$ to $15$ found no excess over $e^{-c(n-1)/(2n)}$ beyond two standard errors. The largest sizes were again at the corner. That script is not kept.

The proof does not carry over. It rests on a split of the likelihood special to the gamma: given the null sufficient statistic, $D$ depends on $W$ alone. The Lomax has no such statistic. For the families of [vanishing index](vanishing-index.md) the same bound is a guess only. One family lies exactly on it: the shifted exponential, at every truth.

## Open

- A proof of Lemma 1 without a computer. Numerically $h_n/(n-1)$ also decreases in $n$, with limit $\alpha(w)$. In words: the logarithmic growth rate per dimension of the volume of $\{W\le w\}$ falls with the dimension. That would prove Lemma 1 at once.
- The Lomax scale and the other vanishing-index families at finite $n$.
