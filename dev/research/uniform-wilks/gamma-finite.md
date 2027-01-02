# The gamma at every sample size

Part of [Uniform Wilks sets](README.md). [Checks](check_gamma_finite.py). Written 2027-01-02. Steps 1 to 4 were reviewed once by an independent AI agent, whose corrections are included. Steps 5 to 9, found by another agent on the same day, replace a computer-assisted proof.

Take $n\ge2$ independent gamma observations, shape and scale both unknown.

**Theorem 23 (gamma, finite $n$).** For the scale and for the mean, for every $n\ge2$, every $c>0$ and every true gamma,
$$P(D>c)\le e^{-c(n-1)/(2n)}.$$
The right side is the limit as the shape tends to $0$. So the smallest valid 95 percent cutoff at sample size $n$ is exactly
$$c_n^*=2\log20\cdot\frac n{n-1}=5.99\,\frac n{n-1}.$$

| $n$ | 2 | 3 | 5 | 10 | 20 | 100 |
|---|---:|---:|---:|---:|---:|---:|
| $c_n^*$ | 11.98 | 8.99 | 7.49 | 6.66 | 6.31 | 6.05 |

It settles a conjecture from an earlier version of [gamma](gamma.md#finite-samples). It also covers the scale of the inverse gamma and the mean square of the Nakagami with all shapes allowed, by taking reciprocals and squares.

**Status.** Proved in Lean for every $n\ge2$, with no assumptions beyond the model: the bound, the coverage of at least 95 percent and the exact cutoff, for the [mean](../../lean/Asymptotics/Uniform/GammaFiniteLemma.lean) and the [scale](../../lean/Asymptotics/Uniform/GammaFiniteScale.lean). The Lean proof follows the one below, with a shorter Step 3 that needs neither Brunn–Minkowski nor (2). The first proof of Lemma 1 needed a computer: grids of up to 230,000 points for each $n\le59$, which a referee repeated with interval arithmetic. That proof and its scripts are in the git history at `33294016e`. The scale of the Lomax is only simulated.

## Notation

As in [gamma](gamma.md#step-2-the-likelihood-splits): $W=\log\bar x-\overline{\log x}$, $k(\alpha)=\log\alpha-\psi(\alpha)$, $m(\alpha)=-\alpha^2k'(\alpha)=\alpha^2\psi'(\alpha)-\alpha$ and $N(\alpha)=\alpha\psi(\alpha)-\alpha-\log\Gamma(\alpha)$, so that $dN=-\alpha\,dk$. For $w>0$ let $\alpha(w)$ solve $k(\alpha)=w$; then $\hat\alpha=\alpha(W)$. Put $s(w)=-N(\alpha(w))$. Then
$$s'(w)=\alpha(w),\qquad \alpha'(w)=-\alpha^2/m .$$

Put $q(t)=\frac1{1-e^{-t}}-\frac1t$. Then $k(\alpha)=\int_0^\infty e^{-\alpha t}q(t)\,dt$. Two facts about $q$, with $u=t/2$:

- $q'(t)=\frac14(u^{-2}-\sinh^{-2}u)$ is positive and decreasing from $\frac1{12}$, the second because $(\sinh u/u)^3\ge\cosh u$.
- $t^2q'(t)=1-(u/\sinh u)^2$ increases to $1$.

Since $q$ increases from $\frac12$ to $1$, both $\alpha k(\alpha)=\int e^{-t}q(t/\alpha)dt$ and $m(\alpha)=\int te^{-t}q(t/\alpha)dt$ decrease from $1$ to $\frac12$.

## Step 1. A volume

The density of $W$ is proportional to $\kappa(w)e^{-n\alpha_0w}$ with $\kappa$ free of $\alpha_0$. Let $K(w)=\int_0^w\kappa$ and $h=\kappa/K$.

**$K$ is a volume.** Put $z_i=\log x_i$ and integrate out the translation of $z$. This leaves the density proportional to $e^{-n\alpha_0W(z)}$ on $\mathbb R^n/\mathbb R\mathbf 1$. So $K(w)$ is, up to a constant, the volume of $\{W\le w\}$ in dimension $n-1$. As $W=\log\bar x-\bar z$ is convex in $z$, this set is convex, and by Brunn–Minkowski $K^{1/(n-1)}$ is concave. We only use that $h$ is nonincreasing.

**Lemma 1.** $h(w)\ge(n-1)\,\alpha(w)$ for all $w>0$ and $n\ge2$. Equivalently, $K(w)\,e^{-(n-1)s(w)}$ is nondecreasing.

Steps 2 and 3 derive the theorem from it, where Step 3 also uses (2) from Step 4. Steps 4 to 9 prove it.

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

## Step 4. The renewal equation and a bound from above

The Laplace transform of $\kappa$ is $n^s\Gamma(s/n)^n/\Gamma(s)$ up to a constant, by the moments of $W$. Its logarithmic derivative is $-\{k(s/n)-k(s)\}$. Hence
$$w\kappa(w)=\int_0^w\rho(x)\kappa(w-x)dx,\qquad\rho(x)=nq(nx)-q(x),$$
and by parts
$$w\,h(w)=\rho(0)+\int_0^w\rho'(x)P(x)\,dx,\qquad P(x)=\frac{K(w-x)}{K(w)}=\exp\Bigl(-\int_{w-x}^wh\Bigr).\tag{1}$$
Here $\rho(0)=\frac{n-1}2$ and $0\le\rho'(x)\le\rho'(0)=\frac{n^2-1}{12}$, by the first two facts about $q$.

$h$ is nonincreasing, so $P(x)\le e^{-h(w)x}$, and (1) gives $wh\le h\{k(h/n)-k(h)\}$. Parametrize $w$ by $a>0$ through
$$w=k(a)-k(na).$$
The right side decreases in $a$, so $h(w)\le na$. Write $p=1/a$, $\tilde p=1/\alpha(w)$ and $\hat k(p)=k(1/p)$. The function $\hat k$ has derivative $m(1/p)\in(\frac12,1)$, which increases, so it is convex with $\hat k(0)=0$, and $\hat k(\tilde p)=\hat k(p)-\hat k(p/n)$. Superadditivity gives $(1-\frac1n)p\le\tilde p\le p$. Also $p-\tilde p\ge\hat k(p/n)\ge p/(2n)$, which gives
$$(n-1)\alpha\le na\le(n-\tfrac12)\alpha .\tag{2}$$

From here on $c=n-1$, not a cutoff. Put $J=e^{cs}$, $j=J'=c\alpha J$ and $b=j/J=c\alpha$. Lemma 1 says $\kappa/K\ge j/J$.

The case $n=2$ is explicit (Step 9). For $n\ge3$ the plan is this. $\kappa$ solves a renewal equation. Step 6 shows that $j$ is a strict subsolution of the differentiated equation. Step 5 shows that this is enough, by looking at the first point where $h$ would touch $b$. Step 6 needs one fact about the gamma function, that $q'$ is positive and decreasing. The rest is a sign pattern of an elementary function (Steps 7 and 8).

**Facts used.**

1. The renewal equation of Step 4, with $\rho(x)=nq(nx)-q(x)$ and $\rho(0)=c/2$.
2. $0<q'\le\frac1{12}$ and $q'$ is strictly decreasing. Also $\rho'\ge0$ and $\rho''\le0$.
   All follow from: $t^2q'(t)$ increases and $t^3q''(t)=-2+2u^3\cosh u/\sinh^3u$ (with $u=t/2$) decreases from $0$. The second says $3(u\coth u-1)\ge u\tanh u$. With $v=2u$ this is $v(2+\cosh v)\ge3\sinh v$, true for each power of $v$ since $2k+1\ge3$ for $k\ge1$. Then $\rho''(x)=x^{-3}\{(nx)^3q''(nx)-x^3q''(x)\}\le0$.
3. $m(\alpha)$ is decreasing with $\frac12<m<1$, and $\frac{d}{dw}\frac1{\alpha(w)}=\frac1{m(\alpha(w))}$.
4. $\alpha k(\alpha)=\frac12+\int_0^\infty q'(y)e^{-\alpha y}dy$ and $m(\alpha)-\alpha k(\alpha)=\alpha\int_0^\infty y\,q'(y)e^{-\alpha y}dy$. The first is an integration by parts. The second follows from it, as $m-\alpha k=-\alpha(\alpha k)'$.
5. As $w\to0$, $\alpha(w)\sim\frac1{2w}$. So $s\to-\infty$ and $J\to0$.

By 1, $\kappa$ is continuous on $(0,\infty)$, then $C^1$, and
$$w\kappa'(w)=(\rho(0)-1)\kappa(w)+\int_0^w\rho'(x)\kappa(w-x)dx. \tag{3}$$
Integrating 1 by parts gives $wh(w)\ge\rho(0)$, so $h\to\infty$ as $w\to0$.

## Step 5. A strict subsolution is enough ($n\ge3$)

Suppose that for all $v>0$
$$v\,j'(v)<(\rho(0)-1)j(v)+\int_0^v\rho'(x)j(v-x)dx. \tag{C}$$
Then $h\ge b$.

*Proof.* We have $j'/j=c\alpha-\alpha/m=\alpha(c-1/m)>0$, because $c\ge2>1/m$. Fix $\varepsilon>0$. The function $b(w+\varepsilon)$ is bounded near $w=0$, where $h\to\infty$. Suppose $h(w)>b(w+\varepsilon)$ fails somewhere, let $w_0$ be the first such point, and put $v=w_0+\varepsilon$. Then $K(w)/J(w+\varepsilon)$ increases on $(0,w_0]$. Scale $K$ so that the ratio is $1$ at $w_0$. Then $K(w_0-x)\le J(v-x)$ for $0\le x\le w_0$, $K(w_0)=J(v)$ and $\kappa(w_0)=j(v)$. Since $K(0)=J(0)=0$, integration by parts and $\rho''\le0$ give
$$\int_0^{w_0}\rho'(x)\kappa(w_0-x)dx=\rho'(0)K(w_0)+\int_0^{w_0}\rho''(x)K(w_0-x)dx\ge\rho'(0)J(v)+\int_0^v\rho''(x)J(v-x)dx=\int_0^v\rho'(x)j(v-x)dx .$$
By (3) and (C), $w_0\kappa'(w_0)>vj'(v)\ge w_0j'(v)$. So $\kappa'(w_0)>j'(v)$, and
$$h'(w_0)=\frac{\kappa'}{K}-h^2>\frac{j'(v)}{J(v)}-b(v)^2=b'(v).$$
But $h(w)-b(w+\varepsilon)$ is positive before $w_0$ and zero there, so its derivative at $w_0$ is at most $0$. Contradiction. Let $\varepsilon\to0$. $\square$

## Step 6. Reduction of (C) to an elementary function

Fix $w$ and write $a=\alpha(w)$, $m=m(a)$, $\beta=1/m\in(1,2)$. Dividing by $j(w)$ and using $wj'/j=cwa-wa/m$, (C) reads
$$1-\frac{wa}m+c\Bigl(wa-\frac12\Bigr)<\int_0^w\rho'(x)\frac{j(w-x)}{j(w)}dx. \tag{C'}$$

*Right side.* Let $e=c\int_{w-x}^w\alpha$, which runs from $0$ to $\infty$ as $x$ runs from $0$ to $w$. As $j(w-x)/j(w)\,dx=\frac1{ca}e^{-e}de$, the right side is $\frac1{ca}\int_0^\infty\rho'(x(e))e^{-e}de$. By fact 3, $1/\alpha(w-x)\le\frac1a-\frac xm$, since $1/m(\alpha(\cdot))$ is larger to the left of $w$. So $\alpha(w-x)\ge a/(1-ax/m)$ and $e\ge-cm\log(1-ax/m)$, that is, $x(e)\le\frac ma(1-e^{-e/(cm)})$. Since $\rho'$ decreases, changing variable back gives
$$\int_0^w\rho'(x)\frac{j(w-x)}{j(w)}dx\ge\int_0^\infty\rho'(x)F(ax)dx,\qquad F(t)=(1-\beta t)_+^{r},\quad r=\frac c\beta-1>0 .$$
Inserting $\rho'(x)=n^2q'(nx)-q'(x)$, the lower bound is $\int_0^\infty q'(y)\{nF(ay/n)-F(ay)\}dy$.

*Left side.* By fact 4 it equals $\int_0^\infty q'(y)\{c+\beta ay\}e^{-ay}dy$.

So (C') follows from $\int_0^\infty q'(y)B(ay)dy>0$ with
$$B(t)=n\Bigl(1-\frac{\beta t}n\Bigr)_+^r-(1-\beta t)_+^r-e^{-t}(c+\beta t).$$

## Step 7. The integral of $B$ is positive

As $\int_0^\infty F=\frac1{\beta(r+1)}=\frac1c$,
$$\int_0^\infty B(t)dt=\frac{n^2-1}c-c-\beta=2-\beta>0 .$$

Suppose $B$ is positive on $(0,t_0)$ and negative after $t_0$ (Step 8). With $y_0=t_0/a$, $\{q'(y)-q'(y_0)\}B(ay)\ge0$ for every $y$, because $q'$ decreases. Hence
$$\int_0^\infty q'(y)B(ay)dy\ge q'(y_0)\int_0^\infty B(ay)dy=q'(y_0)\frac{2-\beta}a>0 .$$

## Step 8. $B$ changes sign once, from plus to minus ($n\ge3$, $1<\beta<2$)

**$t\ge n/\beta$.** Only the last term is left, so $B<0$.

**$1/\beta\le t<n/\beta$.** The middle term is zero and $B$ has the sign of
$$L(t)=\log n+r\log(1-\tfrac{\beta t}n)+t-\log(c+\beta t),\qquad L'=1-\frac{c-\beta}{n-\beta t}-\frac\beta{c+\beta t}.$$
Consider $L$ on all of $[0,n/\beta)$. There $L(0)=\log\frac nc>0$ and $L'(0)=\frac{c-\beta}{nc}>0$. The sign of $L''$ is that of $\bigl(\frac{n-\beta t}{c+\beta t}\bigr)^2-\frac{c-\beta}\beta$, which decreases in $t$. So $L'$ first increases (possibly not at all) and then decreases, to $-\infty$. Starting positive, it changes sign once. So $L$ rises from a positive value and then falls to $-\infty$: it is positive, then negative.

**$0<t<1/\beta$.** Here $B>0$. Put $z=\beta t\in(0,1)$.

- *$n=3$.* Then $0<r<1$, so $v\mapsto(1-vz)^r$ is concave on $[0,1]$, and $3(1-\frac z3)^r\ge(1-z)^r+2$. So $B\ge2-e^{-t}(2+\beta t)>0$, as $\beta t<2t<2(e^t-1)$.
- *$n\ge4$.* Let $y=(1-z/n)^r\in(0,1)$. By Bernoulli $1-z\le(1-z/n)^n$, so $B\ge ny-y^n-e^{-t}(c+\beta t)$. Also $\log y\ge-\frac{rz}{n-z}\ge-\frac{rz}{c}=-\theta t$ with $\theta=1-\frac\beta c$. Since $ny-y^n$ increases on $[0,1]$,
$$e^tB\ge n\,e^{\beta t/c}-e^{(1-n\theta)t}-c-\beta t\ge1+\frac{\beta t}c-e^{(1-n\theta)t},$$
by $n e^{\beta t/c}\ge n+\beta t+\frac{\beta t}c$. Finally $1-n\theta=\frac{\beta(c+1)-c^2}c<0$, because $c^2-2c-2>0$ for $c\ge3$. So $e^tB>0$.

This proves (C), and with Step 5 the lemma for $n\ge3$. $\square$

## Step 9. $n=2$

With $z_1-z_2=2\theta$, $\theta>0$, we have $e^W=\cosh\theta$ and $K\propto\theta$. So $h=\frac1p$ with $p=\theta\tanh\theta$. As $k$ decreases, $h\ge\alpha(w)$ says $k(1/p)\le\log\cosh\theta$.

**$\theta\ge3.57$.** From $\psi(1+a)\ge-\gamma$, $k(a)=\frac1a+\log a-\psi(1+a)\le\frac1a+\log a+\gamma$. Since $1\le p\le\theta$ and $x-\log x$ increases on $[1,\infty)$, $k(1/p)\le\theta-\log\theta+\gamma$. This is at most $\theta-\log2<\log\cosh\theta$ because $\log3.57>1.272>\gamma+\log2$ ($=1.2703\ldots$).

**$\theta\le3.57$.** By fact 4 and $q'\le\frac1{12}$, $k(1/p)\le\frac p2+\frac{p^2}{12}$. Let $f(\theta)=\log\cosh\theta-\frac p2-\frac{p^2}{12}$. With $x=2\theta$, $f'$ has the sign of
$$6(1+\cosh x)(\sinh x-x)-x\sinh x(\sinh x+x)=\sum_{i\ge0}c_i\frac{x^{2i+1}}{(2i+1)!},\qquad c_i=4^i\Bigl(6-\frac{2i+1}2\Bigr)+6-6(2i+1)-2i(2i+1)\quad(i\ge1),\quad c_0=0.$$
Here $c_1=0$, $c_2,\dots,c_5=12,82,264,342$, and $c_i<0$ for $i\ge6$. Dividing by $x^{11}$, the terms with $i\le5$ are nonincreasing in $x$ and the others strictly decreasing, so the sum changes sign once, from plus to minus. So $f$ rises and then falls, and on $[0,3.57]$ it is at least $\min\{f(0),f(3.57)\}$. Here $f(0)=0$. At $3.57$, $p\le3.57$ gives $f\ge3.57-\log2-1.785-1.0621>0.029$. $\square$

## Exact coverage at every truth

Added 2027-01-02, not reviewed. The constant $c_n^*$ covers too often when $n\alpha_0$ is large, about $98$ percent. For the mean this can be avoided. Given $\mu=\mu_0$ the gamma is an exponential family in $\alpha$ with sufficient statistic $V=W+H$. By Step 2 the law of $W$ given $V=v$ has density proportional to $\kappa(w)\omega(v-w)$ on $(0,v)$, without $\alpha_0$, and $D$ decreases in $W$. So
$$p(\mu_0)=P(W\le W_{obs}\mid V=V_{obs})$$
is exactly uniform at every truth and every $n$, and $\{\mu:p(\mu)>.05\}$ covers with probability exactly $95$ percent.

Since $p$ depends on $\mu$ only through $H$, this is again a Wilks set: $D\le c_n(\hat\alpha)$, with a cutoff that depends only on $n$ and the fitted shape. This assumes that $p$ decreases in $H$, which we have not proved. By [quadrature](check_gamma_finite.py):

| $n$ | $c_n^*$ | $n\hat\alpha=.001$ | $.1$ | $1$ | $10$ | $100$ |
|---:|---:|---:|---:|---:|---:|---:|
| 2 | 11.98 | 11.97 | 11.41 | 10.40 | 10.18 | 10.14 |
| 5 | 7.49 | 7.47 | 6.93 | 5.71 | 5.35 | 5.37 |
| 10 | 6.66 | 6.64 | 6.12 | 4.93 | 4.49 | 4.50 |
| 20 | 6.31 | 6.29 | 5.78 | 4.64 | 4.15 | 4.15 |

In simulations with $n=2,5,20$ and shapes from $.01/n$ to $20$ the coverage is $95$ percent within the error.

**How general is it?** Exactness needs a null model with a sufficient statistic that is not the whole sample, for a *fixed value* of the function. That is rare: exponential families with the right function, and, by invariance instead, location-scale families. The Lomax has neither. What does generalize is the form: a cutoff that depends on the estimated local parameter, here $n\hat\alpha$, as in [gamma](gamma.md).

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

- Numerically $h_n/(n-1)$ decreases in $n$, with limit $\alpha(w)$: the logarithmic growth rate per dimension of the volume of $\{W\le w\}$ falls with the dimension. That would give Lemma 1 at once. Not proved.
- The Lomax scale and the other vanishing-index families at finite $n$.
