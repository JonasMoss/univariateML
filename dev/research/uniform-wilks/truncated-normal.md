# Worked example: the truncated normal

Part of [Uniform Wilks sets](README.md). [Numerical check](check_truncated_normal.py).

Let $X$ be normal, conditioned on a window $[a,b]$ with at least one finite end. Put $T=(x,x^2)$,
$\theta=(\mu/\sigma^2,-1/(2\sigma^2))$ and $\psi(\theta)=\log\int_A e^{\theta\cdot T}dx$. The closure $\bar\Theta$ adds the edge
$\theta_2=0$: exponential, truncated exponential and uniform laws. The [pointwise note](../asymptotics-coverage/truncation.md)
proves the law closure, smoothness of $\psi$ up to the edge, and the limits at a fixed truth. It writes $1/\tau^2$ for the residual variance
of $X^2$ given $X$.

**Summary.** On a half-line the usual Wilks set is uniformly valid for the mean and the SD. On a bounded window it still is
for the SD, but the mean needs the cutoff $4.23$ instead of $3.84$.

## Uniform Wilks sets on a half-line

Let $D(\mu)=2n\{\sup\ell_n-\sup_\sigma\ell_n(\mu,\cdot)\}$, where the first supremum includes the exponential edge. The Wilks set is
$\{\mu:D(\mu)\le c\}$, and it contains $-\infty$ when the edge likelihood is within $c$.

**Theorem 1.** For $A=[a,\infty)$ and $c=\chi^2_{1,1-\alpha}$,
$$\lim_{n\to\infty}\ \inf_{\mu\in\mathbb R,\ \sigma>0}P_{\mu,\sigma}\{D(\mu)\le c\}=1-\alpha,$$
and the same holds for $D(\sigma)$.

*Proof.* Take $a=0$. Scaling the data leaves $D$ unchanged, so coverage depends on $n$ and $\delta=\mu/\sigma$ only. Choose $\delta_n$ nearly
attaining the infimum and pass to a subsequence with $\delta_n\to\delta\in[-\infty,\infty]$.

- *$\delta>-\infty$.* Scale to $\sigma=1$ and center at $\mu$. The window is $[-\delta_n,\infty)$ and the truth is
  $(0,-1/2)$, at a fixed distance from the edge. The functions $\psi_n$ and their derivatives converge uniformly near the truth, to
  those of the normal law when $\delta=\infty$. The null hypothesis is a line in $\theta$ ($\theta_1=0$, or $\theta_2=-1/2$ for the SD). The
  [pointwise expansion](../asymptotics-coverage/truncation.md#fixed-truth-known-bounds-both-coefficients-free) holds along the sequence, so $D\Rightarrow\chi^2_1$.
- *$\delta=-\infty$.* Scale so that $\theta_1=-1$. The truth is $(-1,-1/(2\delta_n^2))$, which tends to the unit exponential. For the mean, the
  null is the line through the origin and the truth, with slope $1/(2\delta_n^2)\to0$. For the SD it is horizontal. Pass to a
  further subsequence with $\sqrt n/(2\delta_n^2\tau)\to d\in[0,\infty]$. Third derivatives of $\psi$ are bounded near $(-1,0)$ in $\bar\Theta$, so the
  expansion is uniform. In the limit the free fit is a projection on a half-plane whose edge is $d$ standard units away, and the null is
  the line through the truth parallel to that edge. Hence
  $$D\Rightarrow D_d=\begin{cases}Z^2,&Z\le d,\\2dZ-d^2,&Z>d,\end{cases}\qquad D_d\le Z^2.$$

Both limits are at most $\chi^2_1$ in distribution and have no atom at $c>0$, so the limiting coverage is at least $1-\alpha$. Any fixed $\delta$ attains it. $\square$

The exact 95 percent cutoff for $D_d$ rises from $2.71$ at $d=0$ to $3.84$ by $d=2$ ($2.75$, $3.31$ and $3.73$ at $d=0.5,1,1.5$).
Since $d$ cannot be estimated consistently, the constant $3.84$ is the simple uniform choice. At the edge its coverage is $97.5\%$.
Under the exponential law the set is unbounded below with about that probability. This agrees with Gleser and Hwang (1987):
no interval with uniform positive coverage for $\mu$ can always be bounded.

Simulated coverage for the mean, 20,000 samples each (standard error about $0.0015$):

| $n$ | $\delta=-100$ | $-20$ | $-8$ | $-4$ | $-2$ | $0$ | $2$ | $4$ | $8$ |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | .959 | .959 | .957 | .959 | .959 | .948 | .942 | .945 | .948 |
| 200 | .967 | .965 | .966 | .964 | .951 | .952 | .949 | .949 | .950 |
| 1000 | .971 | .971 | .971 | .955 | .952 | .951 | .951 | .950 | .951 |

## Where Wilks fails: the uniform corner

On a bounded window the null for the mean is the ray $\theta_1=-2\mu\theta_2$, $\theta_2<0$, which starts at the uniform law $\theta=0$. Every $\mu$ has
laws arbitrarily close to the uniform one, so the limit at the uniform law applies to sequences inside the model.

**Proposition 2.** At the uniform law let $g\sim N(0,I_2)$ be the error in the information metric, $H$ the half-plane and $R$ the ray for $\mu$.
Then $D(\mu)\Rightarrow\operatorname{dist}(g,R)^2-\operatorname{dist}(g,H)^2$. As $\mu\to\pm\infty$, $R$ tends to the edge of $H$ and
$$P(D>c)\to\tfrac12P(\chi^2_1>c)+\tfrac14P(\chi^2_2>c).$$

*Proof.* The pointwise expansion gives the first claim. For the second, take $R=\{(r,0):r\ge0\}$ and split by quadrant. For $g$ in $H$, $D=g_2^2$ if
$g_1>0$ and $|g|^2$ otherwise. For $g$ outside $H$, $D=0$ if $g_1>0$ and $g_1^2$ otherwise. Each quadrant has probability $1/4$. $\square$

At $c=3.84$ this is $0.0616$. Level $0.05$ there needs $c=4.23$. At $\mu=m$ the ray is perpendicular to the edge and $D\Rightarrow\chi^2_1$ exactly.

## Uniform Wilks sets on a bounded window

**Theorem 3.** Let $A=[a,b]$ be bounded and $c\ge2$. Then
$$\lim_{n\to\infty}\ \inf_{\mu,\sigma}P_{\mu,\sigma}\{D(\mu)\le c\}=1-\tfrac12P(\chi^2_1>c)-\tfrac14P(\chi^2_2>c),\qquad
\lim_{n\to\infty}\ \inf_{\mu,\sigma}P_{\mu,\sigma}\{D(\sigma)\le c\}=P(\chi^2_1\le c).$$

*Proof.* Take truths $\theta_n$ nearly attaining the infimum and pass to subsequences.

*Bounded $\theta_n\to\theta_0$.* All derivatives of $\psi$ are bounded near $\theta_0$, so the expansion is uniform. The null for $\mu$ is the ray from the origin through $\theta_n$, and the null for
$\sigma$ is the line through $\theta_n$ parallel to the edge.

- If $\theta_0$ is off the edge, both nulls are lines locally and $D\Rightarrow\chi^2_1$.
- If $\theta_0\ne0$ is on the edge, the ray turns parallel to the edge and $D\Rightarrow D_d$ as in Theorem 1, with $D_d\le\chi^2_1$ in distribution. The same holds for $\sigma$ at any edge point, including $\theta_0=0$.
- If $\theta_0=0$ and $\sqrt n\,\theta_n$ is bounded, the limit for $\mu$ is the corner experiment with some $(\varphi,t)$, and [Theorem A](faces.md) with one face applies.
- If $\theta_0=0$ and $\sqrt n\,|\theta_n|\to\infty$, the endpoint of the ray recedes. The limit is $D_d$ or $\chi^2_1$ according to whether the distance to the edge stays bounded.

*Unbounded $\theta_n$.* Along a subsequence $\theta_n/|\theta_n|\to u$ with $u_2\le0$. The function $u\cdot T$ has a unique maximizer $x_0$ on $[a,b]$, so the law concentrates at $x_0$.

- If $x_0$ is interior, $u_2<0$, $\sigma\to0$, and both ends are infinitely many SDs from $\mu$. After standardizing, $\psi_n$ and its derivatives converge to those of the normal law and $D\Rightarrow\chi^2_1$.
- If $x_0$ is an end, say $a$, put $\delta_n=(\mu_n-a)/\sigma_n\to\delta$ along a subsequence. Rescale about $a$ as in Theorem 1. The other end is at a distance tending to infinity
  on that scale: when $\delta>-\infty$ it follows from $\sigma_n\to0$. (If $u_2<0$ that is clear. If $u_2=0$ then $(\mu_n-a)/\sigma_n^2=\theta_1+2a\theta_2\to-\infty$ while $\delta_n$ is bounded below, which forces $\sigma_n\to0$.) When $\delta=-\infty$ the scale is $\sigma_n^2/|\mu_n-a|$, which tends to zero. Otherwise it stays bounded below on a subsequence,
  which forces $\sigma_n\to\infty$ and keeps $\theta_n$ bounded. So $\psi_n$ converges with its derivatives to the half-line version, on $\theta_2\le0$ near the truth. A ray for $\mu$ stays a ray under this rescaling, and the proof of Theorem 1 applies.

Write $\kappa(c)$ for the value in Proposition 2. Every limit has tail at most $\max\{\kappa(c),P(\chi^2_1>c)\}=\kappa(c)$ for $\mu$ and $P(\chi^2_1>c)$ for $\sigma$, with no atom at $c$. For attainment in the first claim take $|\mu_n|\to\infty$ and
$\sqrt n\,\theta_n\to0$ on the corresponding rays. Then $(\varphi,t)\to(0,0)$ and $P\to\kappa(c)$. For the second take any fixed truth. $\square$

**Cutoffs.** Solving $\kappa(c)=\alpha$ gives a uniformly valid and asymptotically exact Wilks set for the mean. At $\alpha=0.05$, $c=4.23$. If the best truncated exponential is within $c$, the set
is unbounded on that side. If the uniform law is within $c$, the set is all of $\mathbb R$, since every ray starts there.

## Open

Uniform statements with estimated bounds.
