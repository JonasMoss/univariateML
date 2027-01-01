# Vanishing information: rare counts and tiny shapes

Part of [Uniform Wilks sets](README.md). Checks: [counts](check_counts.py), [gamma](check_gamma.py).

The other chapters assume a Gaussian limit. That fails when the total information about the interest parameter stays bounded as $n$ grows. The argument here is short and has not been reviewed.

## One-parameter exponential families: 7.38 always works

**Proposition.** In a full one-parameter exponential family, with its limit laws added, the Wilks set for the parameter with cutoff $c$ has size at most $2e^{-c/2}$ at every $n$. So $c=2\log40=7.38$ gives at least 95 percent coverage for every $n$ and every parameter value.

*Proof.* Let $\mu$ be the true mean. For $\bar x\ge\mu$, $D/2=n\,\mathrm{KL}(\bar x,\mu)$ is the Chernoff exponent at $\bar x$ and increases with $\bar x$. So $P(D>c,\bar x>\mu)\le e^{-c/2}$. The other side is the same. $\square$

The constant cannot be lowered for all such families: for $n=1$, take masses $.025,.95,.025$ on $-1,0,1$.

**With an atom at an end,** as for counts at zero, $c<5.99=-2\log.05$ always fails. If the whole sample sits at the end atom, which has probability $q$, then $D=-2\log q$. Choose the parameter so that $q$ is slightly above $.05$.

So for the Poisson, geometric and similar means the smallest valid cutoff at each $n$ lies between $5.99$ and $7.38$. For the Poisson it is $6.19$ at every $n$.

## Gamma: the scale and the mean need at least 5.99

Let the shape $a\to0$ with $na\to\lambda$. The information about the log scale is $na$, which stays bounded although $n\to\infty$. The shape is estimated with relative error $n^{-1/2}$, so in the limit it is known, and the sum of the observations is gamma with shape $\lambda$. Hence,
for the scale and also for the mean,
$$D_\lambda=2\lambda(r-1-\log r),\qquad \lambda r\sim\Gamma(\lambda).$$
For small $\lambda$ a $\Gamma(\lambda)$ variable behaves like $U^{1/\lambda}$ with $U$ uniform, so $D_\lambda\to-2\log U\sim\chi^2_2$. Therefore $c^*\ge5.99$, and the worst size of $3.84$ is at least $e^{-1.92}=14.7\%$. There is no atom and no face.

Full two-parameter fits, 20,000 samples each (standard error at most $.0024$):

| $n$ | $n\cdot$shape | scale | mean | shape |
|---:|---:|---:|---:|---:|
| 200 | .05 | .125 | .125 | .050 |
| 200 | .5 | .081 | .081 | .052 |
| 200 | 2 | .056 | .056 | .051 |
| 200 | 10 | .053 | .053 | .050 |

The shape itself is fine. We conjecture $c^*=5.99$ for the scale and mean. The missing step is $P(D_\lambda>c)\le e^{-c/2}$ for all $\lambda$, and a limit theorem that is uniform in the shape.

**How much it matters.** The failure needs $n\cdot$shape of order one, which is rare in real data. Small Poisson totals are common.

The Lomax scale has the same problem as its index tends to zero (a scouting simulation gave size 14.5 percent at $n=200$; its script is not kept). We expect it in every family with a power tail, or a power at zero, whose index may vanish.

## Negative binomial mean with free size

The Poisson failure disappears. If all counts are zero, every mean is fitted perfectly as the size tends to zero, so $D=0$ and nothing is rejected. What remains is the gamma corner, with a tiny size and a large mean, so we expect $c^*=5.99$ rather than $6.19$.
