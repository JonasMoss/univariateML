# Scale and knee width lost together

Part of [Uniform Wilks sets](README.md). [Simulation](check_knee.py). Written 2027-01-01. Not reviewed.

**Status.** Simulation, with a heuristic limit that agrees with full fits for one family. Nothing here is proved.

[Theorem 9](vanishing-index.md) needs a knee of known shape. In the transformed gamma, the Burr and the full ex-Gaussian a third parameter sets its width. When the index $a_0$ tends to zero, only the observations near the knee inform about the scale or the width, and there are $O_P(1)$ of them when $na_0\times\text{width}$ is bounded.

**Answer.** $5.99$ is no longer enough for the scale. The largest 95 percent quantiles we found, over a coarse grid of truths, are

| Family | Scale or location | Width |
|---|---:|---:|
| transformed gamma | 6.7 to 6.9 | 6.8 to 6.9 |
| Burr, first shape vanishing | 6.5 to 6.6 | 7.0 to 7.1 |
| ex-Gaussian | 6.5 to 6.6 | 6.9 to 7.0 |

The excess is modest: $5.99$ has size at most about $7.6$ percent for the scale and $8.7$ percent for the width. With $3.84$ the size reaches $22$ and $24$ percent. The constants depend on the family, so there is no universal number as in Theorem 9.

## The limit model

Write $Z=s+Y$ with $\log f=\log c_a-ay-r(cy)$, where $1/c$ is the width and $\log c_a=\log a+\kappa a/c+\dots$ Let $n\to\infty$ and $a_0\to0$ with $na_0/c_0\to\mu$. The index is still learned from all $n$ observations. In units of the true width the rest is a Poisson process with intensity $\mu e^{-r(u)}$ on the line, and
$$\ell(s,c)=\mu\Bigl(s+\frac\kappa c\Bigr)-\sum_ir\{c(u_i-s)\}.$$

| Family | $r(y)$ | $\kappa$ |
|---|---|---:|
| transformed gamma, $Z=-\log X$ | $e^{-y}$ | Euler's $\gamma$ |
| Burr, $Z=\log X$ | $\log(1+e^{-y})$ | 0 |
| ex-Gaussian, $Z=X$ | $-\log\Phi(y)$ | 0 |

The law depends on $\mu$ only. For the transformed gamma $\mu=nk_0$, with $k_0$ the first shape. The fit may choose $c=\infty$, a sharp wall at the smallest point, which is the Pareto fit.

For the transformed gamma $s$ maximizes out: $\sup_s\ell=\mu\{\kappa-1-\log(cS/\mu)\}/c$ with $S=\sum e^{-cu_i}$.

## Simulation

Size in percent of $3.84$ and $5.99$, and the 95 percent quantile of $D$. 6000 samples per cell, 1600 for $\mu\ge24$. The standard error is about $.3$ for a size of 5 percent and $.1$ for a quantile.

| Family | $\mu$ | Scale: 3.84 | 5.99 | quantile | Width: 3.84 | 5.99 | quantile |
|---|---:|---:|---:|---:|---:|---:|---:|
| transformed gamma | .1 | 10.7 | 2.9 | 4.99 | .2 | .0 | .67 |
| | 1 | 17.9 | 4.9 | 5.93 | .4 | .0 | 3.07 |
| | 2 | 21.6 | 6.7 | 6.43 | 13.1 | .3 | 4.52 |
| | 4 | 20.2 | 7.4 | 6.74 | 21.9 | 5.2 | 6.05 |
| | 6 | 17.1 | 6.8 | 6.70 | 19.9 | 6.9 | 6.50 |
| | 8 | 14.8 | 6.1 | 6.41 | 17.4 | 7.4 | 6.86 |
| | 12 | 9.8 | 3.9 | 5.30 | 11.8 | 5.4 | 6.17 |
| | 48 | 5.2 | 1.5 | 3.90 | 5.0 | 1.3 | 3.83 |
| Burr | .1 | 16.0 | 5.4 | 6.12 | .2 | .1 | .78 |
| | 2 | 19.9 | 6.9 | 6.56 | 24.4 | 3.0 | 5.61 |
| | 4 | 14.5 | 5.2 | 6.11 | 19.7 | 8.3 | 7.09 |
| | 8 | 8.8 | 3.5 | 5.04 | 9.3 | 4.0 | 5.32 |
| | 48 | 5.2 | 1.4 | 3.87 | 4.2 | 1.3 | 3.57 |
| ex-Gaussian | .1 | 14.8 | 5.6 | 6.16 | .2 | .0 | .46 |
| | 2 | 20.3 | 6.7 | 6.55 | 11.9 | .4 | 4.31 |
| | 4 | 17.9 | 6.0 | 6.35 | 24.0 | 4.9 | 5.97 |
| | 8 | 13.5 | 5.3 | 6.10 | 18.1 | 8.0 | 7.01 |
| | 48 | 5.2 | 1.6 | 3.87 | 5.1 | 1.4 | 3.87 |

**Full fits.** All three parameters of the transformed gamma, maximized globally over the power, 8000 samples per cell. This code shares only the peak interpolation with the limit simulation.

| $n$ | $nk_0$ | Scale: 3.84 | 5.99 | quantile | Width: 3.84 | 5.99 | quantile |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1 | 19.4 | 5.6 | 6.16 | 1.3 | .3 | 3.17 |
| 50 | 4 | 20.1 | 7.5 | 6.76 | 21.6 | 4.3 | 5.82 |
| 300 | .1 | 10.7 | 2.8 | 5.07 | .4 | .1 | .68 |
| 300 | 1 | 18.2 | 4.6 | 5.86 | 1.0 | .2 | 3.12 |
| 300 | 4 | 19.8 | 7.6 | 6.86 | 21.4 | 5.0 | 5.97 |
| 300 | 8 | 14.7 | 5.9 | 6.37 | 17.4 | 7.5 | 6.91 |

## What it shows

- **The worst case moves.** With a known width it is the corner $\mu\to0$. Here it is at $\mu$ between 2 and 8, a handful of observations at the knee.
- **The corner need not give $\chi^2_2$.** For the transformed gamma the quantile there is about $4.9$, probably because the null fit can also change its width and $\kappa>0$ rewards that.
- **Large $\mu$ is regular.** The quantiles return to $3.84$.

## Open

- Prove the limit. The steps of Theorem 9 for the index carry over, but $\ell$ is not jointly concave in $(s,c)$, so localization needs a new argument, in particular for $c\to0$ and $c\to\infty$.
- A proved finite bound valid for all knee shapes. The joint statistic for $(s,c)$ is an upper bound for both, and its law also depends on $\mu$ only.
- An adaptive cutoff from the estimated $\mu$. The width is not estimated consistently when $\mu$ is bounded, so the [gamma construction](gamma.md#a-cutoff-that-adapts) does not carry over.
- GB2 with its second shape free: a fourth parameter changes the shape of the knee as well.
- Combinations such as the mean.
