# What standard fitters report near a face or a collapse

This study supports section 4 of the [paper plan](../../roadmap/2026-11-02-ml-difficulties-paper.md)
([#175](https://github.com/JonasMoss/univariateML/issues/175)). It asks what
`fitdistrplus::fitdist`, `MASS::fitdistr` and `scipy.stats.<dist>.fit` return
when the maximum likelihood estimate (MLE) does not exist or nearly fails to exist.

On ordinary samples all three are reliable: 259 of 260 control fits are right.
On samples without an MLE, no tool said so in any of 323 fits. SciPy returned
ordinary-looking numbers without a warning in 84 of 93 such fits. The two R
functions more often stopped with a generic error, and they gave the same
errors on many samples whose MLE exists.

## Running it

    dev/research/software-comparison/run.sh [library containing univariateML]

The run takes about 20 seconds on one core, uses a fixed seed, rewrites the CSV
files and prints every table below. The optional argument adds the check of this
repository's own fits. The R packages `MASS`, `fitdistrplus` and `actuar` and
the Python packages `numpy`, `scipy` and `mpmath` must be installed.

| file | content |
|---|---|
| [results.csv](results.csv) | one row per sample and tool: truth, estimate, deficiency, category, cause, signal |
| `scipy-default.csv` | SciPy's returns when it also estimates `loc`. Written by the run, not committed |
| `univariateML-check.csv` | this repository's fits against the same reference. Written by the run, not committed |
| [settings.py](settings.py) | seed and thresholds |
| [samples.py](samples.py), [truth.py](truth.py), [classify.py](classify.py) | samples, reference answers, classification |
| [fit_r.R](fit_r.R), [fit_scipy.py](fit_scipy.py), [fit_univariateML.R](fit_univariateML.R) | the fits |

Versions: R 4.3.3, MASS 7.3.60.0.1, fitdistrplus 1.1.11, actuar 3.3.4,
Python 3.13.18, SciPy 1.18.1, NumPy 2.5.3, mpmath 1.3.0.

## Design

There are 341 samples from nine families: 90 controls, 136 delicate samples
whose MLE exists and 115 samples without an MLE.

| family | exact criterion for a finite MLE | samples beyond the 10 controls |
|---|---|---|
| gamma, Weibull, lognormal, logistic, beta | the observations are not all equal | near-constant data with relative spread $10^{-2}$, $10^{-4}$, $10^{-6}$, $10^{-8}$ (5 each, $n=20$); 3 constant samples |
| Cauchy | every value has multiplicity below $n/2$, or there are two equally frequent values | an atom at 5 of 11, 5 of 10 and 6 of 11 observations (10 each); 1 balanced pair; 3 constant |
| Student $t$ with location and scale, $\nu\ge1$ | no majority atom, and a finite candidate reaches the normal height | normal data, uniform data, a 6 of 11 atom, two-cluster data (10 each); 3 constant |
| negative binomial | $S^2>\bar x$, with divisor $n$ (for $\bar x>0$) | Poisson and binomial data (10 each); 3 with $S^2=\bar x$; 3 constant |
| Lomax | the profile likelihood reaches the best exponential | exponential and gamma data (10 each); 6 triples $(a,500,1910)$; 4 pairs $(1,b)$; 3 constant |

The criteria come from the [family dossiers](../../../univariateML-cpp/include/cppunivariate/distributions/)
and the [existence atlas](../existence-atlas/). For Student $t$ the study follows
the dossier in requiring $\nu\ge1$. With $\nu>0$ unrestricted the likelihood is
unbounded for every sample, so no returned value could be right.
The generalized Pareto family is left out because its likelihood is also
unbounded for every sample unless the shape is restricted, and the three tools
do not share a restriction.

**Reference answers.** `truth.py` computes each maximizer with 60-digit
arithmetic, independently of this repository's C++ code. For the families with
a concave or monotone problem this is the unique root. For Lomax and Student
$t$ it locates every peak of the profile on a dense grid and refines each one.
The grid step is numerical evidence, not a proof that no narrow peak was missed.
No tool returned a higher likelihood than the reference on any sample. The run
stops if one does, except for Student $t$ returns with $\nu<1$.

**How the tools were called.**

- *fitdistrplus* uses `fitdist(x, name)` with its own starting values. Lomax is
  `"pareto"` from `actuar`, which `fitdist` has starting values for. Student $t$
  uses the d/p/q convention, with the start of `MASS` (median, half the
  interquartile range, 10 degrees of freedom).
- *MASS* uses `fitdistr(x, name)` with its own starting values. The function
  demands a start for beta and for a user density. Both get moment estimates.
  For Lomax the moment estimate exists only when $S^2>\bar x^2$. Otherwise the start
  has shape 10 and the sample mean.
- *SciPy* uses `fit(x)`, with `floc=0` for the positive families and `floc=0,
  fscale=1` for beta, so that the model matches. It has no `fit` method for
  the negative binomial, so SciPy has 305 fits against 341 for the R tools. The
  separate function `scipy.stats.fit` needs user bounds and was not used.
- No bounds, scaling or alternative optimizers were supplied.

**Categories.** Write $\Delta=\ell(\hat\theta)-\ell(\theta_{\text{returned}})$ for the
deficiency, evaluated with 60 digits.

- *Correct*: the MLE exists and $\Delta\le0.005$, or the MLE does not exist and
  an error message says so.
- *Silently wrong*: any other return without a visible warning or a nonzero
  convergence code.
- *Flagged*: any other return with such a signal, whatever its text.
- *Error*: no return, and no statement that the estimate does not exist.

Near a regular maximum $\Delta\approx d^2/2$, where $d$ is the distance to the MLE
in standard errors. The threshold $0.005$ therefore means one tenth of a
standard error. It does not depend on the parametrization. A wrong return has one of three
causes: *no MLE exists*, *non-global mode* (within $0.005$ of the likelihood of a
lower peak or of the limit model, with coefficients within 10% for a peak), or *inaccurate*.

The thresholds were set before any output was seen. Two rules were corrected afterwards:

- `fitdistrplus` raises "NaNs produced" during every fit and switches its display
  off. The first version counted these hidden warnings as flags. Only
  warnings a user would see count now, which moves 27 fits from flagged to silently wrong.
- Three SciPy Weibull returns on constant data carry a generic warning about
  precision loss for "nearly identical" data. The first version read this as a
  statement that no MLE exists. They are now flagged.

## Results

| samples | tool | fits | correct | silently wrong | flagged | error |
|---|---|---:|---:|---:|---:|---:|
| control | fitdistrplus | 90 | 90 | 0 | 0 | 0 |
| | MASS | 90 | 89 | 1 | 0 | 0 |
| | SciPy | 80 | 80 | 0 | 0 | 0 |
| MLE exists, delicate | fitdistrplus | 136 | 81 | 10 | 3 | 42 |
| | MASS | 136 | 62 | 24 | 9 | 41 |
| | SciPy | 132 | 108 | 15 | 0 | 9 |
| no MLE | fitdistrplus | 115 | 0 | 17 | 24 | 74 |
| | MASS | 115 | 0 | 30 | 4 | 81 |
| | SciPy | 93 | 0 | 84 | 3 | 6 |

The SciPy rows lack the negative binomial. On the eight families that all three
tools fit, 93 samples have no MLE. The silent returns there number 12 for
fitdistrplus, 8 for MASS and 84 for SciPy.

The next table gives the counts by family without the controls. Each cell lists
correct / silently wrong / flagged / error.

| family | fitdistrplus | MASS | SciPy |
|---|---|---|---|
| gamma | 20 / 0 / 0 / 3 | 0 / 9 / 6 / 8 | 15 / 0 / 0 / 8 |
| Weibull | 10 / 0 / 0 / 13 | 4 / 1 / 0 / 18 | 12 / 8 / 3 / 0 |
| lognormal | 5 / 0 / 0 / 18 | 20 / 3 / 0 / 0 | 20 / 3 / 0 / 0 |
| logistic | 5 / 0 / 0 / 18 | 4 / 0 / 1 / 18 | 15 / 8 / 0 / 0 |
| beta | 20 / 0 / 0 / 3 | 14 / 0 / 0 / 9 | 16 / 0 / 0 / 7 |
| Cauchy | 11 / 0 / 0 / 23 | 11 / 0 / 1 / 22 | 11 / 23 / 0 / 0 |
| Student $t$ | 2 / 20 / 9 / 12 | 2 / 11 / 3 / 27 | 12 / 31 / 0 / 0 |
| negative binomial | 4 / 5 / 17 / 0 | 3 / 23 / 0 / 0 | not available |
| Lomax | 4 / 2 / 1 / 26 | 4 / 7 / 2 / 20 | 7 / 26 / 0 / 0 |

Causes of the silently wrong returns:

| tool | no MLE exists | non-global mode | inaccurate |
|---|---:|---:|---:|
| fitdistrplus | 17 | 10 | 0 |
| MASS | 30 | 2 | 23 |
| SciPy | 84 | 2 | 13 |

### Four cases

**An escape to a limit model looks like a fit.** Sample `t-24` has 100 normal
observations and its Student $t$ likelihood increases to the normal limit.
SciPy returns $\nu=8.9\times10^{11}$ and fitdistrplus returns
$\nu=2.2\times10^{6}$, both without a warning. MASS reports "optimization failed".
All of SciPy's 18 silent returns at the normal limit, and 23 of its 24 at the exponential
limit, have a likelihood within $0.005$ of the supremum. The fitted density
is then good, but the shape coefficient records only where the optimizer stopped.

**A collapse looks like a fit.** Sample `t-14` has six zeros among eleven
observations, and its likelihood is unbounded. SciPy returns $\nu=0.417$ and scale
$1.2\times10^{-18}$ without a warning. Both R functions stop with an error.

**An existing MLE is missed.** Sample `weibull-26` has 20 observations with relative
spread $10^{-8}$. Its MLE has shape $1.095\times10^{8}$. SciPy returns
shape $5.6\times10^{5}$, a deficiency of 97 log-likelihood units, without a warning. Both R
functions report an error, as they also do for constant data, where no MLE exists.

**A non-global answer.** In the ten two-cluster samples the normal
limit is a local supremum, while the MLE has $\nu$ between 1.28 and 1.43. In `t-44`
the MLE has $\nu=1.34$. SciPy finds it. Fitdistrplus goes to the normal limit
($\nu=1.2\times10^{5}$, $\Delta=0.179$) and MASS stops on the way there
($\nu=48$, $\Delta=0.193$). Neither warns. For the Lomax triple $(7,500,1910)$ the
error is SciPy's: it returns shape 0.40, while the maximum has shape 17.4.
The likelihoods differ by only $0.026$.

### Reading an error or a warning

An error does not tell the two situations apart. Fitdistrplus gives an error on 74 samples
without an MLE and on 42 delicate samples with one. MASS gives 81 and 41.
In MASS a warning says little either: "NaNs produced" accompanies
59 of its 151 correct fits and 13 of its 68 wrong returns.

A missing standard error is a better hint in fitdistrplus. It occurs in 40 of 54 wrong returns,
in 27 of 81 correct delicate fits and in no control fit. It accompanies 13 of the 27 silently
wrong returns. The study does not count it as a flag because the function raises no signal
in those 13 cases.

For the negative binomial, MASS starts at size 100 when the sample variance does not exceed the
mean, and often stops early. Sample `nbinom-15` has binomial counts and a Poisson
limit. MASS returns size 287 with a finite standard error, $0.18$ log-likelihood units below the limit.

### SciPy with its default free location

By default SciPy also estimates `loc`, and `scale` for beta. For gamma, Weibull,
lognormal, beta and Lomax this model has no MLE for any sample, because the
likelihood is unbounded as the location approaches the smallest observation. SciPy
returned estimates without a warning in 156 of 175 such fits, with a warning in 16, and stopped with an
error in 3. An explicit point on the escaping path had a higher likelihood than each of
the 172 returns. This holds for the controls too. These fits are not part of the
counts above. The practical reading is that `floc=0` is needed when the model has no location.

### Sensitivity

The counts are correct / silently wrong over all samples.

| criterion | fitdistrplus | MASS | SciPy |
|---|---:|---:|---:|
| $\Delta\le10^{-6}$ | 146 / 51 | 126 / 67 | 178 / 109 |
| $\Delta\le10^{-4}$ | 170 / 28 | 142 / 59 | 188 / 99 |
| $\Delta\le10^{-3}$ | 171 / 27 | 147 / 56 | 188 / 99 |
| $\Delta\le0.005$ (used) | 171 / 27 | 151 / 55 | 188 / 99 |
| $\Delta\le0.05$ | 171 / 27 | 171 / 42 | 193 / 94 |
| $\Delta\le0.5$ | 184 / 17 | 184 / 30 | 195 / 92 |
| coefficients within $10^{-3}$ | 161 / 36 | 129 / 67 | 181 / 106 |
| coefficients within $10^{-2}$ | 168 / 29 | 141 / 61 | 188 / 99 |
| coefficients within $10^{-1}$ | 169 / 28 | 165 / 48 | 192 / 95 |

The silent returns without an MLE (17, 30 and 84) do not depend on the threshold.
The count for MASS where the MLE exists does. On near-constant gamma data it returns a shape 5% too
small with $\Delta$ between $0.012$ and $0.015$, just above the threshold. This accounts for 9 of its 25 silent
errors on samples with an MLE, and a reader may consider them harmless. The one wrong control fit
(`t-07`, $\nu=21.4$ against $36.0$) has $\Delta=0.024$.

### This repository's fits

`mlgamma`, `mlweibull`, `mllnorm`, `mllogis`, `mlbeta`, `mlcauchy`, `mllst`, `mlnbinom` and
`mllomax` agree with the reference on existence for 340 of 341 samples. All 225 returned estimates match it. Their
deficiency is at most $5\times10^{-15}$ and their coefficient error at most $2\times10^{-8}$. The largest
errors are in logistic fits with scale near $10^{-9}$, where the location is correct to
the last bit of a double. All 115 samples without an MLE give an explicit message.

The exception is `lomax-38`, the triple $(8,500,1910)$. The MLE has shape 121.7 and beats the exponential
limit by $1.2\times10^{-6}$. When the study was run, the fitter reported that its comparisons were unresolved.
That was a reported failure and not a wrong answer. It has since been fixed and the fitter returns the MLE
([issue 178](https://github.com/JonasMoss/univariateML/issues/178)).

This is a consistency check and not a competition entry. The samples were chosen around the
failures this library was designed to handle.

## Limits of the study

- The samples were picked to be difficult. The counts describe this collection and
  are not failure rates in practice. Changing the number of samples per group
  changes every total, so the comparisons within a group are the ones to cite.
- Many samples in a group fail for the same reason. Ten silent returns at one
  atom configuration are one finding, not ten.
- The study tests defaults. Bounds, a rescaled sample, `parscale` or another
  optimizer could remove some errors, and the documentation of both R functions
  suggests such changes. No setting makes an estimate exist.
- "Silently wrong" is strict when the supremum is a finite limit. A user who needs only the
  fitted density may be well served by a Student $t$ with $\nu=10^{11}$.
- "Flagged" is generous. It counts any visible warning, even one unrelated to existence.
- Some configurations, such as exactly constant data, are rare in raw measurements. Ties
  and near-constant data do arise from rounding, and $S^2\le\bar x$ is common in count data.
- One version of each package was tested. The Student $t$ results depend on the restriction $\nu\ge1$.
- The study says nothing about which tool is best. SciPy finds more of the delicate
  maxima than the R functions, and is also the least likely to signal that there is none.
