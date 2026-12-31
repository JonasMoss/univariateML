# Results and package support by hold set

**105 families · 776 base regimes.** 523 have [board grades](BOARD.md), 175 have [written reviews](research/existence-atlas/supplement.csv) and 78 have no entry in either inventory. The last group includes 45 with free parameters and 33 fully held. The [law-closure results](research/law-closure/extra.csv) for additional hold sets address a separate question.

| Declared package support | Hold sets |
|---|---:|
| implemented | 626 |
| evaluation | 105 |
| no-mle | 38 |
| not-implemented | 7 |

## Reading a row

- **Mathematics.** Read the [atlas](research/existence-atlas/atlas.csv) for exact conditions and the [uniqueness audit](research/evaluations/2026-12-21-uniqueness-audit/regimes.csv) for the verdict given attainment. “iff” means necessary and sufficient. “a.e.” means almost everywhere under the stated sample conditions. An exact criterion can allow several maximizers.
- **Grade.** Stars apply to [uniqueness](COMPLETION.md#lean-and-board-grades). A count tie can have three stars with a separately checked witness. “Written” reports the supplement without assigning a Lean grade. “Ungraded” means neither inventory lists this hold set. Only “open” identifies an open question.
- **Package.** These are [declarations](validation/capabilities.csv) for base models. A “no-mle” declaration concerns every admissible sample in the regime. “not-implemented” makes no claim about existence. Evaluation holds every parameter fixed. Probability only means the family has no fitter. See the dossier for domains, held values, exceptions and defaults. Check [modifiers](research/existence-atlas/modifier-overview.md) separately.
- **Certification.** The dossier rates the family method across its supported fits. Read the [outcome of each call](COMPLETION.md#what-a-call-can-claim) for its guarantee. This table records no numerical test verdicts.

Regenerate with `just regimes`, export with `just regimes --csv` and check the sources and generated pages with `just board --check`.

## Families

- **B** [bbinom](#bbinom) · [beta](#beta) · [betapr](#betapr) · [bhatt](#bhatt) · [binom](#binom) · [bnbinom](#bnbinom) · [burr](#burr)
- **C** [cauchy](#cauchy) · [cmb](#cmb) · [cmp](#cmp)
- **D** [dblpareto](#dblpareto) · [dgamma](#dgamma) · [dlaplace](#dlaplace) · [dnorm](#dnorm) · [dunif](#dunif) · [dweibull](#dweibull)
- **E** [emg](#emg) · [exp](#exp) · [expweibull](#expweibull)
- **F** [fatigue](#fatigue) · [ferguson](#ferguson) · [fkml](#fkml) · [foldnorm](#foldnorm) · [fpareto](#fpareto) · [frechet](#frechet)
- **G** [gamma](#gamma) · [gandh](#gandh) · [gb2](#gb2) · [ged](#ged) · [genbeta](#genbeta) · [gengamma](#gengamma) · [geom](#geom) · [gev](#gev) · [gh](#gh) · [gig](#gig) · [gk](#gk) · [gompertz](#gompertz) · [gpd](#gpd) · [gumbel](#gumbel)
- **H** [hcauchy](#hcauchy) · [hnorm](#hnorm) · [ht](#ht) · [huber](#huber) · [hyper](#hyper) · [hyperbolic](#hyperbolic)
- **I** [invburr](#invburr) · [invexp](#invexp) · [invgamma](#invgamma) · [invgauss](#invgauss) · [invparalogis](#invparalogis) · [invpareto](#invpareto) · [invtrgamma](#invtrgamma) · [invweibull](#invweibull)
- **K** [kumar](#kumar)
- **L** [laplace](#laplace) · [lgamma](#lgamma) · [lgser](#lgser) · [llogis](#llogis) · [lnorm](#lnorm) · [logis](#logis) · [logitnorm](#logitnorm) · [lomax](#lomax) · [lst](#lst)
- **N** [naka](#naka) · [nbinom](#nbinom) · [nhyper](#nhyper) · [nig](#nig) · [norm](#norm) · [nsbeta](#nsbeta)
- **P** [paralogis](#paralogis) · [pareto](#pareto) · [pareto2](#pareto2) · [pareto3](#pareto3) · [pareto4](#pareto4) · [pearson4](#pearson4) · [pgw](#pgw) · [pig](#pig) · [poilog](#poilog) · [pois](#pois) · [powbend](#powbend) · [power](#power)
- **Q** [qgauss](#qgauss)
- **R** [rayleigh](#rayleigh)
- **S** [sas](#sas) · [sged](#sged) · [sgomp](#sgomp) · [sichel](#sichel) · [sinexp](#sinexp) · [skellam](#skellam) · [slash](#slash) · [sn](#sn) · [snorm](#snorm) · [ssqnorm](#ssqnorm) · [sstd](#sstd) · [st](#st) · [std](#std)
- **T** [tlambda](#tlambda) · [trgamma](#trgamma) · [triang](#triang)
- **U** [unif](#unif)
- **V** [vg](#vg)
- **W** [weibull](#weibull)
- **Y** [yulesimon](#yulesimon)
- **Z** [zeta](#zeta) · [zipfmand](#zipfmand)

### bbinom

[Beta-binomial](../univariateML-cpp/include/cppunivariate/distributions/bbinom/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+size | iff (Lean) | exact (Lean) | open | ★☆☆ | implemented · All observations must be zero. |
| alpha | beta+size | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-13-bbinom-tails.md) | ★★★ | implemented |
| beta | alpha+size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| size | alpha+beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta | size | — | — | — | ungraded | implemented |
| alpha+size | beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| beta+size | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta+size | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

bbinom/mle.hpp and acceptance.hpp: Certified fixed-size finite fits require a negative-curvature region, score-based enclosures transported to every free public shape, and strict tangent/chord exclusion outside that region. Binomial-limit stops use a signed uniform near-face bound; size-two saturated fits are algebraic. Certificates are conditional on computed comparisons with practical floating-point margins. Unclosed finite or face comparisons, coefficient inclusion and certificate work limits return the successful finite search result uncertified; a failed local solve without a candidate stops. Free-size fits with a held shape use signed tail and interval comparisons; the unrestricted free-size fit is supported for all-zero samples. See Details, Fixed-size coefficient acceptance.

</details>

### beta

[Beta](../univariateML-cpp/include/cppunivariate/distributions/beta/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | — | — | — | — | ungraded | evaluation |

### betapr

[Beta prime](../univariateML-cpp/include/cppunivariate/distributions/betapr/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | scale+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape2 | scale+shape1 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Fixed-scale fits use beta concavity; unit held shapes use Lomax and inverse Pareto. Conditional and joint covers compare finite roots with gamma/inverse-gamma faces. Unclosed covers or coefficient inclusions retain an unrefuted finite log-coordinate search with certified=false.

</details>

### bhatt

[Bhattacharjee](../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| a | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | a+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | a+mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | a | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

bhatt/README.md, Details: positive held a uses concavity; held a=0 and direct held-sigma normal domination use normal certificates. Free-a finite and uniform winners are certified only when the global width comparison closes, with coefficient enclosures for finite fits. All-free normal choices and other successful inconclusive searches remain per-fit certified=0.

</details>

### binom

[Binomial](../univariateML-cpp/include/cppunivariate/distributions/binom/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | prob+size | iff (Lean) | exact (Lean) | open | ★☆☆ | implemented |
| prob | size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| size | prob | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| prob+size | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

binom/README.md, Details; binom/mle.hpp. The joint fit certifies the integer maximum with Taylor models of the profile increment, or else with a Poisson tail bound and finite interval comparisons. Held-probability comparisons certify a pair or a strict winner when resolved. An unresolved comparison leaves a successful search candidate uncertified.

</details>

### bnbinom

[Beta negative binomial](../univariateML-cpp/include/cppunivariate/distributions/bnbinom/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+size | iff (Lean) | exact (Lean) | open | ★☆☆ | implemented |
| alpha | beta+size | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-11-27-uniq-discrete-math-report.md) | ★★★ | implemented |
| beta | alpha+size | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-11-27-uniq-discrete-math-report.md) | ★★★ | implemented |
| size | alpha+beta | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-11-27-uniq-discrete-math-report.md) | ★★★ | implemented |
| alpha+beta | size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+size | beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| beta+size | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta+size | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

bnbinom/README.md, Scalar certificates and Finite all-free certificate; bnbinom/mle.hpp: Every scalar and pair subset retains its global certificate or structured stop. All-free finite results are certified when the compact superlevel and full stationary cover close to coefficient accuracy; a uniform inner size/beta enclosure over alpha intervals is retained when its certificate closes. Supporting-polynomial, equal-frequency compound-Poisson, and signed NB/Poisson face decisions with completed stationary covers are proved. Other all-free finite and NB/Poisson face results retain the legacy score-checked search and likelihood comparison, explicitly uncertified. All-zero point-mass decisions are proved; all-held evaluation is excluded from fitting certification.

</details>

### burr

[Burr](../univariateML-cpp/include/cppunivariate/distributions/burr/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Joint and held-scale fits attempt Burr root and global likelihood enclosures. Held power uses Lomax; other shape holds use monotone scores or closed forms. Unclosed joint, held-scale or Lomax comparisons retain a converged, unrefuted finite search with its per-fit flag.

</details>

### cauchy

[Cauchy](../univariateML-cpp/include/cppunivariate/distributions/cauchy/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | location+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | location | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location+scale | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### cmb

[Conway--Maxwell--binomial](../univariateML-cpp/include/cppunivariate/distributions/cmb/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | nu+prob+size | iff (Lean) | exact (Lean) | open | ★☆☆ | implemented |
| nu | prob+size | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-11-27-uniq-discrete-math-report.md) | ★★★ | implemented |
| prob | nu+size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| size | nu+prob | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu+prob | size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu+size | prob | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| prob+size | nu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu+prob+size | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### cmp

[Conway--Maxwell--Poisson](../univariateML-cpp/include/cppunivariate/distributions/cmp/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | lambda+nu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda | nu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu | lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+nu | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### dblpareto

[Double Pareto](../univariateML-cpp/include/cppunivariate/distributions/dblpareto/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | left_rate+right_rate+scale | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#double-pareto) | ★★★ | implemented |
| left_rate | right_rate+scale | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#double-pareto) | ★★★ | implemented |
| right_rate | left_rate+scale | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#double-pareto) | ★★★ | implemented |
| scale | left_rate+right_rate | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| left_rate+right_rate | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| left_rate+scale | right_rate | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| right_rate+scale | left_rate | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| left_rate+right_rate+scale | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### dgamma

[Discretized gamma](../univariateML-cpp/include/cppunivariate/distributions/dgamma/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | rate+shape | iff (Lean) | exact (Lean) | exact criterion | ★★☆ | implemented |
| rate | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | rate | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| rate+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Free fits enclose the unique profile root by score signs. Unresolved signs leave a checked multistart estimate uncertified.

</details>

### dlaplace

[Discrete Laplace](../univariateML-cpp/include/cppunivariate/distributions/dlaplace/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | location+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | location | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location+scale | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### dnorm

[Discretized normal](../univariateML-cpp/include/cppunivariate/distributions/dnorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### dunif

[Discrete uniform](../univariateML-cpp/include/cppunivariate/distributions/dunif/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | max+min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min | max | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### dweibull

[Discrete Weibull](../univariateML-cpp/include/cppunivariate/distributions/dweibull/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### emg

[Exponentially Modified Gaussian](../univariateML-cpp/include/cppunivariate/distributions/emg/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | lambda+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda | mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu | lambda+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | lambda+mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+mu | sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### exp

[Exponential](../univariateML-cpp/include/cppunivariate/distributions/exp/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | rate | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| rate | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### expweibull

[Exponentiated Weibull](../univariateML-cpp/include/cppunivariate/distributions/expweibull/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | exponent+scale+shape | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| exponent | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | exponent+shape | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape | exponent+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| exponent+scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| exponent+shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | exponent | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| exponent+scale+shape | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Held-exponent fits and single-free fits have uniqueness certificates; other locally checked fits are uncertified. Held-scale power envelopes and constant-data concentration have proved stops.

</details>

### fatigue

[Birnbaum-Saunders](../univariateML-cpp/include/cppunivariate/distributions/fatigue/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| alpha | beta+mu | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-shape-math-report.md#fatigue-held-alpha) | ★★★ | not-implemented |
| beta | alpha+mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | not-implemented |
| mu | alpha+beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | not-implemented |
| alpha+mu | beta | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-shape-math-report.md#fatigue-held-alphamu) | ★★★ | implemented |
| beta+mu | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta+mu | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The free shape and scale fit uses a single signed bracket. A held shape uses rational-score inclusion and comparison of its local maxima. Held scale gives an analytic shape fit. Concentrated and unresolved joint comparisons can return an uncertified estimate.

</details>

### ferguson

[Ferguson](../univariateML-cpp/include/cppunivariate/distributions/ferguson/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-29-ferguson-uniqueness.md) · [Review 2](research/evaluations/2026-12-29-teaching.md) · [Review 3](research/evaluations/2026-12-29-geometry-checks.md) · [Review 4](research/evaluations/2026-12-29-ferguson-endpoint.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | theta | always | none | almost everywhere for each n | written | implemented |
| theta | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The fitter checks narrow data spikes and both endpoints and bounds scores on the remaining intervals. General numerical searches leave global optimality and uniqueness undetermined.

</details>

### fkml

[Generalized lambda (FKML)](../univariateML-cpp/include/cppunivariate/distributions/fkml/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-fkml-geometry.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+b+mu+sigma | criterion | unbounded or finite collapse at a sample level | unique if attained a.e. for m >= 9 | written | implemented |
| a | b+mu+sigma | criterion | unbounded or finite collapse at a sample level | unique if attained a.e. for m >= 7 | written | implemented |
| b | a+mu+sigma | criterion | unbounded or finite collapse at a sample level | unique if attained a.e. for m >= 7 | written | implemented |
| mu | a+b+sigma | criterion | unbounded or finite collapse at held location | unique if attained a.e. for m >= 7 | written | implemented |
| sigma | a+b+mu | always | none | unique if attained a.e. for m >= 7 except feasible uniform interval | written | implemented |
| a+b | mu+sigma | criterion | unbounded or finite collapse at a sample level | unique if attained a.e. for m >= 5 | written | implemented |
| a+mu | b+sigma | criterion | unbounded or finite collapse at held location | unique if attained a.e. for m >= 5 | written | implemented |
| a+sigma | b+mu | always | none | unique if attained a.e. for m >= 5 except feasible uniform interval | written | implemented |
| b+mu | a+sigma | criterion | unbounded or finite collapse at held location | unique if attained a.e. for m >= 5 | written | implemented |
| b+sigma | a+mu | always | none | unique if attained a.e. for m >= 5 except feasible uniform interval | written | implemented |
| mu+sigma | a+b | always | none | unique if attained a.e. for m >= 5 | written | implemented |
| a+b+mu | sigma | criterion | unbounded or finite collapse at held location | unique if attained a.e. for m >= 3 | written | implemented |
| a+b+sigma | mu | criterion | zero likelihood | unique if attained a.e. for m >= 3 except feasible uniform interval | written | implemented |
| a+mu+sigma | b | criterion | zero likelihood | unique if attained a.e. for m >= 3 | written | implemented |
| b+mu+sigma | a | criterion | zero likelihood | unique if attained a.e. for m >= 3 | written | implemented |
| a+b+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

With all four coefficients free, compare the peaks of the profiled likelihood over the closed shape square. Exact uniform fits and some conditional fits also have global proofs. An estimate without global exclusion has a verified local optimum and unknown uniqueness.

</details>

### foldnorm

[Folded Normal](../univariateML-cpp/include/cppunivariate/distributions/foldnorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### fpareto

[Feller-Pareto](../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | min+scale+shape1+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| min | scale+shape1+shape2+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | min+shape1+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape1 | min+scale+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape2 | min+scale+shape1+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape3 | min+scale+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| min+scale | shape1+shape2+shape3 | — | — | — | ungraded | implemented |
| min+shape1 | scale+shape2+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| min+shape2 | scale+shape1+shape3 | — | — | — | ungraded | implemented |
| min+shape3 | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale+shape1 | min+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale+shape2 | min+shape1+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale+shape3 | min+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape1+shape2 | min+scale+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape1+shape3 | min+scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape2+shape3 | min+scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| min+scale+shape1 | shape2+shape3 | — | — | — | ungraded | implemented |
| min+scale+shape2 | shape1+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape3 | shape1+shape2 | — | — | — | ungraded | implemented |
| min+shape1+shape2 | scale+shape3 | — | — | — | ungraded | implemented |
| min+shape1+shape3 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape2+shape3 | scale+shape1 | — | — | — | ungraded | implemented |
| scale+shape1+shape2 | min+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale+shape1+shape3 | min+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale+shape2+shape3 | min+shape1 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape1+shape2+shape3 | min+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape1+shape2 | shape3 | — | — | — | ungraded | implemented |
| min+scale+shape1+shape3 | shape2 | — | — | — | ungraded | implemented |
| min+scale+shape2+shape3 | shape1 | — | — | — | ungraded | implemented |
| min+shape1+shape2+shape3 | scale | — | — | — | ungraded | implemented |
| scale+shape1+shape2+shape3 | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape1+shape2+shape3 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

With min held, GB2 certificates transfer to positive excesses, including the non-unit one-held-beta-shape, held-power, free-scale certificate. Finite witnesses retain min; face witnesses remain in excess-data coordinates. Held beta shapes additionally use the power/scale strict-concavity coefficient enclosure. The held-scale one-free-beta-shape, free-power global profile certificates also transfer. Five larger mixed subsets still use numerical outer searches. Free-threshold fits are certified on unique endpoint and interior routes when their coefficient brackets close.

</details>

### frechet

[Frechet](../univariateML-cpp/include/cppunivariate/distributions/frechet/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | lambda+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | lambda+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | lambda+mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

frechet/README.md, Details; frechet/mle.hpp (public fitter and held overloads); frechet/test.cpp: Every subset with mu held is an inverse-Weibull fit (joint concave log profile, held-shape closed form or held-scale monotone shape score). Held lambda with free mu has a monotone-location certificate when sigma is held and a monotone profiled-scale certificate when sigma is free. All-free exact half-minimum ties have a proved finite unattained global supremum by the pair bound. All-free two-point minimum minorities compare the unique shape-one member against the Gumbel face by inverse-shape convexity and a bounded concave scalar solve. An exact public scale hold containing a certified finite two-point member inherits its certificate. General all-free fits use the positive-shape GEV slab cover in gev/joint_certificate.hpp, with direct Frechet coefficient enclosures and global Gumbel comparison; unresolved covers retain a locally accurate numerical search with a per-fit uncertified flag. Free-lambda/free-mu fits with public sigma held use a one-dimensional shape profile cover with a uniform location-root enclosure and an explicit infinite-shape tail bound; a successful search remains uncertified if the cover cannot close.

</details>

### gamma

[Gamma](../univariateML-cpp/include/cppunivariate/distributions/gamma/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | — | — | — | ungraded | evaluation |

### gandh

[Tukey g-and-h](../univariateML-cpp/include/cppunivariate/distributions/gandh/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | g+h+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| g | h+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| h | g+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| mu | g+h+sigma | unbounded | spike | no finite MLE | written | no-mle |
| sigma | g+h+mu | unbounded | spike | no finite MLE | written | no-mle |
| g+h | mu+sigma | criterion | spike at ties | open | written | implemented |
| g+mu | h+sigma | criterion | spike at ties | open | written | implemented |
| g+sigma | h+mu | always | none | open | written | implemented |
| h+mu | g+sigma | criterion | spike at ties | open | written | implemented |
| h+sigma | g+mu | criterion | spike at ties | open | written | implemented |
| mu+sigma | g+h | always | none | open | written | implemented |
| g+h+mu | sigma | criterion | spike at ties | open | written | implemented |
| g+h+sigma | mu | always | none | open | written | implemented |
| g+mu+sigma | h | always | none | open | written | implemented |
| h+mu+sigma | g | always | none | open | written | implemented |
| g+h+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The normal subfamily uses its exact fit. Other conditional fits require positive local curvature and small Newton corrections. Global optimality and uniqueness are then undetermined.

</details>

### gb2

[Transformed beta (GB2)](../univariateML-cpp/include/cppunivariate/distributions/gb2/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2+shape3 | — | — | — | ungraded | implemented |
| shape1 | scale+shape2+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape2 | scale+shape1+shape3 | — | — | — | ungraded | implemented |
| shape3 | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale+shape1 | shape2+shape3 | — | — | — | ungraded | implemented |
| scale+shape2 | shape1+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape3 | shape1+shape2 | — | — | — | ungraded | implemented |
| shape1+shape2 | scale+shape3 | — | — | — | ungraded | implemented |
| shape1+shape3 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2+shape3 | scale+shape1 | — | — | — | ungraded | implemented |
| scale+shape1+shape2 | shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape3 | shape2 | — | — | — | ungraded | implemented |
| scale+shape2+shape3 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2+shape3 | scale | — | — | — | ungraded | implemented |
| scale+shape1+shape2+shape3 | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

One free beta shape with free power and held scale uses a global profile certificate in either orientation. Held beta shapes use a strict-concavity coefficient enclosure. Held unit shapes and held-power conditional shape/scale fits preserve the delegate certificate or its successful uncertified search. Five larger mixed subsets retain numerical searches; whole-family certification remains partial.

</details>

### ged

[Generalized Error](../univariateML-cpp/include/cppunivariate/distributions/ged/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean | nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu | mean+sd | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-generic-math-report.md#kinks-and-support-contacts) | ★★★ | implemented |
| sd | mean+nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd | mean | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-generic-math-report.md#kinks-and-support-contacts) | ★★★ | implemented |
| mean+nu+sd | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Free shape uses profile-score enclosures, root contraction and tail comparisons. Held shapes use convex or observation-knot profiling. Unclosed comparisons retain converged finite searches with certified=false; proved Laplace median intervals and exact reflected knot ties return a non-unique estimate.

</details>

### genbeta

[Generalized beta of the first kind](../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale | shape1+shape2+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape1 | scale+shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape2 | scale+shape1+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | not-implemented |
| shape3 | scale+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| scale+shape1 | shape2+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1+shape3 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale+shape3 | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale+shape3 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | not-implemented |
| shape1+shape3 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape2+shape3 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | not-implemented |
| scale+shape1+shape2 | shape3 | — | — | — | ungraded | implemented |
| scale+shape1+shape3 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2+shape3 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2+shape3 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | not-implemented |
| scale+shape1+shape2+shape3 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

With endpoint and power held, beta-shape fitting is strictly concave. With both beta shapes held, padded opposite score signs certify the unique power root. Held shape1 = 1 with shape2 and power free delegates to certified Kumaraswamy; held shape2 = 1 is the exact identified-product fit. Other held shape1 values use uniform tail bounds and complete interval score/curvature enumeration to certify shape2 and power, or stop with witnesses. Held shape2 != 1 with shape1 and power free uses conditional-shape inclusion, uniform gamma/power bounds and complete compact interval coverage; unresolved held-shape face neighborhoods stop. Certified finite all-free fits use conditional beta-shape rectangles, conjugate upper bounds, uniform gamma/moving-endpoint tail exclusion and complete scalar interval score/curvature coverage with joint coefficient inclusion. The moving-power boundary uses a signed tail bound and complete compact cell upper bounds, including analytic elimination of shape2 at large power. Incomplete all-free coverage retains the successful legacy result, marked uncertified; only proved contradictions or failed legacy searches stop. Gamma certification uses a signed quadratic power term with an explicit fourth-order remainder, gamma coefficient enclosures, and complete compact comparison. Unclosed gamma cases retain their structured legacy limit payload uncertified. The linear power term cancels after fitting the gamma rate; quadratic-zero seams remain open. A uniform shape2 strip around one is excluded by the moving-endpoint face.

</details>

### gengamma

[Prentice generalized gamma](../univariateML-cpp/include/cppunivariate/distributions/gengamma/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | Q+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| Q | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | Q+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | Q+mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| Q+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| Q+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | Q | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| Q+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Fixed-Q conditional fits, certain exactly symmetric Q=0 fits, separated all-free parent-side winners, and strictly winning power or Pareto faces have conditional certificates. Other successful local searches are marked uncertified.

</details>

### geom

[Geometric](../univariateML-cpp/include/cppunivariate/distributions/geom/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | prob | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| prob | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### gev

[Generalized extreme value](../univariateML-cpp/include/cppunivariate/distributions/gev/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu | sigma+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | mu+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| xi | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | xi | — | — | — | ungraded | implemented |
| mu+xi | sigma | — | — | — | ungraded | implemented |
| sigma+xi | mu | — | — | — | ungraded | implemented |
| mu+sigma+xi | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

gev/mle.hpp, gev_held_profile and gev_profile: Held xi=-1 has closed-form shifted reverse-exponential fits; held xi=0 and sigma give analytic location; held sigma and -1<xi<0 give a strictly concave, bracketed location solve. These nontrivial submodels are certified. Shape-only fits with mu and sigma held use derivative interval coverage and explicit support-edge envelopes, with numerical or budget stops if unresolved. All-free two-point samples with minimum fraction at most one half have a unique reverse-exponential maximum, computed from counts with coefficient precision guards; exact public location or scale holds containing that member inherit its certificate. Exact half-minimum ties have proved global bounds both with all coefficients free and with mu held at the minimum; attained members are retained. The general all-free fit uses joint_certificate.hpp: a shape-slab cover, monotone endpoint-gap brackets, a minimum-pivot Gumbel seam and a one-sided reverse-exponential face envelope. Interior maxima require joint coefficient inclusion and global candidate comparison; unresolved coverage or coefficient inclusion retains a successful numerical search with certified=false. Free-shape fits with one nuisance held attempt a constrained profile/box cover in held_certificate.hpp, including the Gumbel seam and moving-support value envelopes; successful search results remain uncertified if the cover cannot close. Other conditional fits retain numerical root discovery without global coverage.

</details>

### gh

[Generalized hyperbolic](../univariateML-cpp/include/cppunivariate/distributions/gh/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-29-gh-geometry.md) · [Review 2](research/evaluations/2026-12-28-gh.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+delta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| alpha | beta+delta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| beta | alpha+delta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| delta | alpha+beta+lambda+mu | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 8 | written | implemented |
| lambda | alpha+beta+delta+mu | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 8 | written | implemented |
| mu | alpha+beta+delta+lambda | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 8 | written | implemented |
| alpha+beta | delta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| alpha+delta | beta+lambda+mu | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| alpha+lambda | beta+delta+mu | criterion | spikes or critical products; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| alpha+mu | beta+delta+lambda | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| beta+delta | alpha+lambda+mu | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| beta+lambda | alpha+delta+mu | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| beta+mu | alpha+delta+lambda | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| delta+lambda | alpha+beta+mu | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| delta+mu | alpha+beta+lambda | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| lambda+mu | alpha+beta+delta | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 6 | written | implemented |
| alpha+beta+delta | lambda+mu | criterion | possible concentration on constant data | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+beta+lambda | delta+mu | criterion | spikes or critical products; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+beta+mu | delta+lambda | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+delta+lambda | beta+mu | criterion | proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+delta+mu | beta+lambda | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+lambda+mu | beta+delta | criterion | spikes or critical products; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+delta+lambda | alpha+mu | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+delta+mu | alpha+lambda | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+lambda+mu | alpha+delta | criterion | spikes or critical products; possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| delta+lambda+mu | alpha+beta | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+beta+delta+lambda | mu | always | none | unique above or at index one; below it a.e. for n > 2 with ties possible for two | written | implemented |
| alpha+beta+delta+mu | lambda | criterion | possible concentration on constant data | at most one finite maximum a.e. for n > 2 | written | implemented |
| alpha+beta+lambda+mu | delta | criterion | spikes or critical products; proper limits by closure rules | at most one finite maximum a.e. for n > 2 | written | implemented |
| alpha+delta+lambda+mu | beta | criterion | finite mean endpoint at index below minus one | unique if attained | written | implemented |
| beta+delta+lambda+mu | alpha | criterion | possible concentration on constant data; proper limits by closure rules | at most one finite maximum a.e. for n > 2 | written | implemented |
| alpha+beta+delta+lambda+mu | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

All-free fits have unbounded likelihood. Fixed-index reductions retain the subfamily decision. The tilt-only fit is strictly concave, as is a location-only fit at index at least one. Other interior fits use conditional GIG moments and report local solutions without global certification.

</details>

### gig

[Generalized inverse Gaussian](../univariateML-cpp/include/cppunivariate/distributions/gig/README.md) · Method certification **yes** · [Review 1](research/evaluations/2026-12-29-gig-faces.md) · [Review 2](research/evaluations/2026-12-28-gig.md) · [Review 3](research/evaluations/2026-12-29-geometry-checks.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | chi+lambda+psi | criterion | concentration or gamma or inverse gamma | unique if attained | written | implemented |
| chi | lambda+psi | criterion | concentration or inverse gamma | unique if attained | written | implemented |
| lambda | chi+psi | criterion | concentration or gamma or inverse gamma | unique if attained | written | implemented |
| psi | chi+lambda | criterion | concentration or gamma | unique if attained | written | implemented |
| chi+lambda | psi | criterion | inverse gamma | unique if attained | written | implemented |
| chi+psi | lambda | always | none | unique if attained | written | implemented |
| lambda+psi | chi | criterion | gamma | unique if attained | written | implemented |
| chi+lambda+psi | — | — | — | — | ungraded | evaluation |

### gk

[g-and-k](../univariateML-cpp/include/cppunivariate/distributions/gk/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | g+k+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| g | k+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| k | g+mu+sigma | criterion | collapse or infinite skew limits | open | written | implemented |
| mu | g+k+sigma | criterion | collapse or infinite skew limits | open | written | implemented |
| sigma | g+k+mu | criterion | collapse or infinite skew limits | open | written | implemented |
| g+k | mu+sigma | criterion | collapse | open | written | implemented |
| g+mu | k+sigma | criterion | collapse | open | written | implemented |
| g+sigma | k+mu | always | none | open | written | implemented |
| k+mu | g+sigma | criterion | collapse or infinite skew limits | open | written | implemented |
| k+sigma | g+mu | criterion | collapse or infinite skew limits | open | written | implemented |
| mu+sigma | g+k | criterion | infinite skew limits | open | written | implemented |
| g+k+mu | sigma | criterion | collapse | open | written | implemented |
| g+k+sigma | mu | always | none | open | written | implemented |
| g+mu+sigma | k | always | none | open | written | implemented |
| k+mu+sigma | g | criterion | infinite skew limits | open | written | implemented |
| g+k+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The normal subfamily uses its exact fit. Other conditional fits require positive local curvature and small Newton corrections. Global optimality and uniqueness are then undetermined.

</details>

### gompertz

[Gompertz](../univariateML-cpp/include/cppunivariate/distributions/gompertz/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a | b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| b | a | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+b | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### gpd

[Generalized Pareto](../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| xi | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+xi | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma+xi | mu | — | — | — | ungraded | implemented |
| mu+sigma+xi | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### gumbel

[Gumbel](../univariateML-cpp/include/cppunivariate/distributions/gumbel/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### hcauchy

[Half-Cauchy](../univariateML-cpp/include/cppunivariate/distributions/hcauchy/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### hnorm

[Translated Half-Normal](../univariateML-cpp/include/cppunivariate/distributions/hnorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### ht

[Half-t](../univariateML-cpp/include/cppunivariate/distributions/ht/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+nu+sigma | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#half-student) | ★★★ | implemented |
| mu | nu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu+nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu+nu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+nu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### huber

[Huber](../univariateML-cpp/include/cppunivariate/distributions/huber/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | epsilon+mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| epsilon | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | epsilon+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | epsilon+mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| epsilon+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| epsilon+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | epsilon | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| epsilon+mu+sigma | — | — | — | — | ungraded | evaluation |

### hyper

[Hypergeometric](../univariateML-cpp/include/cppunivariate/distributions/hyper/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | N+k+m | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-21-uniqueness-audit.md#ties-between-count-fits) | ★★★ | implemented |
| N | k+m | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-21-uniqueness-audit.md#ties-between-count-fits) | ★★★ | implemented |
| k | N+m | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-21-uniqueness-audit.md#ties-between-count-fits) | ★★★ | implemented |
| m | N+k | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-21-uniqueness-audit.md#ties-between-count-fits) | ★★★ | implemented |
| N+k | m | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| N+m | k | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| k+m | N | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| N+k+m | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

hyper/README.md, Details; hyper/mle.hpp (public fitter and held overloads); hyper/test.cpp: Supported one-coordinate integer fits use exact signs or enclosures; joint fits compare a finite profile grid with the relevant faces. A strict refutation survives an unfinished search.

</details>

### hyperbolic

[Hyperbolic](../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-29-hyperbolic-geometry.md) · [Review 2](research/evaluations/2026-12-28-hyperbolic-theory.md) · [Review 3](research/evaluations/2026-12-29-gh-geometry.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+delta+mu | criterion | compatible traces or concentration | at most one finite maximum a.e. for n > 8 | written | implemented |
| alpha | beta+delta+mu | criterion | Laplace limit | at most one finite maximum a.e. for n > 6 | written | implemented |
| beta | alpha+delta+mu | criterion | compatible traces or concentration | at most one finite maximum a.e. for n > 6 | written | implemented |
| delta | alpha+beta+mu | criterion | compatible traces or concentration | at most one finite maximum a.e. for n > 6 | written | implemented |
| mu | alpha+beta+delta | criterion | compatible traces or concentration | at most one finite maximum a.e. for n > 6 | written | implemented |
| alpha+beta | delta+mu | criterion | Laplace limit | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+delta | beta+mu | always | none | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+mu | beta+delta | criterion | Laplace limit | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+delta | alpha+mu | criterion | concentration on constant data | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+mu | alpha+delta | criterion | compatible traces or concentration | at most one finite maximum a.e. for n > 4 | written | implemented |
| delta+mu | alpha+beta | criterion | concentration on constant data | unique if attained | written | implemented |
| alpha+beta+delta | mu | always | none | unique if attained | written | implemented |
| alpha+beta+mu | delta | criterion | Laplace limit | at most one finite maximum a.e. for n > 2 | written | implemented |
| alpha+delta+mu | beta | always | none | unique if attained | written | implemented |
| beta+delta+mu | alpha | criterion | concentration on constant data | unique if attained | written | implemented |
| alpha+beta+delta+mu | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

All-free estimates use profile bounds and isolation. The direct conditional solves are certified. Other held fits are numerical and flagged.

</details>

### invburr

[Inverse Burr](../univariateML-cpp/include/cppunivariate/distributions/invburr/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Reciprocal Burr and Lomax fits transport the likelihood Jacobian, inverse-Weibull/power faces and per-fit certification flag. Raw log-ratio refinement checks the physical held-scale root; the held-first-shape location fit has its own flag.

</details>

### invexp

[Inverse exponential](../univariateML-cpp/include/cppunivariate/distributions/invexp/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### invgamma

[InvGamma](../univariateML-cpp/include/cppunivariate/distributions/invgamma/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha | beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| beta | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### invgauss

[Inverse Gaussian](../univariateML-cpp/include/cppunivariate/distributions/invgauss/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### invparalogis

[Inverse paralogistic](../univariateML-cpp/include/cppunivariate/distributions/invparalogis/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

invparalogis/README.md, Global certificate; paralogis/certificate.hpp; invparalogis/test.cpp: Free-shape certification uses root enclosure, analytic tail exclusion and exhaustive compact-domain exclusion; an unclosed certificate retains the successful reciprocal search. Held shape uses the monotone Burr scale solve. Reciprocal transformation preserves the certificate and stop details.

</details>

### invpareto

[Inverse Pareto](../univariateML-cpp/include/cppunivariate/distributions/invpareto/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### invtrgamma

[Inverse transformed gamma](../univariateML-cpp/include/cppunivariate/distributions/invtrgamma/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape1 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### invweibull

[Inverse Weibull](../univariateML-cpp/include/cppunivariate/distributions/invweibull/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### kumar

[Kumaraswamy](../univariateML-cpp/include/cppunivariate/distributions/kumar/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a | b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| b | a | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+b | — | — | — | — | ungraded | evaluation |

### laplace

[Laplace](../univariateML-cpp/include/cppunivariate/distributions/laplace/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### lgamma

[Log-gamma](../univariateML-cpp/include/cppunivariate/distributions/lgamma/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | ratelog+shapelog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| ratelog | shapelog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shapelog | ratelog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| ratelog+shapelog | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### lgser

[Logarithmic series](../univariateML-cpp/include/cppunivariate/distributions/lgser/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | theta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| theta | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### llogis

[Log-logistic](../univariateML-cpp/include/cppunivariate/distributions/llogis/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### lnorm

[Lognormal](../univariateML-cpp/include/cppunivariate/distributions/lnorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | meanlog+sdlog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| meanlog | sdlog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sdlog | meanlog | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| meanlog+sdlog | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### logis

[Logistic](../univariateML-cpp/include/cppunivariate/distributions/logis/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | location+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | location | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| location+scale | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### logitnorm

[Logit-normal](../univariateML-cpp/include/cppunivariate/distributions/logitnorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### lomax

[Lomax](../univariateML-cpp/include/cppunivariate/distributions/lomax/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | kappa+lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| kappa | lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda | kappa | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| kappa+lambda | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### lst

[Location-scale Student-t](../univariateML-cpp/include/cppunivariate/distributions/lst/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | df+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| df | mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu | df+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | df+mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| df+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| df+sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | df | — | — | — | ungraded | implemented |
| df+mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

lst/certificate.hpp; lst/shape_certificate.hpp; lst/signed_face_certificate.hpp; lst/held_profile_certificate.hpp: All-free, fixed-shape scalar and closed shape-only fits use global certificates conditional on practical arithmetic bounds. Joint held-shape fits at shape >= 1 and a held-scale Cauchy regime retain their certificates. Joint held profiles can certify finite winners by covering the conditional scale tube or the full location and shape box. Constrained normal limits use signed profile tails and compact covers. Unresolved finite or limit nominations retain converged legacy decisions marked uncertified. Symmetric subunit samples can prove global nonuniqueness; generic subunit joint fits use a locally accurate search without a global certificate.

</details>

### naka

[Nakagami](../univariateML-cpp/include/cppunivariate/distributions/naka/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### nbinom

[Negative binomial](../univariateML-cpp/include/cppunivariate/distributions/nbinom/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | prob+size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| prob | size | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| size | prob | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| prob+size | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### nhyper

[Negative hypergeometric](../univariateML-cpp/include/cppunivariate/distributions/nhyper/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | N+m+r | iff (Lean) | exact (Lean) | [tie + finite search](research/evaluations/2026-12-21-uniqueness-audit.md#ties-between-count-fits) | ★★★ | implemented |
| N | m+r | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| m | N+r | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| r | N+m | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| N+m | r | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| N+r | m | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| m+r | N | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| N+m+r | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

nhyper/README.md, Details; nhyper/mle.hpp (public fitter and held overloads); nhyper/test.cpp: Supported certified integer searches use adjacent ratios, a single-crossing population profile with composition held, or a proved growing-urn tail bound. Unclosed population and composition comparisons retain the best finite candidate with its per-fit flag.

</details>

### nig

[Normal inverse Gaussian](../univariateML-cpp/include/cppunivariate/distributions/nig/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+delta+mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha | beta+delta+mu | — | — | — | ungraded | implemented |
| beta | alpha+delta+mu | — | — | — | ungraded | implemented |
| delta | alpha+beta+mu | — | — | — | ungraded | implemented |
| mu | alpha+beta+delta | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha+beta | delta+mu | — | — | — | ungraded | implemented |
| alpha+delta | beta+mu | — | — | — | ungraded | implemented |
| alpha+mu | beta+delta | — | — | — | ungraded | implemented |
| beta+delta | alpha+mu | — | — | — | ungraded | implemented |
| beta+mu | alpha+delta | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| delta+mu | alpha+beta | — | — | — | ungraded | implemented |
| alpha+beta+delta | mu | — | — | — | ungraded | implemented |
| alpha+beta+mu | delta | — | — | — | ungraded | implemented |
| alpha+delta+mu | beta | — | — | — | ungraded | implemented |
| beta+delta+mu | alpha | — | — | — | ungraded | implemented |
| alpha+beta+delta+mu | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Exact atom counts and the held-location normal envelope give proved stops. Global optimality of finite candidates and numerical normal or side selections remains open in general.

</details>

### norm

[Normal](../univariateML-cpp/include/cppunivariate/distributions/norm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | — | — | — | — | ungraded | evaluation |

### nsbeta

[Nonstandard beta](../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | max+min+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max | min+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min | max+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | max+min+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | max+min+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+shape1 | min+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+shape2 | min+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape1 | max+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape2 | max+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | max+min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+shape1+shape2 | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape1+shape2 | max | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### paralogis

[Paralogistic](../univariateML-cpp/include/cppunivariate/distributions/paralogis/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Free-shape fits attempt root enclosure, analytic tail exclusion and compact-domain exclusion. A converged proposal survives an unclosed cover unless a feasible likelihood bound refutes it. Held shape uses the monotone Burr scale solve.

</details>

### pareto

[Pareto](../univariateML-cpp/include/cppunivariate/distributions/pareto/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a | b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| b | a | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+b | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### pareto2

[Pareto type II](../univariateML-cpp/include/cppunivariate/distributions/pareto2/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | min+scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| min | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | min+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | min+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### pareto3

[Pareto type III](../univariateML-cpp/include/cppunivariate/distributions/pareto3/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | min+scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| min | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | min+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | no-mle |
| shape | min+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

pareto3/README.md, Details; pareto3/mle.hpp (public fitter and held overloads); pareto3/test.cpp: Every supported subset with min held delegates to log-logistic on x-min, preserving its represented-likelihood certification flag, including held shape and held scale.

</details>

### pareto4

[Pareto type IV](../univariateML-cpp/include/cppunivariate/distributions/pareto4/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | min+scale+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | min+shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1 | min+scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | min+scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale | shape1+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape1 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape2 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1 | min+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | min+shape1 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape1+shape2 | min+scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min+scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Joint and held-scale excess fits transport the Burr certificate or its uncertified search through the held threshold. Concentrated held-first-shape fits preserve centered excess spacings. Subtraction overflow and artificial ties remain representation failures.

</details>

### pearson4

[Pearson type IV](../univariateML-cpp/include/cppunivariate/distributions/pearson4/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md) · [Review 2](research/evaluations/2026-11-08-pearson4-theory-report.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | location+m+nu+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| location | m+nu+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| m | location+nu+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| nu | location+m+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| scale | location+m+nu | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| location+m | nu+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| location+nu | m+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| location+scale | m+nu | criterion | shape concentration | unique if attained | written | implemented |
| m+nu | location+scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| m+scale | location+nu | always | none | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| nu+scale | location+m | criterion | collapse or excluded limits | unique if attained a.e. for n >= 4 distinct levels | written | implemented |
| location+m+nu | scale | criterion | collapse or excluded limits | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| location+m+scale | nu | always | none | unique if attained | written | implemented |
| location+nu+scale | m | criterion | shape concentration | unique if attained | written | implemented |
| m+nu+scale | location | always | none | unique if attained a.e. for n >= 3 distinct levels | written | implemented |
| location+m+nu+scale | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Both shape scores are analytic. At fixed location and scale strict concavity gives a unique finite solution whenever attained. Other numerical searches use several starts and compare feasible limit witnesses. A local solution alone has unknown global status.

</details>

### pgw

[Power generalized Weibull](../univariateML-cpp/include/cppunivariate/distributions/pgw/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | exponent+scale+shape | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#power-generalized-weibull) | ★★★ | implemented |
| exponent | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | exponent+shape | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape | exponent+scale | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| exponent+scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| exponent+shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | exponent | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| exponent+scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

pgw/conditional.hpp uses strict conditional concavity. pgw/search.hpp compares stationary profile values with both optimized boundary laws. A locally accurate estimate can survive an incomplete global comparison.

</details>

### pig

[Poisson-inverse Gaussian](../univariateML-cpp/include/cppunivariate/distributions/pig/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### poilog

[Poisson-lognormal](../univariateML-cpp/include/cppunivariate/distributions/poilog/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | meanlog+sdlog | criterion | zero sample limit | open; finite procedure | written | implemented |
| meanlog | sdlog | criterion | zero sample limit | explicit tie; finite procedure | written | implemented |
| sdlog | meanlog | criterion | zero sample limit | unique if attained | written | implemented |
| meanlog+sdlog | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The fixed-sdlog mean score is monotone. A constant or adjacent sample with free meanlog and sdlog selects the Poisson member. Other free-scale fits use a numerical profile scan and report unknown global optimality.

</details>

### pois

[Poisson](../univariateML-cpp/include/cppunivariate/distributions/pois/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | lambda | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### powbend

[Power-bend](../univariateML-cpp/include/cppunivariate/distributions/powbend/README.md) · Method certification **yes** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | omega+s | criterion | point mass or adjacent counts | unique if attained | written | implemented |
| omega | s | criterion | all ones | unique if attained | written | implemented |
| s | omega | criterion | all ones | unique if attained | written | implemented |
| omega+s | — | — | — | — | ungraded | evaluation |

### power

[Power](../univariateML-cpp/include/cppunivariate/distributions/power/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha | beta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| beta | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+beta | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### qgauss

[Symmetric q-Gaussian](../univariateML-cpp/include/cppunivariate/distributions/qgauss/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-29-qgauss-geometry.md) · [Review 2](research/evaluations/2026-11-12-qgauss-theory-report.md) · [Review 3](research/evaluations/2026-12-27-qgauss-fit.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | eta+mu+sigma | criterion | collapse | unique if attained a.e. for n >= 4 | written | implemented |
| eta | mu+sigma | criterion | collapse or endpoint spike | unique if attained a.e. for n >= 4 | written | implemented |
| mu | eta+sigma | criterion | hit at held location | unique if attained a.e. for n >= 4 | written | implemented |
| sigma | eta+mu | always | none | unique if attained a.e. for n >= 4 except uniform interval | written | implemented |
| eta+mu | sigma | criterion | collapse or endpoint spike | unique if attained | written | implemented |
| eta+sigma | mu | criterion | support or endpoint spike | unique if attained a.e. for n >= 4 except uniform interval | written | implemented |
| mu+sigma | eta | always | none | unique if attained a.e. for n >= 4 | written | implemented |
| eta+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

qgauss/fixed.hpp and qgauss/mle.hpp implement conditional fits and shape comparisons. With scale free, profile bounds compare the uniform, bounded, normal and Student fits. With scale held, a joint search covers shape and any free location. Accurate estimates without a completed global comparison carry a false certification flag.

</details>

### rayleigh

[Rayleigh](../univariateML-cpp/include/cppunivariate/distributions/rayleigh/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### sas

[Sinh-arcsinh normal](../univariateML-cpp/include/cppunivariate/distributions/sas/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-29-sas-geometry.md) · [Review 2](research/evaluations/2026-12-29-sas.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | delta+epsilon+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| delta | epsilon+mu+sigma | criterion | constant cases or one-sided limit | a.e. for n > 6 when attained | written | implemented |
| epsilon | delta+mu+sigma | unbounded | spike | no finite MLE | written | no-mle |
| mu | delta+epsilon+sigma | criterion | hit or constant cases or affine limit or one-sided limit | a.e. for n > 6 when attained | written | implemented |
| sigma | delta+epsilon+mu | criterion | constant cases or affine limit | a.e. for n > 6 when attained | written | implemented |
| delta+epsilon | mu+sigma | criterion | constant cases | a.e. for n > 4 when attained | written | implemented |
| delta+mu | epsilon+sigma | criterion | constant cases or one-sided limit | a.e. for n > 4 when attained | written | implemented |
| delta+sigma | epsilon+mu | always | none | a.e. for n > 4 when attained | written | implemented |
| epsilon+mu | delta+sigma | criterion | hit or affine limit | a.e. for n > 4 when attained | written | implemented |
| epsilon+sigma | delta+mu | criterion | constant cases | a.e. for n > 4 when attained | written | implemented |
| mu+sigma | delta+epsilon | criterion | constant cases | unique if attained | written | implemented |
| delta+epsilon+mu | sigma | criterion | constant cases | a.e. for n > 2 when attained | written | implemented |
| delta+epsilon+sigma | mu | always | none | a.e. for n > 2 when attained; two-point ties possible | written | implemented |
| delta+mu+sigma | epsilon | always | none | unique if attained | written | implemented |
| epsilon+mu+sigma | delta | criterion | constant cases | unique if attained | written | implemented |
| delta+epsilon+mu+sigma | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

Fixed location and scale give a strictly concave shape problem. The normal subfamily uses its exact fit. With both shapes held and zero asymmetry, the scale-only fit is unique, as are location and joint fits for tail weight at least one, whenever attained. At a held location there are direct tests for two kinds of finite unattained limits. Other conditional solutions are checked for local accuracy without a global certificate.

</details>

### sged

[Skew Generalized Error](../univariateML-cpp/include/cppunivariate/distributions/sged/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+nu+sd+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean | nu+sd+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#skewed-ged-with-the-mean-held) | ★★★ | implemented |
| nu | mean+sd+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd | mean+nu+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| xi | mean+nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu | sd+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#skewed-ged-with-the-mean-held) | ★★★ | implemented |
| mean+sd | nu+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#skewed-ged-with-the-mean-held) | ★★★ | implemented |
| mean+xi | nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd | mean+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu+xi | mean+sd | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-skew2-math-report.md#sged-held-nuxi) | ★★★ | implemented |
| sd+xi | mean+nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu+sd | xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#skewed-ged-with-the-mean-held) | ★★★ | implemented |
| mean+nu+xi | sd | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#skewed-ged-with-the-mean-held) | ★★★ | implemented |
| mean+sd+xi | nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd+xi | mean | iff (Lean) | exact (Lean) | [settled by earlier proof](research/evaluations/2026-11-27-uniq-skew2-math-report.md#sged-held-nusdxi) | ★★★ | implemented |
| mean+nu+sd+xi | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

sged/certificate.hpp certifies free location with both shapes held (scale held or free), and free scale with mean and both positive shapes held. sged/skew_certificate.hpp additionally certifies free skew at held nu=2 with either moment held or free, and at 0<nu<=1 with both moments free. With xi=1 held, sged/free_shape_certificate.hpp delegates all four free-nu subsets to the GED global certificate in identical public moment coordinates. Balanced two-point data with free moments have a certified uniform supremum for every held or free skew. sged/weighted_shape_certificate.hpp certifies asymmetric held xi with nu and both moments free. sged/mode_skew_certificate.hpp completes fixed positive nu with free skew and both moments free. sged/held_moment_certificate.hpp covers fixed positive nu other than 2 with both moments held by compact skew subdivision; finite winners require a full coefficient enclosure, strict-support half-GED faces are compared globally, and unresolved endpoint contacts or arithmetic stop numerically. Free nu with a held moment at asymmetric skew, free nu and xi jointly, and nonnormal free-skew fits with exactly one moment held retain uncertified numerical searches; the default remains among these globally open cases.

</details>

### sgomp

[Shifted Gompertz](../univariateML-cpp/include/cppunivariate/distributions/sgomp/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | b+eta | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| b | eta | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| eta | b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| b+eta | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### sichel

[Sichel](../univariateML-cpp/include/cppunivariate/distributions/sichel/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | chi+lambda+psi | criterion | gamma, inverse gamma and Poisson limits | open | written | implemented |
| chi | lambda+psi | criterion | inverse gamma and Poisson limits | explicit tie; finite procedure open | written | implemented |
| lambda | chi+psi | criterion | gamma, inverse gamma and Poisson limits | explicit tie; finite procedure | written | implemented |
| psi | chi+lambda | criterion | gamma and Poisson limits | explicit tie; finite procedure open | written | implemented |
| chi+lambda | psi | criterion | inverse gamma mixture limit | explicit tie; finite procedure | written | implemented |
| chi+psi | lambda | criterion | zero sample limit | explicit tie; finite procedure | written | implemented |
| lambda+psi | chi | criterion | gamma mixture limit | explicit tie; finite procedure | written | implemented |
| chi+lambda+psi | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

All-zero and adjacent-count limit arguments apply as described in the family dossier. Other fits use damped likelihood solves with conditional mixing moments and numerical comparisons with accessible limits. A finite free fit has no global optimality certificate.

</details>

### sinexp

[Sine-modulated exponential](../univariateML-cpp/include/cppunivariate/distributions/sinexp/README.md) · Method certification **yes** · [Review 1](research/evaluations/2026-12-29-singular-experiments.md) · [Review 2](research/evaluations/2026-12-29-teaching.md) · [Review 3](research/evaluations/2026-12-29-geometry-checks.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | freq | binary64 criterion | unattained on distinct values | infinite if attained on binary64 | written | implemented |
| freq | — | — | — | — | ungraded | evaluation |

### skellam

[Skellam](../univariateML-cpp/include/cppunivariate/distributions/skellam/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu1+mu2 | iff (Lean) | exact (Lean) | open | ★☆☆ | implemented |
| mu1 | mu2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu2 | mu1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu1+mu2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

skellam/README.md, Details. Conditional fits use strict concavity. Joint certification isolates profile maxima and strictly compares competing candidates, including attainable zero-rate faces.

</details>

### slash

[Slash](../univariateML-cpp/include/cppunivariate/distributions/slash/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sigma | mu | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mu+sigma | — | — | — | — | ungraded | evaluation |

### sn

[Azzalini skew-normal](../univariateML-cpp/include/cppunivariate/distributions/sn/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+omega+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha | omega+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| omega | alpha+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| xi | alpha+omega | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+omega | xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+xi | omega | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| omega+xi | alpha | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| alpha+omega+xi | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### snorm

[Skew Normal](../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+sd+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#two-piece-normal) | ★★★ | implemented |
| mean | sd+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#two-piece-normal) | ★★★ | implemented |
| sd | mean+xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#two-piece-normal) | ★★★ | implemented |
| xi | mean+sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | xi | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#two-piece-normal) | ★★★ | implemented |
| mean+xi | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd+xi | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd+xi | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### ssqnorm

[Signed squared normal](../univariateML-cpp/include/cppunivariate/distributions/ssqnorm/README.md) · Method certification **yes** · [Review 1](research/evaluations/2026-12-29-singular-experiments.md) · [Review 2](research/evaluations/2026-12-29-teaching.md) · [Review 3](research/evaluations/2026-12-29-geometry-checks.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mu+sigma | unbounded | location pole | no finite MLE | written | implemented |
| mu | sigma | criterion | infinite at hit | unique if attained | written | implemented |
| sigma | mu | unbounded | location pole | no finite MLE | written | implemented |
| mu+sigma | — | — | — | — | ungraded | evaluation |

### sstd

[Skew Student-t](../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+nu+sd+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean | nu+sd+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu | mean+sd+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd | mean+nu+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| xi | mean+nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu | sd+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | nu+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+xi | nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd | mean+xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| nu+xi | mean+sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd+xi | mean+nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu+sd | xi | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+nu+xi | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd+xi | nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd+xi | mean | — | — | — | ungraded | implemented |
| mean+nu+sd+xi | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

certificate.hpp and README.md, Held-shape scalar certificates. Fixed nu and xi: mean-only and sd-only searches use exhaustive score enclosures with budget, comparison payloads and numerical failures. Symmetric scale equality has an exact unattained supremum. Held xi=1 with mean, sd and nu free delegates to the certified std parent. Other subsets, including free shape at asymmetric held skew, free skew with free moments, and all-free fits, remain uncertified. Fixed nu with both moments held uses skew_certificate.hpp to enclose the complete skew range and compare its constrained half-t faces.

</details>

### st

[Azzalini skew-t](../univariateML-cpp/include/cppunivariate/distributions/st/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+nu+omega+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented · Two distinct observations are unsupported when n = 2. |
| alpha | nu+omega+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu | alpha+omega+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| omega | alpha+nu+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| xi | alpha+nu+omega | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha+nu | omega+xi | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha+omega | nu+xi | — | — | — | ungraded | implemented |
| alpha+xi | nu+omega | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+omega | alpha+xi | — | — | — | ungraded | implemented |
| nu+xi | alpha+omega | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| omega+xi | alpha+nu | — | — | — | ungraded | implemented |
| alpha+nu+omega | xi | — | — | — | ungraded | implemented |
| alpha+nu+xi | omega | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| alpha+omega+xi | nu | — | — | — | ungraded | implemented |
| nu+omega+xi | alpha | — | — | — | ungraded | implemented |
| alpha+nu+omega+xi | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

certificate.hpp and README.md, Conditional certificates. Global certificates cover alpha-only, location-only, symmetric scale-only, one-sign alpha/scale fits, and constant-data location/alpha faces with df held or free, plus the exact symmetric all-nuisance Student reduction; other subsets retain numerical profiling and face comparisons.

</details>

### std

[Student-t](../univariateML-cpp/include/cppunivariate/distributions/std/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | mean+nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean | nu+sd | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu | mean+sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| sd | mean+nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mean+nu | sd | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+sd | nu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| nu+sd | mean | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| mean+nu+sd | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

lst/certificate.hpp; lst/shape_certificate.hpp; lst/signed_face_certificate.hpp; lst/held_profile_certificate.hpp: All-free, fixed-shape and closed shape-only fits use global certificates conditional on practical arithmetic comparisons. Joint held profiles can certify finite winners by covering the conditional scale tube or the full location and shape box. Constrained normal limits use signed profile tails and complete compact covers. Balanced separated atoms with sd held can prove global nonuniqueness. Unresolved finite or limit nominations retain converged legacy decisions marked uncertified; failed searches and unsupported sub-epsilon precision requests stop. Coverage remains partial.

</details>

### tlambda

[Tukey lambda](../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md) · Method certification **partial**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | lambda+mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda | mu+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu | lambda+sigma | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| sigma | lambda+mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| lambda+mu | sigma | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| lambda+sigma | mu | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| mu+sigma | lambda | — | — | — | ungraded | implemented |
| lambda+mu+sigma | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

tlambda/certificate.hpp and Details: held nonnegative shapes (concavity below 1, exact uniforms at 1 and 2, support-contact reductions above 1), scalar negative-shape fits and shape-only fits have conditional arithmetic certificates or structured stops. A distinct pair with all coefficients free has a closed-form certificate, and so has a held scale at which a uniform covers the sample. Other free-shape fits with free nuisance coordinates and negative-shape joint location-scale fits use uncertified profile searches. All-held evaluation is not counted as fitting certification.

</details>

### trgamma

[Transformed gamma](../univariateML-cpp/include/cppunivariate/distributions/trgamma/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| scale | shape1+shape2 | iff (Lean) | exact (Lean) | a.e. | ★★★ | implemented |
| shape1 | scale+shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape2 | scale+shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1 | shape2 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape2 | shape1 | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape1+shape2 | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape1+shape2 | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### triang

[Triangular](../univariateML-cpp/include/cppunivariate/distributions/triang/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | a+b+c | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a | b+c | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#triangular) | ★★★ | implemented |
| b | a+c | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#triangular) | ★★★ | implemented |
| c | a+b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+b | c | iff (Lean) | exact (Lean) | [settled by audit](research/evaluations/2026-12-21-uniqueness-audit.md#triangular) | ★★★ | implemented |
| a+c | b | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| b+c | a | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| a+b+c | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### unif

[Uniform](../univariateML-cpp/include/cppunivariate/distributions/unif/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | max+min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max | min | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| min | max | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| max+min | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### vg

[Variance-gamma](../univariateML-cpp/include/cppunivariate/distributions/vg/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-28-vg.md) · [Review 2](research/evaluations/2026-12-29-geometry-checks.md) · [Review 3](research/evaluations/2026-12-29-vg-location.md) · [Review 4](research/evaluations/2026-12-29-vg-uniqueness.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | alpha+beta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| alpha | beta+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| beta | alpha+lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| lambda | alpha+beta+mu | criterion | unbounded below one or concentration or one-sided limit | a.e. if attained for n > 6 | written | implemented |
| mu | alpha+beta+lambda | criterion | spike or concentration or gamma or normal limit | at most one finite maximum a.e. for n > 6 | written | implemented |
| alpha+beta | lambda+mu | unbounded | spike | no finite MLE | written | no-mle |
| alpha+lambda | beta+mu | criterion | pole | a.e. if attained for n > 4 | written | implemented |
| alpha+mu | beta+lambda | criterion | spike at hit | at most one finite maximum a.e. for n > 4 | written | implemented |
| beta+lambda | alpha+mu | criterion | pole or concentration | a.e. if attained for n > 4 except median interval at index one and zero tilt | written | implemented |
| beta+mu | alpha+lambda | criterion | spike or normal limit | at most one finite maximum a.e. for n > 4 | written | implemented |
| lambda+mu | alpha+beta | criterion | hit or concentration or one-sided limit | at most one finite maximum a.e. for n > 4 | written | implemented |
| alpha+beta+lambda | mu | criterion | pole | cusp criterion; quantile interval at one; unique above one | written | implemented |
| alpha+beta+mu | lambda | criterion | spike at hit | at most one finite maximum a.e. for n > 2 | written | implemented |
| alpha+lambda+mu | beta | criterion | infinite at singular hit | unique if attained | written | implemented |
| beta+lambda+mu | alpha | criterion | singular hit or concentration | unique if attained | written | implemented |
| alpha+beta+lambda+mu | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The unrestricted likelihood is unbounded. The tilt-only root and the fixed-rate Laplace location interval are exact reductions. With alpha or beta held and index strictly between one half and one, equal counts at two values give one or two maximizing points. For free alpha a monotone score determines the shared optimum. One-sided gamma and exponential limits have exact tests below. Other conditional fits use gamma and GIG moments and report numerical candidates explicitly.

</details>

### weibull

[Weibull](../univariateML-cpp/include/cppunivariate/distributions/weibull/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | scale+shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale | shape | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| shape | scale | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| scale+shape | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### yulesimon

[Yule--Simon](../univariateML-cpp/include/cppunivariate/distributions/yulesimon/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | rho | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| rho | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### zeta

[Zeta](../univariateML-cpp/include/cppunivariate/distributions/zeta/README.md) · Method certification **yes**

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | s | iff (Lean) | exact (Lean) | exact criterion | ★★★ | implemented |
| s | — | iff (Lean) | exact (Lean) | exact criterion | ★★★ | evaluation |

### zipfmand

[Zipf--Mandelbrot](../univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md) · Method certification **partial** · [Review 1](research/evaluations/2026-12-30-seven-families.md)

| Held | Free | Attainment | Failure | Uniqueness | Grade | Package |
|---|---|---|---|---|---|---|
| all free | N+s+v | criterion | geometric or first-rank limits and endpoint atoms | open for N >= 4; unique law at N = 3 | written | implemented |
| N | s+v | criterion | geometric or first-rank limits and endpoint atoms | open for N >= 4; unique law at N = 3 | written | implemented |
| s | N+v | criterion | uniform or first-rank limit | explicit tie; finite procedure | written | implemented |
| v | N+s | criterion | endpoint atoms | unique for N > 1 | written | implemented |
| N+s | v | criterion | uniform or first-rank limit | explicit tie; finite procedure | written | implemented |
| N+v | s | criterion | endpoint atoms | unique for N > 1 | written | implemented |
| s+v | N | always | none | unique | written | implemented |
| N+s+v | — | — | — | — | ungraded | evaluation |

<details>
<summary>Certification scope from the dossier</summary>

The conditional exponent follows a monotone score. The free shift search checks stationary points against both limiting profiles but can miss peaks.

</details>
