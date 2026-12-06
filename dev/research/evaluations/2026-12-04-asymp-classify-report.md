# TASK-659 — Classification of the 116 unknown estimable rows

2026-12-04. Predictions for ideal closed-model maximizers, not numerical fitter guarantees. All statuses remain none; localization, measurable attainment, uniform expansions and exact event transfer are separate obligations. Unknown is retained only where the local geometry or joint chart is unresolved.

## Row inventory

Original zero-based CSV data-row index identifies each row.

| Row | Family | Regime | Point | Local type | Predicted limit | Route | Effort |
|---:|---|---|---|---|---|---|---|
| 0 | bbinom | all free | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for alpha+beta | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 7 | bbinom | alpha | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for beta | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 16 | bbinom | beta | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for alpha | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 35 | betapr | all free | gamma [atlas limit 6] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 36 | betapr | all free | invgamma [atlas limit 7] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 42 | betapr | shape1 | exp [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 43 | betapr | shape1 | gamma [atlas limit 4] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 46 | betapr | shape2 | invexp [atlas limit 2] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 47 | betapr | shape2 | invgamma [atlas limit 5] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 64 | binom | all free | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for prob | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 69 | binom | prob | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; no continuous coordinate | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 78 | bnbinom | all free | nbinom [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging beta shape and NB mean and NB size (up to r/beta symmetry); information-metric projected Gaussian on one-sided cone | Face / confinement + local | L |
| 79 | bnbinom | all free | pois [atlas limit 2] | singular rank deficient | Prediction: candidate root-n mean and combined overdispersion projected Gaussian; uncertain separate inverse-shape rates; zero-mean subcase atom exact | Face / singular multi-path cone | L |
| 82 | bnbinom | alpha | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 84 | bnbinom | alpha+beta | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 87 | bnbinom | alpha+size | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 89 | bnbinom | beta | nbinom [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging beta shape and NB mean; information-metric projected Gaussian on one-sided cone | Face / confinement + local | L |
| 90 | bnbinom | beta | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 92 | bnbinom | beta+size | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 94 | bnbinom | size | nbinom [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging beta shape and NB mean; information-metric projected Gaussian on one-sided cone | Face / confinement + local | L |
| 95 | bnbinom | size | pois [atlas limit 3] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 112 | cmb | all free | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for nu+prob | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 119 | cmb | nu | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for prob | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 120 | cmb | nu | cmp [atlas limit 1] | face-finite-information | Prediction: root-n in lambda and 1/size; information-metric projected Gaussian on one-sided cone | Face / confinement + local | L |
| 125 | cmb | nu+prob | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; no continuous coordinate | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 134 | cmb | prob | interior | lattice-cell | Prediction: size exact on full-support occupancy plus uniform strict likelihood-gap event; root-n Gaussian inverse conditional information for nu | Lattice / finite-prefix Wald + uniform tail exclusion | L |
| 166 | dblpareto | all free | pareto [atlas limit 1] | support-change | Prediction: candidate n inverse diverging rate/power and log endpoint; root-n surviving exponent/rate if free; edge PPP argmax uncertain | Endpoint/Edge + smoothing argmax | L |
| 167 | dblpareto | all free | power [atlas limit 2] | support-change | Prediction: candidate n inverse diverging rate/power and log endpoint; root-n surviving exponent/rate if free; edge PPP argmax uncertain | Endpoint/Edge + smoothing argmax | L |
| 169 | dblpareto | left_rate | power [atlas limit 2] | support-change | Prediction: candidate n inverse diverging rate/power and log endpoint; root-n surviving exponent/rate if free; edge PPP argmax uncertain | Endpoint/Edge + smoothing argmax | L |
| 174 | dblpareto | right_rate | pareto [atlas limit 1] | support-change | Prediction: candidate n inverse diverging rate/power and log endpoint; root-n surviving exponent/rate if free; edge PPP argmax uncertain | Endpoint/Edge + smoothing argmax | L |
| 185 | dlaplace | all free | interior | lattice-cell | Prediction: location exact when empirical CDF strictly crosses 1/2 there; root-n scale Gaussian inverse information | Lattice / monotone crossing + delta method | S |
| 190 | dlaplace | scale | interior | lattice-cell | Prediction: location exact when empirical CDF strictly crosses 1/2 there | Lattice / monotone crossing + delta method | S |
| 198 | dunif | all free | interior | lattice-cell | Prediction: free endpoints exact on occupancy of corresponding true endpoints; exponentially small error | Lattice/ExactInterval | S |
| 200 | dunif | max | interior | lattice-cell | Prediction: free endpoints exact on occupancy of corresponding true endpoints; exponentially small error | Lattice/ExactInterval | S |
| 203 | dunif | min | interior | lattice-cell | Prediction: free endpoints exact on occupancy of corresponding true endpoints; exponentially small error | Lattice/ExactInterval | S |
| 215 | emg | all free | norm [atlas limit 1] | singular rank 2/3 | Prediction: root-n centered mean and SD; n^(1/6) /lambda cube-root of positive-part Gaussian; direct mu n^(1/6), sigma n^(1/3) via centering corrections | Singular / Face + Chaining/Shell | L |
| 227 | expweibull | all free | invweibull [atlas limit 4] | face-finite-information | Prediction: root-n in 1/log(exponent), k, log(s); information-metric projected Gaussian on one-sided cone | Face / confinement + local | L |
| 253 | fpareto | min | shifted trgamma; subtract min before fitting [atlas limit 4] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 254 | fpareto | min | shifted invtrgamma; subtract min before fitting [atlas limit 5] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 255 | fpareto | min | shifted lnorm; subtract min before fitting [atlas limit 6] | singular rank deficient (cusp) | Prediction: candidate root-n log-location/log-SD/skewness/excess kurtosis projected Gaussian; uncertain individual inverse beta-shape and power rates | Singular / multi-path cone + shell | L |
| 262 | fpareto | min+shape1 | invweibull [atlas limit 2] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 265 | fpareto | min+shape3 | weibull [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 312 | frechet | all free | gumbel [atlas limit 3] | face-finite-information | Prediction: root-n in b=mu+sigma, a=sigma/lambda, 1/lambda; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 324 | gb2 | all free | trgamma [atlas limit 4] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 325 | gb2 | all free | invtrgamma [atlas limit 5] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 326 | gb2 | all free | lnorm [atlas limit 6] | singular rank deficient (cusp) | Prediction: candidate root-n log-location/log-SD/skewness/excess kurtosis projected Gaussian; uncertain individual inverse beta-shape and power rates | Singular / multi-path cone + shell | L |
| 334 | gb2 | shape1 | invweibull [atlas limit 2] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 337 | gb2 | shape3 | weibull [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 368 | genbeta | scale | lgamma [atlas limit 2] | singular rank deficient | Prediction: root-n effective rate and free q; n^(1/4) a with square-root of projected Gaussian magnitude for q!=1; q=1 ridge, separate rate uncertain | Singular / Face + shell | L |
| 375 | genbeta | scale+shape2 | lgamma [atlas limit 2] | singular rank deficient | Prediction: root-n effective rate and free q; n^(1/4) a with square-root of projected Gaussian magnitude for q!=1; q=1 ridge, separate rate uncertain | Singular / Face + shell | L |
| 420 | gev | mu | held-minimum half tie [atlas limit 1] | incompatible | Prediction: no dominated truth for this likelihood trace | closure compatibility | S |
| 428 | gompertz | all free | exp [atlas limit 3] | face-finite-information | Prediction: root-n in b and a; information-metric projected Gaussian on one-sided cone | Face / confinement + local | S |
| 430 | gompertz | a | exp [atlas limit 2] | face-finite-information | Prediction: root-n in b; information-metric projected Gaussian on one-sided cone | Face / confinement + local | S |
| 465 | ht | all free | hnorm [atlas limit 1] | support-change | Prediction: n endpoint exponential; root-n scale and inverse df projected Gaussian, independent of endpoint (candidate) | Endpoint/Jump + Face/StudentT | M |
| 474 | huber | all free | norm [atlas limit 2] | unknown | Prediction: uncertain tuning rate/law; candidate Hellinger scale n*phi(epsilon)/epsilon^5=O(1), root-n center/scale not yet transferred | New rare-tail experiment + confinement | L |
| 475 | huber | all free | laplace [atlas limit 3] | singular rank deficient | Prediction: candidate n^(1/3) epsilon^2, n^(1/6) epsilon; root-n location and Laplace scale; shrinking-window Gaussian process argmax uncertain | New shrinking-window process + nonsmooth nuisance | L |
| 482 | hyper | all free | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 483 | hyper | all free | binomial large population face | unknown | Prediction: uncertain mesh-dependent argmax; candidate root-n 1/N and success proportion; fixed or identified finite draw count exact on strict cell-gap event; N not finite at truth | Face / new coupled integer-mesh limit | L |
| 484 | hyper | all free | Poisson jointly growing designs | unknown | Prediction: uncertain coupled Poisson corner; candidate root-n mean and combined inverse draw/success counts; separate population and count rates not identified by leading correction | Face / new coupled integer-mesh limit | L |
| 485 | hyper | N | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 486 | hyper | N+k | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 487 | hyper | N+m | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 488 | hyper | k | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 489 | hyper | k | binomial large population face | unknown | Prediction: uncertain mesh-dependent argmax; candidate root-n 1/N and success proportion; fixed or identified finite draw count exact on strict cell-gap event; N not finite at truth | Face / new coupled integer-mesh limit | L |
| 490 | hyper | k+m | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 492 | hyper | m | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 493 | hyper | m | binomial large population face | unknown | Prediction: uncertain mesh-dependent argmax; candidate root-n 1/N and success proportion; fixed or identified finite draw count exact on strict cell-gap event; N not finite at truth | Face / new coupled integer-mesh limit | L |
| 496 | invburr | all free | power [atlas limit 4] | support-change | Prediction: candidate n inverse diverging rate/power and log endpoint; root-n surviving exponent/rate if free; edge PPP argmax uncertain | Endpoint/Edge + smoothing argmax | L |
| 498 | invburr | scale | power [atlas limit 5] | support-change | Prediction: exact face on all observations below held scale; root-n power exponent Gaussian | Endpoint + ExpFamily / exact face | S |
| 521 | invpareto | all free | invexp [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 526 | invtrgamma | all free | lnorm [atlas limit 3] | face-finite-information | Prediction: root-n in log-location, log-SD, 1/sqrt(gamma shape); information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 599 | nhyper | all free | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 600 | nhyper | all free | shifted negative-binomial large population face | unknown | Prediction: candidate root-n 1/m and m/N in shifted NB chart; r exact if strict tail/cell gap (or held); mesh-dependent argmax uncertain; N,m diverge | Face / new coupled integer-mesh limit | L |
| 601 | nhyper | N | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 602 | nhyper | N+m | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 603 | nhyper | N+r | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 604 | nhyper | m | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 605 | nhyper | m+r | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / finite-grid KL separation | S |
| 606 | nhyper | r | interior | lattice-cell | Prediction: integer cell/class exact on full-support occupancy and strict likelihood-gap event; no Gaussian coordinates | Lattice / uniform tail exclusion | L |
| 607 | nhyper | r | shifted negative-binomial large population face | unknown | Prediction: candidate root-n 1/m and m/N in shifted NB chart; r exact if strict tail/cell gap (or held); mesh-dependent argmax uncertain; N,m diverge | Face / new coupled integer-mesh limit | L |
| 612 | nig | all free | skew-Cauchy sides | support-change | Prediction: candidate n^2 tempering rate, argmax of C sqrt(h)-h S (positive 1/2-stable S); root-n tangential finite side coordinates candidate; joint transfer uncertain | New heavy-tail stable experiment + confinement | L |
| 613 | nig | all free | oriented Levy rate-zero corner | support-change | Prediction: candidate n^2 tempering rate, argmax of C sqrt(h)-h S (positive 1/2-stable S); uncertain noise and endpoint rates | New heavy-tail stable experiment + confinement | L |
| 617 | nig | beta+mu | skew-Cauchy sides | support-change | Prediction: candidate n^2 tempering rate, argmax of C sqrt(h)-h S (positive 1/2-stable S); root-n tangential finite side coordinates candidate; joint transfer uncertain | New heavy-tail stable experiment + confinement | L |
| 618 | nig | beta+mu | oriented Levy rate-zero corner | incompatible | Prediction: no compatible Levy truth with finite held beta; no MLE limit | closure compatibility | S |
| 622 | nig | mu | skew-Cauchy sides | support-change | Prediction: candidate n^2 tempering rate, argmax of C sqrt(h)-h S (positive 1/2-stable S); root-n tangential finite side coordinates candidate; joint transfer uncertain | New heavy-tail stable experiment + confinement | L |
| 623 | nig | mu | oriented Levy rate-zero corner | support-change | Prediction: candidate n^2 tempering rate, argmax of C sqrt(h)-h S (positive 1/2-stable S); uncertain noise and endpoint rates | New heavy-tail stable experiment + confinement | L |
| 677 | pareto2 | min | shifted exp; subtract min before fitting [atlas limit 1] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 704 | pareto4 | min | shifted weibull; subtract min before fitting [atlas limit 3] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 715 | pareto4 | min+shape2 | shifted weibull; subtract min before fitting [atlas limit 3] | face-finite-information | Prediction: root-n in inverse diverging shape and surviving free scale/shape coordinates; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 748 | pig | all free | pois [atlas limit 1] | face-finite-information | Prediction: root-n in 1/shape and mean; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 751 | pig | mean | pois [atlas limit 1] | face-finite-information | Prediction: root-n in 1/shape; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 755 | pig | shape | pois [atlas limit 2] | support-change | Prediction: displayed path: exact zero law, n times leakage probability (Poisson rare count under alternatives); coefficient rates uncertain for multiple free paths | Lattice/Atom + RareCount | M |
| 862 | sn | all free | hnorm [atlas limit 1] | support-change | Prediction: candidate n in edge displacement and 1/\|alpha\|; root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 875 | snorm | all free | hnorm [atlas limit 2] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 885 | sstd | all free | hnorm [atlas limit 56] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 891 | sstd | mean | hnorm [atlas limit 1] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 892 | sstd | mean | snorm [atlas limit 9] | face-finite-information | Prediction: root-n in 1/nu, sd, xi; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 894 | sstd | mean | ht [atlas limit 11] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 896 | sstd | mean+nu | ht [atlas limit 33] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 898 | sstd | mean+nu+sd | ht [atlas limit 46] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 902 | sstd | mean+sd | hnorm [atlas limit 5] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 903 | sstd | mean+sd | snorm [atlas limit 28] | face-finite-information | Prediction: root-n in 1/nu, xi; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 904 | sstd | mean+sd | ht [atlas limit 29] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 907 | sstd | mean+sd+xi | snorm [atlas limit 50] | face-finite-information | Prediction: root-n in 1/nu; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 910 | sstd | mean+xi | snorm [atlas limit 37] | face-finite-information | Prediction: root-n in 1/nu, sd; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 913 | sstd | nu | ht [atlas limit 20] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 915 | sstd | nu+sd | ht [atlas limit 39] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 918 | sstd | sd | hnorm [atlas limit 3] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 919 | sstd | sd | snorm [atlas limit 15] | face-finite-information | Prediction: root-n in mean, 1/nu, xi; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 920 | sstd | sd | ht [atlas limit 16] | support-change | Prediction: candidate n in edge displacement and min(xi^2,xi^-2); root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 923 | sstd | sd+xi | snorm [atlas limit 43] | face-finite-information | Prediction: root-n in mean, 1/nu; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 926 | sstd | xi | snorm [atlas limit 24] | face-finite-information | Prediction: root-n in mean, 1/nu, sd; information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |
| 929 | st | all free | sn [atlas limit 1] | face-finite-information | Prediction: nonzero skew: root-n inverse df and location/scale/skew projected Gaussian; symmetry: uncertain coupled singular rates | Face + Singular/Shell | L |
| 930 | st | all free | ht [atlas limit 2] | support-change | Prediction: candidate n in edge displacement and 1/\|alpha\|; root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 932 | st | all free | hnorm [atlas limit 4] | support-change | Prediction: candidate n in edge displacement and 1/\|alpha\|; root-n identified surviving bulk shape/scale when independently free; Poisson edge argmax; exact joint law uncertain under holds | Endpoint/Edge + new smoothing-layer argmax | L |
| 985 | trgamma | all free | lnorm [atlas limit 3] | face-finite-information | Prediction: root-n in log-location, log-SD, 1/sqrt(gamma shape); information-metric projected Gaussian on one-sided cone | Face / confinement + local | M |

## Mechanisms and derivations

### Finite-size cells (9 rows)

Rows: 0, 7, 16, 64, 69, 112, 119, 125, 134.

Condition on the true integer size. For finite positive pmfs the covariance of the conditional scores is the information; the first two factorial moments identify beta-binomial shapes, and log odds and log binomial coefficient are independent statistics for CMB at size >=2. Binomial uses its count statistic. Observing both support ends rules out smaller sizes, not larger ones; different larger sizes have positive KL gap only after excluding boundary approximations. In particular CMB can approach a uniform or adjacent-cell law at some extreme parameters; a uniform tail gap must be proved at the stated truth. Exact recovery is conditional on strict separation, not just observing the maximum.

### Finite population cells (14 rows)

Rows: 482, 485, 486, 487, 488, 490, 492, 599, 601, 602, 603, 604, 605, 606.

Hypergeometric is invariant under exchanging m and k. Its support endpoints and mean mk/N, with factorial-moment ratio E[X(X-1)]/E[X]=(m-1)(k-1)/(N-1), constrain the cell; binary support can have additional aliases. Negative hypergeometric is r plus a beta-binomial with size N-m, shapes r and m-r+1; the minimum identifies r, maximum identifies N-m+r, and mean identifies m when nondegenerate. On a finite parameter grid, empirical probabilities converge and KL separates all distinct laws; for growing grids the atlas tail bounds need uniform population gaps. Degenerate laws are not claimed identifiable.

### Population faces (6 rows)

Rows: 483, 484, 489, 493, 600, 607.

For a binomial limit with fixed residual draw count d, factorial moments are (d)_j (m)_j/(N)_j. With p=m/N, the first correction to p^j is -j(j-1)p^(j-1)(1-p)/(2N). This gives a finite-support quadratic score independent of the mean score for d>=2. But rational p=m/N imposes a coupled mesh: at root-n N, rounding m gives a root-n-scale error, so a full continuous cone cannot be asserted without a mesh-density proof. The Poisson corner has two inverse counts and cancellation/alias issues. Negative hypergeometric has beta-binomial representation above; fixed r, growing m and N yield shifted NB with finite correction in 1/m, but coupled integer mesh again matters.

### Exact integer median and extrema (5 rows)

Rows: 185, 190, 198, 200, 203.

For discrete Laplace P(X<=mu-1)=b/(1+b)<1/2<P(X<=mu); both strict inequalities eventually hold empirically by LLN, forcing the unique integer median. For scale, E|X-mu|=2b/(1-b^2), derivative 2(1+b^2)/(1-b^2)^2>0; delta method yields inverse information. Discrete uniform endpoints equal sample extremes; probability both endpoints observed is at least 1-2(1-1/d)^n for d support cells.

### Beta-prime and powered gamma faces (18 rows)

Rows: 35, 36, 42, 43, 46, 47, 253, 254, 262, 265, 324, 325, 334, 337, 677, 704, 715, 521.

Write Y=(X/b0)^a with q=1/t, scale b=b0 q^(1/a). Its density is proportional to y^(p-1)(1+t y)^(-1/t-p). At t=0 the gamma score is y^2/2-p y+p(p-1)/2 (normalization from gamma-ratio expansion); it has mean zero and a quadratic term independent of log y and y. When power free, the added score contains y log y and log y and is also independent. All gamma polynomial/log moments exist; reciprocity and fixed translation preserve likelihood. Held shape p=1 yields the Weibull/exponential special case. This yields a single half-line transverse direction and free face coordinates. Uniform square-root-density remainder still needs a tail bound.

### Gamma lognormal face (4 rows)

Rows: 526, 985, 255, 326.

For log X=log b+log G_k /a, standardize log G_k using digamma and trigamma. Its third standardized cumulant psi2(k)/psi1(k)^(3/2) ~ -1/sqrt(k). The first density correction is -H3(z)/(6sqrt(k)), independent of H1,H2. Thus t=1/sqrt(k)>=0 is the transverse chart; reflection reverses the sign. GB2 has two log-gamma components: skewness is the difference of third cumulants divided by variance^(3/2); excess kurtosis is the sum of fourth cumulants divided by variance squared, positive. At equal shapes skew cancels; kurtosis is order 1/K. Distinct paths have different relative skew and kurtosis, so the individual shape rates need joint tangent analysis.

### Log-gamma held endpoint (2 rows)

Rows: 368, 375.

Y=-log(X/b) has kernel exp(-lambda*y)(1-exp(-a*y))^(q-1), lambda=pa. Expanding log((1-exp(-ay))/(ay))=-ay/2+a^2y^2/24+O(a^4y^4), the linear term is absorbed by rate lambda+(q-1)a/2. The first identifiable transverse score is proportional to (q-1)y^2 after centering and projecting off rate and shape. Gamma moments finite. At q=1 the density is exponential for all a: exact ridge; when q free near one the rank changes and this expansion alone does not resolve the experiment.

### Poisson and NB dispersion (7 rows)

Rows: 120, 748, 751, 78, 89, 94, 79.

PIG is a Poisson mixture: Var(mixing mean)=mu^3/lambda and higher cumulants are higher powers of 1/lambda. Its first score in inverse concentration is mu^3/2 times p_mu second derivative divided by p_mu, a quadratic Charlier polynomial orthogonal to the mean. CMB fixed positive nu has weights lambda^x/(x!)^nu times product_(j<x)(1-j/N)^nu; score -nu*x(x-1)/2 centered, independent of x. Inverse integer size has gaps O(1/N^2), negligible at root-n scale, unlike joint proportion meshes. This is the atlas infinite-size idealization; the literal CMB dossier cap 10^7 would make that truth incompatible with the capped parameter space. Beta-NB has mixing odds beta-prime(beta,alpha); expanding around fixed r and NB odds gives a quadratic in x from the gamma ratios, independent of the NB mean score; with r free the size score grows logarithmically, hence still independent. Symmetry r<->beta makes two all-free face representations. At the Poisson corner the leading overdispersion combines inverse r, inverse beta and inverse alpha: individual paths must not be inferred from one dispersion score.

### Zero atoms mislabeled Poisson (7 rows)

Rows: 82, 84, 87, 90, 92, 95, 755.

For beta-NB, E[X]=r beta/(alpha-1) when alpha>1; if r or beta tends to zero with other parameters fixed, P(X=0)=B(alpha+r,beta)/B(alpha,beta) tends to one (even without finite mean). For alpha->infinity with r,beta held, leakage is ~r beta/alpha. For r->0 or beta->0 the beta-function derivative gives positive linear leakage. PIG mean->0 implies P(X>0)<=mu. All-zero samples have likelihood supremum one; multiple paths may tie, so individual free coefficients cannot be recovered. A nonzero Poisson limit requires additional coordinated divergence, not the displayed atom path.

### Normal and Gumbel smoothing (2 rows)

Rows: 215, 312.

EMG with t=1/lambda has mean mu+t, variance sigma^2+t^2, standardized third cumulant 2t^3/(sigma^2+t^2)^(3/2). H3 gives first transverse density score; centered mean and variance remove lower orders. Frechet CDF in b=mu+sigma, a=sigma/lambda, t=1/lambda chart is exp(-(1+t z)^(-1/t)), z=(x-b)/a. Expansion -log(1+tz)/t=-z+t z^2/2+O(t^2); density score contains z^2(1-exp(-z))/2-z, independent of location/scale scores; Gumbel moments including exponential weighting finite.

### Exponentiated Weibull (1 rows)

Rows: 227.

Let L=log c, k=bL, s=scale*L^(1/b). Then (x/scale)^b=L exp(k log(x/s)/L)=L+k log(x/s)+k^2 log(x/s)^2/(2L)+... . The limiting CDF is exp(-(x/s)^(-k)), with correction proportional to log(x/s)^2/L; the score is independent of scale and shape scores by its quadratic log term. Inverse-Weibull log coordinates have Gumbel tails, allowing polynomial and exponential-weight moments.

### Gompertz exponential (2 rows)

Rows: 428, 430.

At b=0 the log density score is x-a*x^2/2, centered under Exp(a); the rate score 1/a-x is independent. Finite moments give nonsingular information; held a has a single score; the dossier gives an exact score-sign boundary test.

### Half-t normal (1 rows)

Rows: 465.

For t=1/nu at the half-normal, the Student log-density expansion has quartic term z^4/4 and lower-order terms; scale score quadratic, endpoint score linear plus support jump. Endpoint mass is linear, so rate n for free endpoint; nuisance scores root-n, with projected half-line for inverse df. Marked-window independence can separate extremes from bulk. Standardized reported coordinates must be obtained by chart transformation.

### One-sided smoothing edges (15 rows)

Rows: 862, 875, 885, 891, 894, 896, 898, 902, 904, 913, 915, 918, 920, 930, 932.

For two-piece models with skew xi->infinity, the short-side width relative to long side is w=xi^-2; normalization gives short-side probability w/(1+w). Half-normal/half-t truth has positive edge density; endpoint displacement and w have Hellinger-squared cost of order their size. At held mean or SD, moment-standardization moves the endpoint; when both held this may tie endpoint motion to df and w, so separate unconstrained n/root-n results cannot be asserted. For skew-normal and skew-t, a boundary layer has width 1/alpha; its mass on forbidden side is order 1/alpha (integrating the skewing CDF near the join; skew-t tail also needs control). The limiting experiment includes a marked Poisson point process in the edge layer, not simply a sample minimum.

### Student skew normal faces (8 rows)

Rows: 892, 903, 907, 910, 919, 923, 926, 929.

In a two-piece chart with location at the join and separate scales, the t->normal expansion has a quartic term on each side in standardized residuals. The join/scale/skew scores are linear or piecewise quadratic; hence quartic coefficient cannot be absorbed. At finite skew, moment-standardization is a smooth change of coordinates, so restrictions of mean/SD remain smooth independent tangent functions. In Azzalini skew-t the skew-normal base is singular at alpha=0 (location/skew collinear), so the face is regular only at nonzero skew; t correction still contains a quartic normal term there.

### Two-sided exponential and power edges (6 rows)

Rows: 166, 167, 169, 174, 496, 498.

On log scale, double Pareto is asymmetric Laplace with left rate A and right rate B. As A->infinity, left mass B/(A+B)~B/A, and endpoint shift changes support mass linearly. Thus n in inverse disappearing rate and log kink; surviving rate root-n, edge-layer PPP. Inverse Burr with c->infinity and kc=r has CDF (1+(s/x)^c)^(-r/c), so log x near log s has layer width 1/c and probability O(1/c); log-density away from endpoint reduces to power. Held scale removes endpoint movement: all observations below it imply exact power face by dossier; power exponent has root-n Gaussian limit.

### Huber extreme tuning (2 rows)

Rows: 474, 475.

At the Laplace limit use b=sigma/epsilon, w=epsilon^2; quadratic core width bw. Relative to Laplace the unnormalized log-density perturbation inside |z|<w is -(w-|z|)^2/(2w), after subtracting the common w/2 correction. Its amplitude O(w), mass O(w), squared Hellinger order w^3; outside only a normalization change O(w^2). Thus n^(1/3) w and n^(1/6) epsilon are candidate scales, with a shrinking-window Gaussian process rather than a fixed Fisher score. Normal limit modifies only tails |z|>epsilon: log ratio (|z|-epsilon)^2/2 before normalizing, Hellinger squared of order phi(epsilon)/epsilon^5 by integrating normal excess ~1/epsilon. Moving extreme tail experiment requires separate stochastic analysis.

### NIG tempered heavy-tail faces (6 rows)

Rows: 612, 617, 622, 613, 618, 623.

At skew-Cauchy side set t=alpha-|beta|. Density is modified by exp(-t y+delta sqrt(2 alpha t)+O(t)), y oriented displacement, plus smooth nuisance changes. Tail is proportional to y^-3/2, so sums scale n^2, with positive 1/2-stable limit S. Balancing n sqrt(t) and t*n^2 gives n^2 t, candidate argmax delta^2 alpha/(2 S^2) with nuisance fixed. Levy corner has same tail with normalization sqrt(2ht), h=alpha delta^2; same rate-zero prediction but additional noise/endpoint chart required. Held finite beta cannot reach Levy because alpha and |beta| must diverge together. Skew-Cauchy finite beta!=0 can reach side alpha=|beta|; beta=0 gives Cauchy instead. The earlier NIG report proves strict inward improvement, so no exact rate-zero face selection in compatible masks.

### Non-law trace (1 rows)

Rows: 420.

The GEV held-minimum half tie is a sample-dependent likelihood trace, with scale tending to zero at fixed location and shape 1. The law concentrates at the held location; the trace itself is not a continuous truth density. The continuous model has no dominated point-mass truth for this regime. No ordinary MLE asymptotics can be assigned.

## Whole-map counts

| Local type | Estimable | Including evaluation-only |
|---|---:|---:|
| face-finite-information | 67 | 67 |
| incompatible | 2 | 2 |
| lattice-cell | 28 | 28 |
| nonsmooth-DQM | 25 | 25 |
| regular | 396 | 396 |
| singular | 53 | 53 |
| support-change | 375 | 375 |
| unknown | 7 | 79 |

## Ranked next Lean targets

1. Exact integer medians and extrema (5 rows, S): strict CDF crossing and ExactInterval; add scalar delta method for dlaplace.
2. Gompertz exponential (2 rows, S): score polynomial, exact sign criterion, Face machinery.
3. Finite population finite-grid masks (S): finite KL gap on identified equivalence classes; treat aliases explicitly.
4. Held-scale inverse Burr power (1 row, S): exact face event and exponential transformation.
5. Beta-prime/powered gamma faces (17 rows, M): common gamma-ratio expansion and tail envelope; apply reciprocal and translation transfer.
6. Two-piece Student normal faces (7 rows, M): shared quartic score, smooth moment chart and held restriction.
7. Poisson dispersion (M/L): PIG and CMB first, then NB and coupled integer grids.
8. Atom paths (7 rows, M): classify compatible paths and apply Lattice/RareCount rather than Gaussian face.
9. Remaining L work: smoothing edges, multi-path cusps, heavy-tail NIG, Huber and population meshes.

## Evidence and checks

Sources: [coverage conventions](../asymptotics-coverage/README.md), [existence atlas](../existence-atlas/atlas.csv), [DQM A](2026-11-04-dqm-a-data/classification.csv), [DQM B](2026-11-04-dqm-b-data/classification.csv), [DQM C](2026-11-04-dqm-c-data/classification.csv), family dossiers named by the CSV evidence column, and the [pointwise programme](../../roadmap/2026-11-30-pointwise-asymptotics.md). Existing routes: [atoms](2026-12-02-asymp-atoms-report.md), [edge](2026-12-02-asymp-edge-report.md), [confinement](2026-12-02-asymp-confine-report.md), [chaining](2026-12-02-asymp-chaining-report.md), [Student face](2026-12-02-asymp-tface-report.md), [NB face](2026-12-02-asymp-nbface-report.md), [monotone](2026-12-02-asymp-monotone-report.md), [NIG](2026-11-30-nig-math-report.md). Additional route context: [mixed jump laws](2026-12-02-asymp-jumpjoint-report.md), [equivariance and crossing](2026-12-02-asymp-monotone-report.md), [critical edges](2026-12-03-asymp-gevcrit-report.md), [pivot transfer](2026-12-03-asymp-pivot-report.md), and [triangular face](2026-12-03-asymp-rtri-report.md). The last establishes a particular edge argmax, not a general smoothing-layer argmax. No status fields changed. The README counts were recomputed from the actual CSV (its previous counts were stale): 852 none, 91 lean, 8 written, 2 lean-conditional among estimable rows; 924 none including evaluation-only rows. The previous local type counts were also stale by two rows between regular and support-change. No builds or external searches. Byte-for-byte unchanged outside the 116 selected data lines; CSV round-trip and LF verified.
