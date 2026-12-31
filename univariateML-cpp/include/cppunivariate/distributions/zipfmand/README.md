---
id: zipfmand
name: Zipf--Mandelbrot
summary: A shifted power law on a finite list of ranks with either sign of the exponent.
support: {type: integer, lower: 1, upper: 'N', closed: [true, true]}
params:
- {name: 'N', symbol: 'N', role: design, domain: '[1, 2147483647]', simulate: 32, integer: true, kind: design}
- {name: s, symbol: 's', role: shape, domain: '(-inf, inf)', simulate: 1.8, kind: regular}
- {name: v, symbol: 'v', role: shift, domain: '(-1, inf)', simulate: 1.5, kind: regular}
r:
  density: dzipfmand
  sampler: rzipfmand
  control:
    'N': Number of ranks. Supply a positive integer or NULL to estimate it by the sample maximum.
    s: Real exponent to hold fixed, or NULL to estimate.
    v: Shift greater than minus one to hold fixed, or NULL to estimate.
    tol: Relative coefficient accuracy, with unit scale near zero.
    iterlim: Maximum intervals in the shift scan and maximum iterations per solve, capped at 100000.
fit_args: {'N': 32}
log_density: '-s*log(x+v)-log(Sum((k+v)**(-s),(k,1,N)))'
holds: []
inference_numeric:
- regime: all masks
  available: false
  condition: 'Finite exponent, positive number of ranks and admissible shift.'
  reason: The fitted model has no validated covariance implementation.
  classification: univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details
regularity:
- regime: estimated support
  when: 'free(N)'
  affects: ['N']
  reason: the support endpoint is a discrete parameter
  source: univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details
- regime: redundant coordinates
  when: '(N == 1 && (free(s) || free(v))) || (N == 2 && free(s) && free(v)) || (s == 0 && free(v))'
  reason: the free score vector has deficient rank
  source: univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details
classification: specialist
classification_reason: Used for ranked abundance and word frequencies.
group: discrete heavy-tailed
construction: [generalisation]
areas: [rank-frequency, counts and ecology]
relations: {}
fit:
  method: profile-search
  certified: 'partial'
  note: >-
    The conditional exponent follows a monotone score. The free shift search
    checks stationary points against both limiting profiles but can miss peaks.
limits:
- name: endpoint point mass
  status: PointMass
  message: point mass
  when: 'The power diverges, or the shift tends to minus one with fixed positive exponent.'
  detect: 'The data equal an accessible extreme and the support has at least two ranks.'
  firmness: proved
  detect_firmness: proved
  proof: ['univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details']
  detect_proof: ['univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details']
- name: finite geometric or first-rank boundary
  status: FaceUnresolved
  when: 'The shift tends to infinity or minus one.'
  detect: 'No resolved interior maximum beats both limiting profiles. A missed finite maximum remains possible.'
  firmness: proved
  detect_firmness: numerical
  proof: ['univariateML-cpp/include/cppunivariate/distributions/zipfmand/README.md#details']
existence:
  uniqueness: unknown
  statement: >-
    A free support endpoint equals the largest observed rank whenever a maximum
    exists. With shift held and at least two ranks, a free exponent has a unique
    solution except when all observations equal the same endpoint. With the
    exponent held, some samples have two global shifts at a particular held
    value. With both free, an attained law is unique for three ranks and
    uniqueness is open for four or more.
  reason: >-
    Increasing the endpoint increases the normalizer at fixed coefficients.
    The exponent score decreases strictly. The free shift profile can
    approach other laws at either end.
examples: |
  x <- c(1, 1, 1, 1, 1, 2, 2, 2, 3, 4, 5, 6, 7)
  mlzipfmand(x, N = 7, v = 0.5)
  mlzipfmand(x, N = NULL, v = 0)
---

Zipf--Mandelbrot assigns mass proportional to $(k+v)^{-s}$ on ranks one through
$N$. The shift changes the relative weight of the first few ranks.

## Details

The conventional decreasing profile has $s>0$. Every real exponent and
$v>-1$ define a proper finite law. Zero shift gives a finite Zipf law and
zero exponent gives the discrete uniform. A free $N$ equals the sample
maximum because each extra rank strictly increases the normalizer. Its
integer lattice precludes ordinary normal inference for that coefficient.

With known shift, the mean log shifted rank is strictly decreasing in the
exponent for $N>1$ with derivative equal to minus its variance. The two
endpoint point masses arise as the exponent tends to either infinity.
As $v$ tends to minus one a fixed positive exponent gives a point mass at
one. At a fixed negative exponent the first rank vanishes, leaving weights
$(k-1)^{-s}$ on the remaining ranks. With two ranks this concentrates at two.
When the exponent tends to zero jointly with $v$ tending to minus one,
the first mass can be arbitrary and the remaining ranks are equiprobable.
These limits follow by dividing each weight by the second weight.

As $v$ grows, a finite limit of $s/(1+v)$ gives a finite geometric law
with either orientation, including uniform when the exponent is held.
Diverging ratios give endpoint atoms. The fit compares the best detected
peak with both limiting profiles. It scans the logarithm of $1+v$ in steps
at most one half from $-26$ to $\log N+19$, refines positive-to-negative
score crossings and checks profile curvature and coefficient error. This
search can miss peaks. Its interior estimates carry a false certification
flag. An undecided comparison stops the fit.

At $N=1$ all regular coefficients are unidentified. At $s=0$ every shift
gives the same law. The returned maximizing box records such flat directions.
A further flat case has $s=-1$ held, an odd $N\geq3$ held and every observation
at the middle rank. Every shift is then a maximizer although the laws differ
([proof](../../../../../dev/research/seven-families/zipfmand-uniqueness.md#finite-procedure)).
The fit reports this case as unresolved.
At $N=2$ with both coefficients free and unequal positive frequencies
$n_1,n_2$, the maximizing curve satisfies
$s\log((v+2)/(v+1))=\log(n_1/n_2)$. The fit returns this curve as a
`two_rank_odds` relation with the exact frequency ratio and uses $v=0$
for its representative.
Holding the shift selects its unique corresponding exponent.
