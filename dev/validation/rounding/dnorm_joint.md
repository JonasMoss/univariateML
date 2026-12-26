# Joint discretized normal rounding

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Arb verifier](dnorm_joint.py) · [Checks](check_dnorm_joint.py) ·
[Example records](dnorm_joint.jsonl)

The research verifier accepts nonempty samples of signed 64-bit Python
integers with both parameters free. Observation $k$ denotes the latent
normal cell $[k,k+1)$. A constant sample has a point mass limit and two
adjacent values have a shifted Bernoulli limit. Both suprema are unattained.
For range at least two, the
[real model proof](../../lean/UnivariateML/Family/Discrete3DNorm.lean)
establishes existence and uniqueness via `joint_range_criterion` and
strict concavity via `workingLogLik_strictConcave`.

## Witness and replay

Set $c=(\min k+\max k+1)/2$, $u=(c-\mu)/\sigma$ and $b=1/\sigma$.
For each cell use the two offsets $x=k-c$ and $y=k+1-c$.
Write $t_z=u+bz$, $v_z=(1,z)^T$. Arb computes the mass
$P=\Phi(t_y)-\Phi(t_x)$ by differencing complementary error functions,
switching to the upper tail for positive lower endpoints. For
$A_z=\phi(t_z)/P$ the score and negative Hessian per observation are

$$
g=A_y v_y-A_x v_x,\qquad
H=gg^T+t_y A_y v_yv_y^T-t_x A_x v_xv_x^T .
$$

Replay takes a dyadic point $(u,b)$ and uses coordinates $(u+s,b(1+r))$,
multiplying the second score component and the second Hessian row and
column by $b$. With $G,J$ the total score and negative Hessian in these
coordinates, take a dyadic approximate inverse $C$ of $J(0)$ and check
its determinant is positive. The mean value enclosure for $v+C G(v)$ on
a small square $D$ around zero is

$$
C G(0)+(I-C J(D))D .
$$

Strict inclusion inside $D$ gives a fixed point by Brouwer. It has
positive inverse scale and zero score, so strict concavity identifies
the joint MLE. Replay maps the image enclosure back to the public mean
and standard deviation and checks exact binary64 rounding cuts.

For frequencies symmetric under $k\mapsto 2c-1-k$, reflection leaves
the likelihood unchanged while sending $\mu$ to $2c-\mu$. Uniqueness
forces $\mu=c$. An exact rational nearest-even check then handles zero
and midpoint ties. Other unresolved cuts or failed inclusions can return
`inconclusive`. The numerical enclosure and replay code trust python-flint
and are outside the Lean proof.

## Reproduction

From this directory with python-flint and mpmath installed run

```sh
python3 -m unittest check_dnorm_joint
python3 check_dnorm_joint.py
```

The six tests include eleven replay records, five independent 256-bit
mpmath comparisons, both directions of a midpoint tie, full signed
64-bit range and tamper checks. The seeded campaign replays 113
certified fits and seven unattained samples.
