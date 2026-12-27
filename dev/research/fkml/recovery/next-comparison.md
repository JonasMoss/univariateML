# A common comparison at the fast end for the four triples and full fit (#114)

This is a working derivation, pending Lean verification. Orient the fast end
to the left, with shape t in (1/2,1) and opposite r in [-1,1/2).
For a normalized gap g at truth and outward shift m in units σ/t, put
a=t+x, c=r+w, y=log(σ'/σ). The chart holding the displaced endpoint fixed is
(μ'−μ)/σ=exp(y)/a−(1+m)/t. Use y=log(1+m)+log(a/t) if location is held.
Set any held shape increment or held log scale to zero. This gives the five
remaining fits with one m coordinate and free central vector z.

In every case the fitted normalized gap is v=(a/t) exp(−y)(g+m). Put
F(c,p)=[1−(1−p)^c]/(cp), with the removable singularities filled in.
It equals ∫_0^1 (1−sp)^(c−1) ds, hence is smooth near p=0 even at c=0.
Then v=p^a+a p F(c,p). Define β=1/a−1, U=v^(1/a), V=v^β, and p=U W.
The equation for W is W^a+a V W F(c,U W)=1. At U=V=0 its W derivative
is a>0. Thus W is smooth and positive near (t,r,0,0). Exact log density is
−log σ−y+β log v+R(a,c,U,V), where
R=(1−a) log W−log(1+V W^(1−a)(1−U W)^(c−1)).
The local W solution gives the genuine inverse by strict monotonicity.

On a sufficiently small fixed neighborhood, with e=g+m>0,
ℓ=β log e+B(m,z)+R, where B is smooth with bounded derivatives.
Write D=e ∂m at fixed z. Every derivative of U or V through order two in
D and ∂z is O(e^δ(1+|log e|²)) for δ>0 uniform on this neighborhood.
This follows by differentiating log v=log e+log(a/t)−y. Consequently
e² ℓ_mm=(D²−D)ℓ=−β+o(1), |ℓ_mz|≤C/e,
and ‖ℓ_zz‖≤C(1+|log e|), uniformly. Choose κ>0 with e² ℓ_mm ≤ −2κ.

For a reference shift b with g+b ≥ j g, 0<j≤1, put M=max(g+b,g+m).
Taylor in m at fixed z costs at least κ((m−b)/M)² versus its tangent.
Replacing the tangent by ℓ_m(b,0) adds at most C|m−b|‖z‖/(jg).
Expand the rest in z at (b,0) and use the mixed derivative on the segment
from 0 to b to replace ℓ_z(b,0) by ℓ_z(0,0). In particular
ℓ(m,z)−ℓ(b,0)−(m−b)ℓ_m(b,0)−ℓ_z(0,0)·z
≤ C_j (m²+b²+‖z‖²)/g − κ((m−b)/(g+|m|+|b|))².
At m=b the remainder is bounded in absolute value by C_j (b²+‖z‖²)/g.
The envelope is integrable since g ≥ p_true^t and t<1. This argument
only needs positivity of the competing gap. The reference derivative
sums to zero by location-only or scale-only stationarity.

The central coordinates in (log scale, fast shape, slow shape) are respectively
(y,0,w), (y,x,0), (0,x,w), (x/t,x,w), (y,x,w) for the five remaining fits.
For tangent map L use projected information L' I L and projection in that
metric onto w≥0 if the slow shape is free at r=−1. The central Hessian
identity, trial support and the global comparison with this vector optimizer
must be checked in Lean before counting another fit.
