module

public import Asymptotics.Families.GPDHeldScaleProfile
public import Asymptotics.Families.GPDSeamMajorant
import all Asymptotics.Families.GPDHeldScaleProfile
import all Asymptotics.Families.GPDSeamMajorant
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Threshold.Exponential
import all Asymptotics.Threshold.Extreme
import all Asymptotics.Confine.Basic
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.GPD

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint
open Threshold

noncomputable def centeredSeamScore (z : ℝ) := z^2/2-z
noncomputable def centeredSeamQuadratic (z : ℝ) := z^2/2-z^3/3
noncomputable def centeredSeamEnvelope (z : ℝ) := z^3+z^4+4*z^5

/-- The exact finite profile, not the majorant, has this local polynomial
expansion at the exponential seam. Zero centered excesses are allowed. -/
theorem centeredSeam_log_gap {σ t y : ℝ} (hs : 0<σ) (hy : 0≤y)
    (ht : |t|≤1) (hz : |t*(y/σ)|≤1/2) :
    |UnivariateML.GPD.logDensity σ t y-UnivariateML.GPD.logDensity σ 0 y-
      t*centeredSeamScore (y/σ)-t^2*centeredSeamQuadratic (y/σ)|
      ≤ |t|^3*centeredSeamEnvelope (y/σ) := by
  let z := y/σ
  have hz0 : 0≤z := div_nonneg hy hs.le
  have hgap := seamRatio_gap hz0 hz
  have he : UnivariateML.GPD.logDensity σ t y-UnivariateML.GPD.logDensity σ 0 y-
      t*centeredSeamScore z-t^2*centeredSeamQuadratic z =
      -(1+t)*(UnivariateML.GPD.logRatio z t-z*seamPoly (t*z))+
      t^3*(z^4/4-z^3/3)+t^4*z^4/4 := by
    unfold UnivariateML.GPD.logDensity centeredSeamScore centeredSeamQuadratic seamPoly
    simp only [show UnivariateML.GPD.logRatio (y/σ) 0=y/σ by simp [UnivariateML.GPD.logRatio]]
    dsimp [z]
    ring
  rw [he]
  have ht4 : |t|^4≤|t|^3 := by
    nlinarith only [mul_le_mul_of_nonneg_left ht (pow_nonneg (abs_nonneg t) 3)]
  have h1 : |-(1+t)*(UnivariateML.GPD.logRatio z t-z*seamPoly (t*z))|≤
      4*|t|^3*z^5 := by
    rw [abs_mul,abs_neg]
    have h2 : |1+t|≤2 := (abs_add_le _ _).trans (by rw [abs_one]; linarith)
    exact (mul_le_mul h2 hgap (abs_nonneg _) (by norm_num)).trans
      (by nlinarith only [mul_le_mul_of_nonneg_right ht4 (pow_nonneg hz0 5)])
  have h2 : |t^3*(z^4/4-z^3/3)|≤|t|^3*(z^4/4+z^3/3) := by
    rw [abs_mul,abs_pow]
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (abs_nonneg _) _)
    exact (abs_sub _ _).trans_eq (by rw [abs_of_nonneg (by positivity),abs_of_nonneg (by positivity)])
  have h3 : |t^4*z^4/4|≤|t|^3*z^4/4 := by
    rw [abs_div,abs_mul,abs_pow,abs_of_nonneg (pow_nonneg hz0 4),abs_of_pos (by norm_num : (0:ℝ)<4)]
    exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right ht4 (pow_nonneg hz0 4)) (by norm_num)
  have h4 := abs_add_le (-(1+t)*(UnivariateML.GPD.logRatio z t-z*seamPoly (t*z))+
      t^3*(z^4/4-z^3/3)) (t^4*z^4/4)
  have h5 := abs_add_le (-(1+t)*(UnivariateML.GPD.logRatio z t-z*seamPoly (t*z)))
      (t^3*(z^4/4-z^3/3))
  unfold centeredSeamEnvelope
  nlinarith only [h1,h2,h3,h4,h5,pow_nonneg hz0 3,pow_nonneg hz0 4,
    mul_nonneg (pow_nonneg (abs_nonneg t) 3) (pow_nonneg hz0 3),
    mul_nonneg (pow_nonneg (abs_nonneg t) 3) (pow_nonneg hz0 4)]

theorem centeredSeam_score_shift {z d : ℝ} (hd : 0≤d) (hz : d≤z) :
    |centeredSeamScore (z-d)-centeredSeamScore z|≤d*(1+z) := by
  unfold centeredSeamScore
  rw [show (z-d)^2/2-(z-d)-(z^2/2-z)=d*(1-z+d/2) by ring,abs_mul,abs_of_nonneg hd]
  apply mul_le_mul_of_nonneg_left _ hd
  rw [abs_le]
  constructor <;> linarith

theorem centeredSeam_quadratic_shift {z d : ℝ} (hd : 0≤d) (hz : d≤z) :
    |centeredSeamQuadratic (z-d)-centeredSeamQuadratic z|≤d*(z+z^2) := by
  have hS : Convex ℝ (Icc (0:ℝ) z) := convex_Icc _ _
  have hD (x : ℝ) (hx : x∈Icc (0:ℝ) z) :
      HasDerivWithinAt centeredSeamQuadratic (x-x^2) (Icc (0:ℝ) z) x := by
    have h := (((hasDerivAt_id x).pow 2).div_const 2).sub (((hasDerivAt_id x).pow 3).div_const 3)
    convert h.hasDerivWithinAt using 1
    · funext w; unfold centeredSeamQuadratic; simp
    · norm_num
  have hL := hS.norm_image_sub_le_of_norm_hasDerivWithin_le hD
    (fun x hx ↦ by
      rw [Real.norm_eq_abs]
      exact (abs_sub _ _).trans (by
        rw [abs_of_nonneg hx.1,abs_of_nonneg (sq_nonneg _)]
        exact add_le_add hx.2 (pow_le_pow_left₀ hx.1 hx.2 2)))
    (show z∈Icc (0:ℝ) z from ⟨hd.trans hz,le_rfl⟩)
    (show z-d∈Icc (0:ℝ) z from ⟨sub_nonneg.mpr hz,by linarith⟩)
  simpa [Real.norm_eq_abs,abs_of_nonneg hd,mul_comm] using hL


/-- Summed finite profile LAN remainder, with the centered moment bounds
left explicit so that they can be supplied by the exponential law. -/
theorem centeredSeam_sample_gap {n : ℕ} (y : Fin n→ℝ) {σ t : ℝ} (hs : 0<σ)
    (hy : ∀ i,0≤y i) (ht : |t|≤1) (hz : ∀ i,|t*(y i/σ)|≤1/2) :
    |UnivariateML.GPD.logLik y σ t-UnivariateML.GPD.logLik y σ 0-
      t*(∑ i,centeredSeamScore (y i/σ))-t^2*(∑ i,centeredSeamQuadratic (y i/σ))|
      ≤ |t|^3*(∑ i,centeredSeamEnvelope (y i/σ)) := by
  unfold UnivariateML.GPD.logLik
  rw [←Finset.sum_sub_distrib,Finset.mul_sum,←Finset.sum_sub_distrib,Finset.mul_sum,←Finset.sum_sub_distrib]
  exact (Finset.abs_sum_le_sum_abs _ _).trans
    ((Finset.sum_le_sum fun i _ ↦ centeredSeam_log_gap hs (hy i) ht (hz i)).trans_eq
      (Finset.mul_sum ..).symm)

theorem centeredSeam_affine_score_shift {n : ℕ} (z : Fin n→ℝ) {d : ℝ}
    (hd : 0≤d) (hz : ∀ i,d≤z i) :
    |(∑ i : Fin n,centeredSeamScore (z i-d))-(∑ i : Fin n,centeredSeamScore (z i))|≤
      d*(Finset.sum Finset.univ (fun i : Fin n ↦ 1+z i)) := by
  rw [←Finset.sum_sub_distrib,Finset.mul_sum]
  exact (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun i _ ↦ centeredSeam_score_shift hd (hz i))

theorem centeredSeam_affine_quadratic_shift {n : ℕ} (z : Fin n→ℝ) {d : ℝ}
    (hd : 0≤d) (hz : ∀ i,d≤z i) :
    |(∑ i : Fin n,centeredSeamQuadratic (z i-d))-(∑ i : Fin n,centeredSeamQuadratic (z i))|≤
      d*(Finset.sum Finset.univ (fun i : Fin n ↦ z i+(z i)^2)) := by
  rw [←Finset.sum_sub_distrib,Finset.mul_sum]
  exact (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun i _ ↦ centeredSeam_quadratic_shift hd (hz i))

/-- If a local quadratic has the strict oracle gap, the exact global
single-crossing profile forces the optimizer into the bracket. -/
theorem heldScale_quadratic_bracket {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {σ ξ Z τ J R : ℝ} (hs : 0<σ) (hτ : 0<τ) (hJ : 0<J)
    (hR : |Z|+τ≤R) {j : Fin n} (hj : σ<y j)
    {q : ℝ} (hq : q∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hm : IsMaxOn (UnivariateML.GPD.logLik y σ) (UnivariateML.LocScaleGPD.shapeDomain y σ) q)
    (hdom : ∀ u,|u|≤R → ξ+u/Real.sqrt n∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hLAN : ∀ u,|u|≤R →
      |UnivariateML.GPD.logLik y σ (ξ+u/Real.sqrt n)-UnivariateML.GPD.logLik y σ ξ-
        (J*Z*u-J*u^2/2)|<J*τ^2/4) :
    |Real.sqrt n*(q-ξ)-Z|<τ := by
  let r := Real.sqrt n
  have hr : 0<r := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let a := ξ+(Z-τ)/r
  let b := ξ+Z/r
  let c := ξ+(Z+τ)/r
  have hab : a<b := by dsimp [a,b]; exact add_lt_add_of_le_of_lt (le_refl ξ) ((div_lt_div_iff_of_pos_right hr).mpr (show Z-τ<Z by linarith))
  have hbc : b<c := by dsimp [b,c]; exact add_lt_add_of_le_of_lt (le_refl ξ) ((div_lt_div_iff_of_pos_right hr).mpr (show Z<Z+τ by linarith))
  have ha : |Z-τ|≤R := (abs_sub _ _).trans (by rw [abs_of_pos hτ]; exact hR)
  have hb : |Z|≤R := by linarith
  have hc : |Z+τ|≤R := (abs_add_le _ _).trans (by rw [abs_of_pos hτ]; exact hR)
  have hLa := (abs_lt.mp (hLAN (Z-τ) ha)).2
  have hLb := (abs_lt.mp (hLAN Z hb)).1
  have hLc := (abs_lt.mp (hLAN (Z+τ) hc)).2
  have h1 : UnivariateML.GPD.logLik y σ a<UnivariateML.GPD.logLik y σ b := by
    change UnivariateML.GPD.logLik y σ a-UnivariateML.GPD.logLik y σ ξ-
      (J*Z*(Z-τ)-J*(Z-τ)^2/2)<J*τ^2/4 at hLa
    change -(J*τ^2/4)<UnivariateML.GPD.logLik y σ b-UnivariateML.GPD.logLik y σ ξ-
      (J*Z*Z-J*Z^2/2) at hLb
    nlinarith only [hLa,hLb]
  have h2 : UnivariateML.GPD.logLik y σ c<UnivariateML.GPD.logLik y σ b := by
    change UnivariateML.GPD.logLik y σ c-UnivariateML.GPD.logLik y σ ξ-
      (J*Z*(Z+τ)-J*(Z+τ)^2/2)<J*τ^2/4 at hLc
    nlinarith only [hLc,hLb]
  have hl := (heldScale_shape_bracket y hs hj hab (hdom _ ha) (hdom _ hb) hq hm).1 h1
  have hu := (heldScale_shape_bracket y hs hj hbc (hdom _ hb) (hdom _ hc) hq hm).2 h2
  rw [abs_lt]
  have h1 := (div_lt_iff₀ hr).mp (show (Z-τ)/r<q-ξ by dsimp [a] at hl; linarith)
  have h2 := (lt_div_iff₀ hr).mp (show q-ξ<(Z+τ)/r by dsimp [c] at hu; linarith)
  exact ⟨by nlinarith only [h1],by nlinarith only [h2]⟩


/-- Deterministic profile approximation in unit-scale coordinates.
The three empirical bounds control clearance, the polynomial remainder,
and the random minimum correction. -/
theorem centeredSeam_unitLAN {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {m R C u : ℝ} (hm : 0≤m) (hx : ∀ i,m≤x i) (hR : 0≤R) (hC : 0≤C)
    (hu : |u|≤R) (hroot : R/Real.sqrt n≤1/2)
    (hmax : ∀ i,R/Real.sqrt n*x i≤1/2)
    (hE : (∑ i,centeredSeamEnvelope (x i))≤(n:ℝ)*C)
    (hS : (∑ i : Fin n, (1+x i:ℝ))≤(n:ℝ)*C)
    (hQ : (∑ i : Fin n, (x i+(x i)^2:ℝ))≤(n:ℝ)*C) :
    let y i := x i-m
    let Z := (∑ i,centeredSeamScore (x i))/Real.sqrt n
    let H := (∑ i,centeredSeamQuadratic (x i))/(n:ℝ)
    u/Real.sqrt n∈UnivariateML.LocScaleGPD.shapeDomain y 1 ∧
    |UnivariateML.GPD.logLik y 1 (u/Real.sqrt n)-UnivariateML.GPD.logLik y 1 0-
      (Z*u+u^2*H)|≤
      R^3*C/Real.sqrt n+R*C*((n:ℝ)*m)/Real.sqrt n+R^2*C*m := by
  dsimp only
  let y i := x i-m
  let r := Real.sqrt n
  have hr : 0<r := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hr2 : r^2=(n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  let t := u/r
  have ht : |t|≤R/r := by dsimp [t]; rw [abs_div,abs_of_pos hr]; exact div_le_div_of_nonneg_right hu hr.le
  have hy (i : Fin n) : 0≤y i := sub_nonneg.mpr (hx i)
  have hyx (i : Fin n) : y i≤x i := by dsimp [y]; linarith
  have htx (i : Fin n) : |t*(y i/1)|≤1/2 := by
    rw [div_one,abs_mul,abs_of_nonneg (hy i)]
    exact (mul_le_mul ht (hyx i) (hy i) (div_nonneg hR hr.le)).trans (hmax i)
  have hdom : t∈UnivariateML.LocScaleGPD.shapeDomain y 1 := by
    have htt := ht.trans hroot
    have ht' : -1<t := by linarith [(abs_le.mp htt).1]
    refine ⟨ht'.le,by norm_num,fun i ↦ ⟨hy i,?_⟩⟩
    rw [if_neg ht'.ne']
    have h := (abs_le.mp (htx i)).1
    rw [div_one] at h
    linarith
  refine ⟨hdom,?_⟩
  have hgap := centeredSeam_sample_gap y (by norm_num : (0:ℝ)<1) hy (ht.trans (hroot.trans (by norm_num))) htx
  simp only [div_one] at hgap
  have hE' : (∑ i,centeredSeamEnvelope (y i))≤(n:ℝ)*C := by
    apply le_trans _ hE
    apply Finset.sum_le_sum
    intro i _
    have h3 := pow_le_pow_left₀ (hy i) (hyx i) 3
    have h4 := pow_le_pow_left₀ (hy i) (hyx i) 4
    have h5 := pow_le_pow_left₀ (hy i) (hyx i) 5
    unfold centeredSeamEnvelope
    linarith
  have hS' := (centeredSeam_affine_score_shift x hm hx).trans
    (mul_le_mul_of_nonneg_left hS hm)
  have hQ' := (centeredSeam_affine_quadratic_shift x hm hx).trans
    (mul_le_mul_of_nonneg_left hQ hm)
  let A := ∑ i,centeredSeamScore (x i)
  let B := ∑ i,centeredSeamQuadratic (x i)
  let Ay := ∑ i,centeredSeamScore (y i)
  let By := ∑ i,centeredSeamQuadratic (y i)
  have hgap' := hgap.trans (mul_le_mul_of_nonneg_left hE' (pow_nonneg (abs_nonneg _) _))
  have hgap'' : |UnivariateML.GPD.logLik y 1 t-UnivariateML.GPD.logLik y 1 0-t*Ay-t^2*By|≤R^3*C/r := by
    refine hgap'.trans ?_
    calc
      _ ≤ (R/r)^3*((n:ℝ)*C) := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (abs_nonneg _) ht 3) (by positivity)
      _ = _ := by rw [←hr2]; field_simp
  have hs' : |t*(Ay-A)|≤R*C*((n:ℝ)*m)/r := by
    rw [abs_mul]
    calc
      _ ≤ (R/r)*(m*((n:ℝ)*C)) := mul_le_mul ht hS' (abs_nonneg _) (div_nonneg hR hr.le)
      _ = _ := by ring
  have hq' : |t^2*(By-B)|≤R^2*C*m := by
    rw [abs_mul,abs_pow]
    calc
      _ ≤ (R/r)^2*(m*((n:ℝ)*C)) := mul_le_mul
        (pow_le_pow_left₀ (abs_nonneg _) ht 2) hQ' (abs_nonneg _) (by positivity)
      _ = _ := by rw [←hr2]; field_simp
  have hsum := abs_add_le
    (UnivariateML.GPD.logLik y 1 t-UnivariateML.GPD.logLik y 1 0-t*Ay-t^2*By)
    (t*(Ay-A)+t^2*(By-B))
  have hsum' := abs_add_le (t*(Ay-A)) (t^2*(By-B))
  have he : (UnivariateML.GPD.logLik y 1 t-UnivariateML.GPD.logLik y 1 0-t*Ay-t^2*By)+
      (t*(Ay-A)+t^2*(By-B))=UnivariateML.GPD.logLik y 1 t-UnivariateML.GPD.logLik y 1 0-
      ((A/r)*u+u^2*(B/(n:ℝ))) := by
    dsimp [t]
    rw [←hr2]
    field_simp
    ring
  rw [he] at hsum
  exact hsum.trans (by linarith only [hgap'',hs',hq',hsum'])


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def seamUnitInfluence (x : ℝ) := centeredSeamScore x/2

theorem seamUnitInfluence_moments :
    Measurable seamUnitInfluence ∧ MemLp seamUnitInfluence 2 (expMeasure 1) ∧
      (∫ x,seamUnitInfluence x ∂expMeasure 1)=0 ∧ Var[seamUnitInfluence;expMeasure 1]=1/2 := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  have h := exponential_quadratic_moments (σ:=1) (by norm_num) (1/4) (-1/2) 0
  norm_num at h
  have he : seamUnitInfluence=fun x ↦ (1/4)*x^2+ -(1/2*x) := by
    funext x; unfold seamUnitInfluence centeredSeamScore; ring
  rw [he]
  refine ⟨by fun_prop,h.1,h.2.1,?_⟩
  rw [variance_eq_sub h.1,h.2.1]
  simpa [Pi.pow_apply] using h.2.2

theorem seamUnitInfluence_clt (s : IIDSample P (expMeasure 1)) :
    TendstoInDistribution (normalizedScore s seamUnitInfluence)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((1/2:ℝ).toNNReal)) := by
  obtain ⟨hg,h2,hm,hv⟩ := seamUnitInfluence_moments
  let Y i ω := seamUnitInfluence (s.obs i ω)
  have hmean : (∫ ω,Y 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[Y 0;P]=1/2 := by
    change Var[seamUnitInfluence∘s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[Y 0;P].toNNReal) (gaussianReal 0 ((1/2:ℝ).toNNReal)) :=
    ⟨measurable_id.aemeasurable,by rw [Measure.map_id,hvar]⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ seamUnitInfluence) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹*
    (∑ i∈Finset.range n,Y i ω-(n:ℝ)*(∫ ω,Y 0 ω ∂P))) atTop id (fun _ ↦ P) _ at H
  rw [hmean] at H
  refine H.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,Y,smul_eq_mul]

noncomputable def seamUnitMomentEnvelope (x : ℝ) := 1+x+x^2+x^3+x^4+4*x^5

theorem seamUnitMomentEnvelope_integrable : Integrable seamUnitMomentEnvelope (expMeasure 1) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  have h (k : ℕ) := exponential_raw_integrable (σ:=1) (by norm_num) k
  simp only [one_div_one] at h
  have h1 : Integrable (fun x : ℝ ↦ x) (expMeasure 1) := by simpa using h 1
  exact (((((integrable_const 1).add h1).add (h 2)).add (h 3)).add (h 4)).add ((h 5).const_mul 4)

theorem seamUnitQuadratic_mean : (∫ x,centeredSeamQuadratic x ∂expMeasure 1)= -1 := by
  have h (k : ℕ) := exponential_raw_integrable (σ:=1) (by norm_num) k
  have hm (k : ℕ) := exponential_raw_moment (σ:=1) (by norm_num) k
  simp only [one_div_one] at h hm
  unfold centeredSeamQuadratic
  rw [integral_sub ((h 2).div_const _) ((h 3).div_const _),integral_div,integral_div,hm,hm]
  norm_num

theorem seamUnitQuadratic_integrable : Integrable centeredSeamQuadratic (expMeasure 1) := by
  have h (k : ℕ) := exponential_raw_integrable (σ:=1) (by norm_num) k
  simp only [one_div_one] at h
  exact ((h 2).div_const 2).sub ((h 3).div_const 3)

theorem seamUnit_tail_mass :
    0<(expMeasure 1).real (Iic 1) ∧ 0<(expMeasure 1).real (Ici 3) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  constructor
  · rw [←cdf_eq_real,cdf_expMeasure_eq (by norm_num : (0:ℝ)<1)]
    norm_num
  · apply lt_of_lt_of_le ?_ (measureReal_mono Ioi_subset_Ici_self)
    rw [exp_tail (by norm_num : (0:ℝ)<1)]
    norm_num
    positivity

theorem seamUnit_profile (s : IIDSample P (expMeasure 1)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s 1 M X) :
    ∀ᵐ ω ∂P,∀ᶠ n in atTop,M.estimate n ω=sampleMin s n ω := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  have h := heldScale_random_profile (by norm_num : (0:ℝ)<1) s
    seamUnit_tail_mass.1 seamUnit_tail_mass.2 (by norm_num) M X hm
  exact h.mono fun ω hω ↦ hω.mono fun n hn ↦ hn.1


/-- A unit exponential sample supplies the polynomial and curvature
controls needed at every root-n trial in a bounded interval. -/
theorem seamUnit_empirical_controls (s : IIDSample P (expMeasure 1)) :
    ∃ C : ℝ, 0<C ∧
      Tendsto (fun n ↦ P {ω | C<empiricalMean s seamUnitMomentEnvelope n ω}) atTop (𝓝 0) ∧
      ∀ ε>0,Tendsto (fun n ↦ P {ω | ε≤|empiricalMean s centeredSeamQuadratic n ω+1|})
        atTop (𝓝 0) := by
  let C := |∫ x,seamUnitMomentEnvelope x ∂expMeasure 1|+1
  refine ⟨C,by dsimp [C]; positivity,?_,?_⟩
  · have he : (fun n ↦ P {ω | C<empiricalMean s seamUnitMomentEnvelope n ω}) =
        fun n ↦ P {ω | empiricalMean s seamUnitMomentEnvelope n ω≤C}ᶜ := by
      funext n; congr 1; ext ω; simp
    rw [he]
    apply nullEvent_failure
    · intro n
      have hm : AEMeasurable (empiricalMean s seamUnitMomentEnvelope n) P := by
        unfold empiricalMean
        simp only [smul_eq_mul]
        exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
          (show Measurable seamUnitMomentEnvelope by unfold seamUnitMomentEnvelope; fun_prop).comp_aemeasurable
            (s.law i).aemeasurable).const_mul (n:ℝ)⁻¹
      exact nullMeasurableSet_le hm aemeasurable_const
    · have h := s.empiricalMean_tendsto_ae
        (show Measurable seamUnitMomentEnvelope by unfold seamUnitMomentEnvelope; fun_prop)
        seamUnitMomentEnvelope_integrable
      filter_upwards [h] with ω hω
      have hc : (∫ x,seamUnitMomentEnvelope x ∂expMeasure 1)<C := by dsimp [C]; linarith [le_abs_self (∫ x,seamUnitMomentEnvelope x ∂expMeasure 1)]
      exact (hω.eventually (Iio_mem_nhds hc)).mono fun _ h ↦ h.le
  · intro ε hε
    have he : (fun n ↦ P {ω | ε≤|empiricalMean s centeredSeamQuadratic n ω+1|}) =
        fun n ↦ P {ω | |empiricalMean s centeredSeamQuadratic n ω+1|<ε}ᶜ := by
      funext n; congr 1; ext ω; simp
    rw [he]
    apply nullEvent_failure
    · intro n
      have hm : AEMeasurable (empiricalMean s centeredSeamQuadratic n) P := by
        unfold empiricalMean
        simp only [smul_eq_mul]
        exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
          (show Measurable centeredSeamQuadratic by unfold centeredSeamQuadratic; fun_prop).comp_aemeasurable
            (s.law i).aemeasurable).const_mul (n:ℝ)⁻¹
      exact nullMeasurableSet_lt (measurable_norm.comp_aemeasurable (hm.add_const (1:ℝ))) aemeasurable_const
    · have h := s.empiricalMean_tendsto_ae
        (show Measurable centeredSeamQuadratic by unfold centeredSeamQuadratic; fun_prop)
        seamUnitQuadratic_integrable
      rw [seamUnitQuadratic_mean] at h
      filter_upwards [h] with ω hω
      have ht := Metric.tendsto_nhds.mp hω ε hε
      simpa [Real.dist_eq] using ht

theorem seamUnit_linearization (s : IIDSample P (expMeasure 1)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s 1 M X) :
    TendstoInMeasure P (fun n ω ↦ rootNError X.estimate 0 n ω-
      normalizedScore s seamUnitInfluence n ω) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  let Z := normalizedScore s seamUnitInfluence
  have hZ := boundedInProbability_of_limit (seamUnitInfluence_clt s)
  have hmin := boundedInProbability_of_limit (exponential_min_limit (by norm_num : (0:ℝ)<1) s)
  have hsup : ∀ᵐ x ∂expMeasure 1,0≤x := by
    rw [ae_iff,show {x : ℝ | ¬0≤x}=Iio 0 by ext x; simp,
      expMeasure,gammaMeasure,withDensity_apply _ measurableSet_Iio]
    exact lintegral_exponentialPDF_of_nonpos (r:=1) le_rfl
  have hobs : ∀ᵐ ω ∂P,∀ i,0≤s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0≤x) (by fun_prop)).mpr hsup
  let G n := {ω | 1<sampleMax s n ω-sampleMin s n ω}
  have hspan : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have hmax : AEMeasurable (sampleMax s n) P := by
        unfold sampleMax
        exact (aemeasurable_sampleMin (reflectedSample s) n).neg
      exact nullMeasurableSet_lt aemeasurable_const (hmax.sub (aemeasurable_sampleMin s n))
    · exact heldScale_span_eventually s seamUnit_tail_mass.1 seamUnit_tail_mass.2 (by norm_num)
  obtain ⟨C,hC,hE,hQ⟩ := seamUnit_empirical_controls s
  rw [tendstoInMeasure_iff_norm]
  intro τ hτ
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.half_pos hη.ne'
  have hη4 : 0<(η/2)/2 := ENNReal.half_pos hη2.ne'
  have hη8 : 0<((η/2)/2)/2 := ENNReal.half_pos hη4.ne'
  obtain ⟨R0,hR0,hRt⟩ := hZ (η/2) hη2
  obtain ⟨T,hT,hTt⟩ := hmin ((η/2)/2/2) hη8
  let R := R0+τ
  have hR : 0<R := by dsimp [R]; linarith
  let e := τ^2/(8*R^2)
  have he : 0<e := by positivity
  let D := R^3*C+R*C*T+R^2*C*T
  have hD : 0≤D := by dsimp [D]; positivity
  have hr := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlarge : ∀ᶠ n : ℕ in atTop,0<n ∧ 1≤Real.sqrt n ∧
      R/Real.sqrt n≤1/2 ∧ 16*R^4*C<(n:ℝ) ∧ D/Real.sqrt n<τ^2/4 := by
    filter_upwards [eventually_gt_atTop (0:ℕ),hr.eventually (eventually_gt_atTop
      (max 1 (max (2*R) (4*D/τ^2)))),(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually
        (eventually_gt_atTop (16*R^4*C))] with n hn hh hn'
    have hp : 0<Real.sqrt n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    change max 1 (max (2*R) (4*D/τ^2))<Real.sqrt (n:ℝ) at hh
    refine ⟨hn,(le_max_left _ _).trans hh.le,?_,hn',?_⟩
    · apply (div_le_iff₀ hp).mpr
      have h := (le_max_left (2*R) (4*D/τ^2)).trans ((le_max_right 1 _).trans hh.le)
      linarith
    · apply (div_lt_iff₀ hp).mpr
      have h := (div_lt_iff₀ (sq_pos_of_pos hτ)).mp
        ((le_max_right (2*R) _).trans_lt ((le_max_right 1 _).trans_lt hh))
      nlinarith only [h]
  filter_upwards [hlarge,hRt,hTt,hspan.eventually (Iio_mem_nhds hη8),
    hE.eventually (Iio_mem_nhds hη8),(hQ e he).eventually (Iio_mem_nhds hη8)] with n hl hRt hTt hspan' hE' hQ'
  obtain ⟨hn,hr1,hrR,hnR,hDsmall⟩ := hl
  let B1 := {ω | R0<‖Z n ω‖}
  let B2 := {ω | T<‖(n:ℝ)*sampleMin s n ω‖}
  let B3 := (G n)ᶜ
  let B4 := {ω | C<empiricalMean s seamUnitMomentEnvelope n ω}
  let B5 := {ω | e≤|empiricalMean s centeredSeamQuadratic n ω+1|}
  have hsub : {ω | τ≤‖rootNError X.estimate 0 n ω-Z n ω-0‖} ≤ᵐ[P]
      B1 ∪ ((B2∪B3)∪(B4∪B5)) := by
    filter_upwards [hm n hn,hobs] with ω hf hx
    intro hfail
    by_contra hbad
    have hg : ω∉B1 ∧ ω∉B2 ∧ ω∉B3 ∧ ω∉B4 ∧ ω∉B5 := by
      simpa only [mem_union,not_or,and_assoc] using hbad
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    let m := sampleMin s n ω
    let y i := x i-m
    have hm' : m=UnivariateML.Endpoint.sampleMin hn x := sampleMin_eq_fin s hn ω
    have hmin' (i : Fin n) : m≤x i := by rw [hm']; exact (UnivariateML.Endpoint.min_spec hn x).1 i
    have hm0 : 0≤m := by
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
      rw [hm',←hi]; exact hx i
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hp : 0<Real.sqrt n := Real.sqrt_pos.mpr hn'
    have hp2 : (Real.sqrt n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
    have hT' : (n:ℝ)*m≤T := by
      have h := le_of_not_gt (show ¬T<‖(n:ℝ)*sampleMin s n ω‖ from hg.2.1)
      simpa [B2,m,Real.norm_eq_abs,abs_of_nonneg hm0] using h
    have hmT : m≤T/Real.sqrt n := by
      apply (le_div_iff₀ hp).mpr
      have h := mul_le_mul_of_nonneg_left hr1 hp.le
      rw [mul_one,←pow_two,hp2] at h
      exact (mul_le_mul_of_nonneg_left h hm0).trans (by nlinarith only [hT'])
    have hspan'' : 1<sampleMax s n ω-m := by exact not_not.mp hg.2.2.1
    have hfit := heldScale_min_profile hn (by norm_num : (0:ℝ)<1) s ω hspan'' hf.1 hf.2
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    have hj' : 1<y j := by dsimp [y]; rw [hj,←sampleMax_eq_fin s hn ω]; exact hspan''
    have hE'' : (∑ i : Fin n,seamUnitMomentEnvelope (x i))≤(n:ℝ)*C := by
      have hh := le_of_not_gt (show ¬C<empiricalMean s seamUnitMomentEnvelope n ω from hg.2.2.2.1)
      change empiricalMean s seamUnitMomentEnvelope n ω≤C at hh
      unfold empiricalMean at hh
      rw [smul_eq_mul,←Fin.sum_univ_eq_sum_range] at hh
      exact (inv_mul_le_iff₀ hn').mp hh
    have hsum (f : ℝ→ℝ) (hf : ∀ z≥0,f z≤seamUnitMomentEnvelope z) :
        (∑ i : Fin n,f (x i))≤(n:ℝ)*C :=
      (Finset.sum_le_sum (s:=Finset.univ) fun i _ ↦ hf (x i) (hx i)).trans hE''
    have h4 : ∀ i,R/Real.sqrt n*x i≤1/2 := by
      intro i
      have h4sum := hsum (fun z ↦ z^4) (fun z hz ↦ by unfold seamUnitMomentEnvelope; linarith [pow_nonneg hz 2,pow_nonneg hz 3,pow_nonneg hz 4,pow_nonneg hz 5])
      have hi := (Finset.single_le_sum (f:=fun j : Fin n ↦ (x j)^4)
        (fun j _ ↦ pow_nonneg (hx j) _) (Finset.mem_univ i)).trans h4sum
      have hpow : (R/Real.sqrt n*x i)^4< (1/2:ℝ)^4 := by
        rw [mul_pow,div_pow,show (Real.sqrt n)^4=(n:ℝ)^2 by rw [show (Real.sqrt n)^4=((Real.sqrt n)^2)^2 by ring,hp2]]
        rw [div_mul_eq_mul_div]
        apply (div_lt_iff₀ (sq_pos_of_pos hn')).mpr
        have h := mul_le_mul_of_nonneg_left hi (pow_nonneg hR.le 4)
        have h' := mul_lt_mul_of_pos_right hnR hn'
        nlinarith only [h,h']
      exact le_of_lt ((pow_lt_pow_iff_left₀ (mul_nonneg (div_nonneg hR.le hp.le) (hx i)) (by norm_num) (by norm_num : (4:ℕ)≠0)).mp hpow)
    have hq (u : ℝ) (hu : |u|≤R) :=
      centeredSeam_unitLAN hn x hm0 hmin' hR.le hC.le hu hrR h4
        (hsum centeredSeamEnvelope (fun z hz ↦ by unfold centeredSeamEnvelope seamUnitMomentEnvelope; linarith [pow_nonneg hz 2]))
        (hsum (fun z ↦ 1+z) (fun z hz ↦ by unfold seamUnitMomentEnvelope; linarith [pow_nonneg hz 2,pow_nonneg hz 3,pow_nonneg hz 4,pow_nonneg hz 5]))
        (hsum (fun z ↦ z+z^2) (fun z hz ↦ by unfold seamUnitMomentEnvelope; linarith [pow_nonneg hz 2,pow_nonneg hz 3,pow_nonneg hz 4,pow_nonneg hz 5]))
    have hZ' : (∑ i,centeredSeamScore (x i))/Real.sqrt n=2*Z n ω := by
      unfold Z normalizedScore seamUnitInfluence
      rw [smul_eq_mul,←Fin.sum_univ_eq_sum_range]
      simp_rw [div_eq_mul_inv]
      rw [←Finset.sum_mul]
      dsimp [x]
      ring
    have hH : |(∑ i : Fin n,centeredSeamQuadratic (x i))/(n:ℝ)+1|<e := by
      have hh := lt_of_not_ge (show ¬e≤|empiricalMean s centeredSeamQuadratic n ω+1| from hg.2.2.2.2)
      change |empiricalMean s centeredSeamQuadratic n ω+1|<e at hh
      unfold empiricalMean at hh
      rw [smul_eq_mul,←Fin.sum_univ_eq_sum_range] at hh
      rw [div_eq_mul_inv,mul_comm]
      exact hh
    have hdomain : ∀ u,|u|≤R → (0:ℝ)+u/Real.sqrt n∈UnivariateML.LocScaleGPD.shapeDomain y 1 := by
      intro u hu; simpa only [zero_add] using (hq u hu).1
    have hLAN : ∀ u,|u|≤R →
      |UnivariateML.GPD.logLik y 1 (0+u/Real.sqrt n)-UnivariateML.GPD.logLik y 1 0-
        (2*Z n ω*u-2*u^2/2)|<2*τ^2/4 := by
      intro u hu
      have hh := (hq u hu).2
      rw [hZ'] at hh
      have herr : R^3*C/Real.sqrt n+R*C*((n:ℝ)*m)/Real.sqrt n+R^2*C*m≤D/Real.sqrt n := by
        unfold D
        rw [add_div,add_div]
        have h1 := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hT' (by positivity : 0≤R*C)) hp.le
        have h2 := mul_le_mul_of_nonneg_left hmT (by positivity : 0≤R^2*C)
        rw [←mul_div_assoc] at h2
        linarith only [h1,h2]
      have hu2 : u^2≤R^2 := by rw [←sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hu 2
      have hcurv : |u^2*((∑ i : Fin n,centeredSeamQuadratic (x i))/(n:ℝ)+1)|≤R^2*e := by
        rw [abs_mul,abs_of_nonneg (sq_nonneg _)]
        exact mul_le_mul hu2 hH.le (abs_nonneg _) (sq_nonneg _)
      have htri := abs_add_le
        (UnivariateML.GPD.logLik y 1 (u/Real.sqrt n)-UnivariateML.GPD.logLik y 1 0-
          (2*Z n ω*u+u^2*((∑ i : Fin n,centeredSeamQuadratic (x i))/(n:ℝ))))
        (u^2*((∑ i : Fin n,centeredSeamQuadratic (x i))/(n:ℝ)+1))
      rw [show _ + _ = UnivariateML.GPD.logLik y 1 (u/Real.sqrt n)-UnivariateML.GPD.logLik y 1 0-
          (2*Z n ω*u-2*u^2/2) by ring] at htri
      rw [zero_add]
      have h := hh.trans (herr.trans hDsmall.le)
      have heq : R^2*e=τ^2/8 := by dsimp [e]; field_simp
      rw [heq] at hcurv
      nlinarith only [htri,h,hcurv,sq_pos_of_pos hτ]
    have hZR : |Z n ω|+τ≤R := by
      have h := le_of_not_gt (show ¬R0<‖Z n ω‖ from hg.1)
      change |Z n ω|≤R0 at h
      exact add_le_add_left h τ
    have h := heldScale_quadratic_bracket hn y (by norm_num : (0:ℝ)<1) hτ
      (by norm_num : (0:ℝ)<2) hZR hj' hfit.2.2.1 hfit.2.2.2 hdomain hLAN
    exact (not_lt_of_ge hfail) (by simpa [rootNError,Real.norm_eq_abs] using h)
  apply (measure_mono_ae hsub).trans
  apply (measure_union_le _ _).trans
  have h23 := (measure_union_le (μ:=P) B2 B3).trans (add_le_add hTt.le hspan'.le)
  have h45 := (measure_union_le (μ:=P) B4 B5).trans (add_le_add hE'.le hQ'.le)
  have h2345 := (measure_union_le (μ:=P) (B2∪B3) (B4∪B5)).trans (add_le_add h23 h45)
  simpa only [ENNReal.add_halves] using add_le_add hRt.le h2345


theorem seamUnit_centered_joint (s : IIDSample P (expMeasure 1)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s 1 M X) :
    let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,rootNError X.estimate 0 n ω))
      atTop id (fun _ ↦ P) ((expMeasure 1).prod (gaussianReal 0 ((1/2:ℝ).toNNReal))) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : (0:ℝ)<1)
  obtain ⟨hg,h2,hmean,hvar⟩ := seamUnitInfluence_moments
  have hs := exp_cdf_slope (by norm_num : (0:ℝ)<1) (g:=id) rfl (hasDerivAt_id 0)
    (show ∀ᶠ x : ℝ in 𝓝[>] (0 : ℝ), 0 ≤ id x from
      (show ∀ᶠ x : ℝ in 𝓝[>] (0 : ℝ), x ∈ Ioi (0 : ℝ) from self_mem_nhdsWithin).mono
        fun x hx ↦ (show 0 < x from hx).le)
  have hs' : Tendsto (fun x : ℝ ↦ cdf (expMeasure 1) (0+x)/x) (𝓝[>] 0) (𝓝 1) := by simpa using hs
  have H := jump_scalar_influence_joint s (by norm_num : (0:ℝ)<1) hs'
    seamUnitInfluence hg h2 hmean X (seamUnit_linearization s M X hm)
  rw [hvar] at H
  have H' := H.2
  simp only [sub_zero] at H'
  have hM (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  have hX (n : ℕ) : AEMeasurable (fun ω ↦ rootNError X.estimate 0 n ω) P := by
    unfold rootNError
    exact ((X.measurable_estimate n).sub_const 0 |>.const_smul (Real.sqrt n)).aemeasurable
  apply limit_of_sub_tendstoInMeasure H' (fun n ↦ (hM n).prodMk (hX n))
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (((hM n).prodMk (hX n)).sub (H'.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [seamUnit_profile s M X hm] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp [hn]

end Asymptotics.Endpoint.GPDJoint
end
