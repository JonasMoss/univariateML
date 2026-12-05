module
public import Asymptotics.Families.BhattHeldUniform
public import Asymptotics.Families.BhattEnvelopes
import all Asymptotics.Threshold.Uniform
import all UnivariateML.Family.SkewLSBhatt
import all UnivariateML.Family.LocScaleBhatt
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Bhatt
open Threshold UnivariateML.SkewLSBhatt

/-- Every finite positive-noise fit of positive width is strictly below
the uniform density cap, even if some observations are outside its
interval. -/
theorem positive_width_strict_cap {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {a m σ : ℝ}
    (ha : 0<a) (hσ : 0<σ) :
    likelihood x a m σ < (1/(2*a))^n := by
  have hpt (i : Fin n) : pointDensity a (x i-m) σ < 1/(2*a) :=
    density_bound_width ha
  have hp (i : Fin n) : 0<pointDensity a (x i-m) σ :=
    UnivariateML.SkewLSBhatt.density_pos ha.le hσ
  unfold likelihood
  change (∏ i : Fin n,pointDensity a (x i-m) σ)<_
  rw [show (1/(2*a))^n=∏ _ : Fin n,1/(2*a) by simp]
  exact Finset.prod_lt_prod₀ (fun i _ ↦ hp i) (fun i _ ↦ (hpt i).le)
    ⟨⟨0,hn⟩,Finset.mem_univ _,hpt _⟩

/-- For either free or held centre, the moving-width zero-noise face
is a lower bound on the likelihood supremum. This uses an actual
positive-noise approximating path even at tied data contacts. -/
theorem moving_width_cover_competes {n : ℕ} (x : Fin n→ℝ) {c r : ℝ}
    (hr : 0<r) (hx : ∀ i,|x i-c|≤r)
    {z : ℝ} (hz : ∀ a>0,∀ σ>0,likelihood x a c σ≤z) :
    (1/(2*r))^n≤z := by
  apply le_of_tendsto (UnivariateML.LocScaleBhatt.moving_width_uniform_path x hr hx)
  filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
  exact hz (r+t⁻¹) (add_pos hr (inv_pos.mpr ht)) ((t⁻¹)^2) (sq_pos_of_pos (inv_pos.mpr ht))

/-- No finite maximizer can have a width at least that of a covering
interval in the zero-noise face. This holds for both centre regimes:
a finite optimum, if any, has strictly narrower width. -/
theorem finite_width_lt_cover {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c r a m σ : ℝ}
    (hr : 0<r) (hx : ∀ i,|x i-c|≤r)
    (ha : 0≤a) (hσ : 0<σ)
    (hcomp : ∀ b>0,∀ t>0,likelihood x b c t≤likelihood x a m σ) :
    a<r := by
  by_contra! h
  have ha' : 0<a := hr.trans_le h
  have hsup := moving_width_cover_competes x hr hx hcomp
  have hcap := positive_width_strict_cap hn x (m:=m) ha' hσ
  have hpow : (1/(2*a))^n≤(1/(2*r))^n :=
    pow_le_pow_left₀ (by positivity) (one_div_le_one_div_of_le (by positivity) (by linarith)) _
  exact hcap.not_ge (hpow.trans hsup)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def uniformFaceCentre {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    (n : ℕ) (ω : Ω) :=
  (sampleMin s n ω+sampleMax s n ω)/2

noncomputable def uniformFaceWidth {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    (n : ℕ) (ω : Ω) :=
  (sampleMax s n ω-sampleMin s n ω)/2

noncomputable def uniformHeldCentreFaceWidth {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    (n : ℕ) (ω : Ω) :=
  max (m-sampleMin s n ω) (sampleMax s n ω-m)

/-- Actual face benchmark in the free-centre case, not a hypothesis of
localization of a finite optimizer. -/
theorem uniform_free_cover {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,0<uniformFaceWidth s n ω ∧
      ∀ i : Fin n,|s.obs i ω-uniformFaceCentre s n ω|≤uniformFaceWidth s n ω := by
  let : NullSingletonClass (uniformLaw (m-a) (m+a)) := by
    constructor
    intro x
    rw [uniformLaw,smul_apply,Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x),smul_zero]
  have hn' : 0<n := by omega
  filter_upwards [ae_nonconstant s hn] with ω hne
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have h := (UnivariateML.Endpoint.extrema_lt_iff hn' x).mpr hne
  unfold uniformFaceWidth uniformFaceCentre
  rw [sampleMin_eq_fin s hn' ω,sampleMax_eq_fin s hn' ω]
  refine ⟨by linarith,?_⟩
  intro i
  apply abs_le.mpr
  constructor <;> linarith [(UnivariateML.Endpoint.min_spec hn' x).1 i,(UnivariateML.Endpoint.max_spec hn' x).1 i]

theorem uniform_held_centre_cover {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,0<uniformHeldCentreFaceWidth s n ω ∧
      ∀ i : Fin n, |s.obs i ω-m|≤uniformHeldCentreFaceWidth s n ω := by
  let : NullSingletonClass (uniformLaw (m-a) (m+a)) := by
    constructor
    intro x
    rw [uniformLaw,smul_apply,Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x),smul_zero]
  have hn' : 0<n := by omega
  filter_upwards [ae_nonconstant s hn] with ω hne
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have h := (UnivariateML.Endpoint.extrema_lt_iff hn' x).mpr hne
  unfold uniformHeldCentreFaceWidth
  rw [sampleMin_eq_fin s hn' ω,sampleMax_eq_fin s hn' ω]
  refine ⟨by rw [lt_max_iff]; by_contra! h'; linarith,?_⟩
  intro i
  apply abs_le.mpr
  have h1 := le_max_left (m-UnivariateML.Endpoint.sampleMin hn' x) (UnivariateML.Endpoint.sampleMax hn' x-m)
  have h2 := le_max_right (m-UnivariateML.Endpoint.sampleMin hn' x) (UnivariateML.Endpoint.sampleMax hn' x-m)
  constructor <;> linarith [(UnivariateML.Endpoint.min_spec hn' x).1 i,(UnivariateML.Endpoint.max_spec hn' x).1 i]

/-- Inward errors of the best uniform-face centre and half-width. -/
theorem uniform_free_face_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(uniformFaceCentre s n ω-m),
      (n:ℝ)*(uniformFaceWidth s n ω-a))) atTop (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,-(z.1+z.2)/2))
      (fun _ ↦ P) ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
  have h := uniform_joint_limit (show m-a<m+a by linarith) s
  have he : m+a-(m-a)=2*a := by ring
  have h' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-(m-a)),
      (n:ℝ)*(m+a-sampleMax s n ω))) atTop id (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by simpa only [he] using h
  have hc : Continuous (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,-(z.1+z.2)/2)) := by fun_prop
  exact (h'.continuous_comp hc).congr (fun n ↦ ae_of_all _ fun ω ↦ by
    apply Prod.ext
    · change ((n:ℝ)*(sampleMin s n ω-(m-a))-(n:ℝ)*(m+a-sampleMax s n ω))/2 =
        (n:ℝ)*(uniformFaceCentre s n ω-m)
      unfold uniformFaceCentre; ring
    · change -((n:ℝ)*(sampleMin s n ω-(m-a))+(n:ℝ)*(m+a-sampleMax s n ω))/2 =
        (n:ℝ)*(uniformFaceWidth s n ω-a)
      unfold uniformFaceWidth; ring) (ae_of_all _ fun _ ↦ rfl)

theorem uniform_held_centre_face_limit {m a : ℝ} (ha : 0<a)
    (s : IIDSample P (uniformLaw (m-a) (m+a))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(uniformHeldCentreFaceWidth s n ω-a))
      atTop (fun z : ℝ×ℝ ↦ -min z.1 z.2) (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*a by positivity))
  have h := uniform_joint_limit (show m-a<m+a by linarith) s
  have he : m+a-(m-a)=2*a := by ring
  have h' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-(m-a)),
      (n:ℝ)*(m+a-sampleMax s n ω))) atTop id (fun _ ↦ P)
      ((expMeasure (1/(2*a))).prod (expMeasure (1/(2*a)))) := by simpa only [he] using h
  have hc : Continuous (fun z : ℝ×ℝ ↦ -min z.1 z.2) := by fun_prop
  exact (h'.continuous_comp hc).congr (fun n ↦ ae_of_all _ fun ω ↦ by
    change -min ((n:ℝ)*(sampleMin s n ω-(m-a))) ((n:ℝ)*(m+a-sampleMax s n ω)) =
      (n:ℝ)*(uniformHeldCentreFaceWidth s n ω-a)
    unfold uniformHeldCentreFaceWidth
    rw [←mul_min_of_nonneg _ _ (Nat.cast_nonneg n),←mul_neg]
    congr 1
    rcases le_total (m-sampleMin s n ω) (sampleMax s n ω-m) with h|h
    · rw [max_eq_right h,min_eq_right (by linarith)]
      ring
    · rw [max_eq_left h,min_eq_left (by linarith)]
      ring) (ae_of_all _ fun _ ↦ rfl)

/-- A finite free-centre MLE is necessarily inside the empirical
covering width. A path to the uniform face, not a finite parameter,
provides the comparison. -/
theorem uniform_free_finite_width_bound {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,∀ (q : Param), q∈fitDomain →
      IsMaxOn (fun p : Param ↦ likelihood (fun i : Fin n ↦ s.obs i ω) p.1 p.2.1 p.2.2)
        fitDomain q → q.1<uniformFaceWidth s n ω := by
  filter_upwards [uniform_free_cover s hn] with ω hw
  intro q hq hmax
  apply finite_width_lt_cover (by omega : 0<n) _ hw.1 hw.2 hq.1 hq.2
  intro b hb t ht
  exact hmax (show (b,uniformFaceCentre s n ω,t)∈fitDomain from ⟨hb.le,ht⟩)

theorem uniform_held_centre_finite_width_bound {m a : ℝ} (s : IIDSample P (uniformLaw (m-a) (m+a)))
    {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P,∀ (q : ℝ×ℝ), 0≤q.1 → 0<q.2 →
      IsMaxOn (fun p : ℝ×ℝ ↦ likelihood (fun i : Fin n ↦ s.obs i ω) p.1 m p.2)
        (Ici 0×ˢIoi 0) q → q.1<uniformHeldCentreFaceWidth s n ω := by
  filter_upwards [uniform_held_centre_cover s hn] with ω hw
  intro q hq hq' hmax
  apply finite_width_lt_cover (by omega : 0<n) _ hw.1 hw.2 hq hq'
  intro b hb t ht
  exact hmax (show (b,t)∈Ici (0:ℝ)×ˢIoi 0 from ⟨hb.le,ht⟩)

end Asymptotics.Bhatt
end
