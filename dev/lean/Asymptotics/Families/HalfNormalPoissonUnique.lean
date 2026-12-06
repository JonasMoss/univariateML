module
public import Asymptotics.Families.HalfFaceNormalProfile
public import Asymptotics.Families.RateupArgmaxUnique
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfNormalPoissonUnique
open HalfFaceNormalProfile
abbrev K := Metric.closedBall (0:ℝ) 1

/-- The finite Poisson-mark objective, maximizing its negative profile.
The radius is included as a continuous coordinate so radial dilation
can resolve ties even at a window boundary. -/
noncomputable def criterion {k : ℕ} (c : ℝ) (z : ℝ×(Fin k→ℝ)) : C(K,ℝ) where
  toFun t := c*z.1*(t:ℝ)-root (∑ i, (max (z.1*(t:ℝ)-z.2 i) 0)^2)
  continuous_toFun := by
    apply Continuous.sub
    · exact continuous_subtype_val.const_mul _
    · apply root_continuous.comp
      exact continuous_finsetSum _ fun i _ ↦
        (((continuous_subtype_val.const_mul z.1).sub continuous_const).max continuous_const).pow 2

theorem criterion_cont {k : ℕ} (c : ℝ) : Continuous (criterion (k:=k) c) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun q : (ℝ×(Fin k→ℝ))×K ↦
    c*q.1.1*(q.2:ℝ)-root (∑ i, (max (q.1.1*(q.2:ℝ)-q.1.2 i) 0)^2))
  have hR : Continuous (fun p : (ℝ×(Fin k→ℝ))×K ↦ p.1.1*(p.2:ℝ)) :=
    (continuous_fst.comp continuous_fst).mul (continuous_subtype_val.comp continuous_snd)
  apply Continuous.sub
  · convert hR.const_mul c using 1
    funext q; ring
  · exact root_continuous.comp (continuous_finsetSum _ fun i _ ↦
      ((hR.sub ((continuous_apply i).comp (continuous_snd.comp continuous_fst))).max continuous_const).pow 2)

def Bad {k : ℕ} (c : ℝ) : Set (ℝ×(Fin k→ℝ)) :=
  {z | 0<z.1 ∧ ∃ s t : K,s≠t ∧ IsMaxOn (criterion c z) univ s ∧ IsMaxOn (criterion c z) univ t}

theorem bad_measurable {k : ℕ} (c : ℝ) : MeasurableSet (Bad (k:=k) c) := by
  exact (measurableSet_lt measurable_const measurable_fst).inter
    (RateupArgmaxUnique.measurable_nonunique_max.preimage (criterion_cont c).measurable)

theorem criterion_scale {k : ℕ} (c : ℝ) (z : ℝ×(Fin k→ℝ)) {scl : ℝ} (hscl : 0<scl) (t : K) :
    criterion c (scl•z) t=
      scl^(2/3:ℝ)*(-root (∑ i, (max (z.1*(t:ℝ)-z.2 i) 0)^2)+
        (c*scl^(1/3:ℝ))*(z.1*(t:ℝ))) := by
  change c*(scl*z.1)*(t:ℝ)-root (∑ i, (max ((scl*z.1)*(t:ℝ)-scl*z.2 i) 0)^2)=_
  have he (i : Fin k) : max ((scl*z.1)*(t:ℝ)-scl*z.2 i) 0=scl*max (z.1*(t:ℝ)-z.2 i) 0 := by
    rw [mul_max_of_nonneg _ _ hscl.le,mul_zero]
    congr 1
    ring
  simp_rw [he,mul_pow,← Finset.mul_sum]
  unfold root
  rw [mul_rpow (sq_nonneg scl) (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _),← rpow_natCast,← rpow_mul hscl.le]
  have h2 : (2:ℝ)*(1/3)=2/3 := by ring
  norm_num only [Nat.cast_ofNat,h2]
  have hpow : scl^(2/3:ℝ)*scl^(1/3:ℝ)=scl := by
    rw [← rpow_add hscl,show (2/3:ℝ)+1/3=1 by ring,rpow_one]
  calc
    _ = c*scl*z.1*(t:ℝ)-scl^(2/3:ℝ)*(∑ i, max (z.1*(t:ℝ)-z.2 i) 0 ^ 2)^(1/3:ℝ) := by ring
    _ = c*(scl^(2/3:ℝ)*scl^(1/3:ℝ))*z.1*(t:ℝ)-scl^(2/3:ℝ)*(∑ i, max (z.1*(t:ℝ)-z.2 i) 0 ^ 2)^(1/3:ℝ) := by rw [hpow]
    _ = _ := by ring

/-- On every ray through the finite mark/radius space, there are only
countably many positive radial scalings with a nonunique window
maximizer. The argument is the injective linear tilt theorem. -/
theorem bad_ray_countable {k : ℕ} {c : ℝ} (hc : 0<c) (z : ℝ×(Fin k→ℝ)) :
    {scl : ℝ | 0<scl ∧ scl•z∈Bad c}.Countable := by
  by_cases hz : 0<z.1
  · let h (t : K) := -root (∑ i, (max (z.1*(t:ℝ)-z.2 i) 0)^2)
    let g (t : K) := z.1*(t:ℝ)
    have hg : Function.Injective g := fun s t hst ↦ Subtype.ext (mul_left_cancel₀ hz.ne' hst)
    let S := {a : ℝ | ∃ s t : K,s≠t ∧ IsMaxOn (fun u ↦ h u+a*g u) univ s ∧
      IsMaxOn (fun u ↦ h u+a*g u) univ t}
    have hS : S.Countable := RateupArgmaxUnique.exceptional_slopes_countable h g hg
    apply MapsTo.countable_of_injOn (f:=fun scl : ℝ ↦ c*scl^(1/3:ℝ)) _ _ hS
    · intro scl hscl
      obtain ⟨s,t,hst,hs,ht⟩ := hscl.2.2
      refine ⟨s,t,hst,?_,?_⟩
      · intro u hu
        have hh := hs hu
        change criterion c (scl•z) u≤criterion c (scl•z) s at hh
        simp_rw [criterion_scale c z hscl.1] at hh
        exact (le_of_mul_le_mul_left hh (rpow_pos_of_pos hscl.1 _))
      · intro u hu
        have hh := ht hu
        change criterion c (scl•z) u≤criterion c (scl•z) t at hh
        simp_rw [criterion_scale c z hscl.1] at hh
        exact (le_of_mul_le_mul_left hh (rpow_pos_of_pos hscl.1 _))
    · intro x hx y hy he
      have hxy := mul_left_cancel₀ hc.ne' he
      rcases lt_trichotomy x y with hlt|heq|hlt
      · exact False.elim ((ne_of_lt (rpow_lt_rpow hx.1.le hlt (by norm_num : 0<(1/3:ℝ)))) hxy)
      · exact heq
      · exact False.elim ((ne_of_lt (rpow_lt_rpow hy.1.le hlt (by norm_num : 0<(1/3:ℝ)))) hxy.symm)
  · have he : {scl : ℝ | 0<scl ∧ scl•z∈Bad c}=∅ := by
      ext scl; simp only [mem_setOf_eq,mem_empty_iff_false,iff_false,not_and]
      intro hscl hbad
      exact (not_lt_of_ge (mul_nonpos_of_nonneg_of_nonpos hscl.le (le_of_not_gt hz))) hbad.1
    simp [he]

/-- Lebesgue-null nonuniqueness: use Fubini along positive radial
dilations and Haar equivalence under a fixed nonzero dilation.
No polar-coordinate Jacobian is needed. -/
theorem bad_volume_zero {k : ℕ} {c : ℝ} (hc : 0<c) :
    (volume : Measure (ℝ×(Fin k→ℝ))) (Bad c)=0 := by
  let E := ℝ×(Fin k→ℝ)
  let μ : Measure ℝ := volume.restrict (Ioo 1 2)
  let B : Set E := Bad c
  have hB : MeasurableSet B := bad_measurable c
  have hmeas : MeasurableSet {p : ℝ×E | p.1•p.2∉B} :=
    hB.compl.preimage (measurable_fst.smul measurable_snd)
  have he : ∀ᵐ z : E ∂volume,∀ᵐ scl ∂μ,scl•z∉B := by
    apply ae_of_all _
    intro z
    have hnull := (bad_ray_countable hc z).measure_zero (μ:=volume)
    rw [ae_iff]
    rw [show {a : ℝ | ¬a•z∉B}=(fun a : ℝ ↦ a•z) ⁻¹' B by ext a; simp]
    unfold μ
    rw [Measure.restrict_apply (hB.preimage (show Measurable (fun scl : ℝ ↦ scl•z) from measurable_id.smul measurable_const))]
    apply measure_mono_null _ hnull
    intro scl hscl
    exact ⟨by linarith [hscl.2.1],hscl.1⟩
  have he' : ∀ᵐ scl ∂μ,∀ᵐ z : E ∂volume,scl•z∉B := (Measure.ae_ae_comm hmeas).2 he
  have hpos : ∀ᵐ scl ∂μ,0<scl := by
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioo (a:=1) (b:=2))] with scl hscl
    exact zero_lt_one.trans hscl.1
  haveI : NeBot (ae μ) := by
    apply ae_neBot.mpr
    intro hzero
    have hh := congrArg (fun m : Measure ℝ ↦ m univ) hzero
    unfold μ at hh
    rw [Measure.restrict_apply_univ] at hh
    simp at hh
  obtain ⟨scl,hscl,hscl'⟩ := (hpos.and he').exists
  have hnull : (volume : Measure E) ((scl•·) ⁻¹' B)=0 := by
    have h := ae_iff.mp hscl'
    rw [show (scl•·) ⁻¹' B={a : E | scl•a∈B} by ext a; rfl]
    simpa only [not_not] using h
  letI : Measure.IsAddHaarMeasure (volume : Measure E) := by
    change Measure.IsAddHaarMeasure ((volume : Measure ℝ).prod (volume : Measure (Fin k→ℝ)))
    infer_instance
  rw [Measure.addHaar_preimage_smul volume hscl.ne'] at hnull
  have hn : ENNReal.ofReal |(scl ^ Module.finrank ℝ E)⁻¹|≠0 :=
    (ENNReal.ofReal_pos.mpr (abs_pos.mpr (inv_ne_zero (pow_ne_zero _ hscl.ne')))).ne'
  exact (mul_eq_zero.mp hnull).resolve_left hn

/-- For almost every positive deterministic window radius, the
finite-mark criterion has a unique maximizer for Lebesgue-almost every
mark vector, simultaneously for every finite number of marks. -/
theorem ae_radius_unique {c : ℝ} (hc : 0<c) :
    ∀ᵐ R : ℝ ∂volume,∀ k : ℕ,∀ᵐ u : Fin k→ℝ ∂volume,
      0<R→∀ s t : K,IsMaxOn (criterion c (R,u)) univ s→
        IsMaxOn (criterion c (R,u)) univ t→s=t := by
  apply ae_all_iff.mpr
  intro k
  have h : ∀ᵐ z : ℝ×(Fin k→ℝ) ∂volume,z∉Bad c := by
    rw [ae_iff]
    simpa using bad_volume_zero (k:=k) hc
  have he : ∀ᵐ R : ℝ ∂volume,∀ᵐ u : Fin k→ℝ ∂volume,(R,u)∉Bad c :=
    (Measure.ae_prod_iff_ae_ae (bad_measurable (k:=k) c).compl).mp h
  filter_upwards [he] with R hR
  filter_upwards [hR] with u hu hpos s t hs ht
  by_contra hne
  exact hu ⟨hpos,s,t,hne,hs,ht⟩

#print axioms ae_radius_unique
#print axioms bad_volume_zero
end Asymptotics.HalfNormalPoissonUnique
end
