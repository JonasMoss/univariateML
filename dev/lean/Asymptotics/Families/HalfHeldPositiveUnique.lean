module
public import Asymptotics.Families.HalfHeldSurvivorUniform

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfHeldPositiveUnique
abbrev K := Metric.closedBall (0:ℝ) 1

/-- For a positive mark x the denominator is bounded away from zero,
without changing the crossing loss where the numerator is positive. -/
noncomputable def mark {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R x : ℝ) : C(K,ℝ) :=
  if hx : 0<x then
    ⟨fun t ↦ (max (j*(R*(t:ℝ))-x) 0/(b*max (R*(t:ℝ)) (x/(2*j))))^v,by
      have hR : Continuous (fun t : K ↦ R*(t:ℝ)) := continuous_subtype_val.const_mul R
      apply Continuous.rpow_const
      · exact (((hR.const_mul j).sub continuous_const).max continuous_const).div
          ((hR.max continuous_const).const_mul b) (fun t ↦
            (mul_pos hb ((div_pos hx (mul_pos two_pos hj)).trans_le (le_max_right _ _))).ne')
      · exact fun _ ↦ Or.inr hv.le⟩
  else 0

theorem mark_measurable {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) :
    Measurable (fun z : ℝ×ℝ ↦ mark hv hb hj z.1 z.2) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro t
  have he : (fun z : ℝ×ℝ ↦ mark hv hb hj z.1 z.2 t)=
      (fun z : ℝ×ℝ ↦ if 0<z.2 then (max (j*(z.1*(t:ℝ))-z.2) 0/(b*max (z.1*(t:ℝ)) (z.2/(2*j))))^v else 0) := by
    funext z
    by_cases hx : 0<z.2 <;> simp [mark,hx]
  rw [he]
  exact Measurable.ite (measurableSet_lt measurable_const measurable_snd) (by fun_prop) measurable_const

theorem mark_scale {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (R x : ℝ)
    {s : ℝ} (hs : 0<s) (t : K) :
    mark hv hb hj (s*R) (s*x) t=mark hv hb hj R x t := by
  by_cases hx : 0<x
  · have hsx := mul_pos hs hx
    simp only [mark,dif_pos hx,dif_pos hsx,ContinuousMap.coe_mk]
    have h1 : j*(s*R*(t:ℝ))-s*x=s*(j*(R*(t:ℝ))-x) := by ring
    have h2 : s*R*(t:ℝ)=s*(R*(t:ℝ)) := by ring
    have h3 : s*x/(2*j)=s*(x/(2*j)) := by ring
    have hmax : max (s*(j*(R*(t:ℝ))-x)) 0=s*max (j*(R*(t:ℝ))-x) 0 := by
      rw [mul_max_of_nonneg _ _ hs.le,mul_zero]
    rw [h1,h2,h3,hmax,← mul_max_of_nonneg _ _ hs.le]
    congr 1
    have hD : 0<max (R*(t:ℝ)) (x/(2*j)) :=
      (div_pos hx (mul_pos two_pos hj)).trans_le (le_max_right _ _)
    field_simp [hs.ne',hb.ne',hD.ne']
  · have hsx : ¬0<s*x := not_lt_of_ge (mul_nonpos_of_nonneg_of_nonpos hs.le (not_lt.mp hx))
    simp [mark,hx,hsx]

noncomputable def criterion {k : ℕ} {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j)
    (c : ℝ) (z : ℝ×(Fin k→ℝ)) : C(K,ℝ) :=
  ⟨fun t ↦ c*z.1*(t:ℝ)-∑ i,mark hv hb hj z.1 (z.2 i) t,by
    exact (continuous_subtype_val.const_mul _).sub (continuous_finsetSum _ fun i _ ↦ (mark hv hb hj z.1 (z.2 i)).continuous)⟩

theorem criterion_measurable {k : ℕ} {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (c : ℝ) :
    Measurable (criterion (k:=k) hv hb hj c) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro t
  change Measurable (fun z : ℝ×(Fin k→ℝ) ↦ c*z.1*(t:ℝ)-∑ i,mark hv hb hj z.1 (z.2 i) t)
  exact (by fun_prop : Measurable (fun z : ℝ×(Fin k→ℝ) ↦ c*z.1*(t:ℝ))).sub
    (Finset.measurable_sum _ fun i _ ↦ (ContinuousMap.measurable_eval t).comp
      ((mark_measurable hv hb hj).comp (measurable_fst.prodMk ((measurable_pi_apply i).comp measurable_snd))))

def Bad {k : ℕ} {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (c : ℝ) : Set (ℝ×(Fin k→ℝ)) :=
  {z | 0<z.1 ∧ ∃ s t : K,s≠t ∧ IsMaxOn (criterion hv hb hj c z) univ s ∧ IsMaxOn (criterion hv hb hj c z) univ t}

theorem bad_measurable {k : ℕ} {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (c : ℝ) :
    MeasurableSet (Bad (k:=k) hv hb hj c) :=
  (measurableSet_lt measurable_const measurable_fst).inter
    (RateupArgmaxUnique.measurable_nonunique_max.preimage (criterion_measurable hv hb hj c))

theorem criterion_scale {k : ℕ} {v b j : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j)
    (c : ℝ) (z : ℝ×(Fin k→ℝ)) {scl : ℝ} (hscl : 0<scl) (t : K) :
    criterion hv hb hj c (scl•z) t=
      -(∑ i,mark hv hb hj z.1 (z.2 i) t)+(c*scl)*(z.1*(t:ℝ)) := by
  change c*(scl*z.1)*(t:ℝ)-∑ i,mark hv hb hj (scl*z.1) (scl*z.2 i) t=_
  simp_rw [mark_scale hv hb hj _ _ hscl]
  ring

/-- On every ray through the finite mark/radius space, there are only
countably many positive radial scalings with a nonunique window
maximizer. The argument is the injective linear tilt theorem. -/
theorem bad_ray_countable {k : ℕ} {v b j c : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hc : 0<c) (z : ℝ×(Fin k→ℝ)) :
    {scl : ℝ | 0<scl ∧ scl•z∈Bad hv hb hj c}.Countable := by
  by_cases hz : 0<z.1
  · let h (t : K) := -∑ i,mark hv hb hj z.1 (z.2 i) t
    let g (t : K) := z.1*(t:ℝ)
    have hg : Function.Injective g := fun s t hst ↦ Subtype.ext (mul_left_cancel₀ hz.ne' hst)
    let S := {a : ℝ | ∃ s t : K,s≠t ∧ IsMaxOn (fun u ↦ h u+a*g u) univ s ∧
      IsMaxOn (fun u ↦ h u+a*g u) univ t}
    have hS : S.Countable := RateupArgmaxUnique.exceptional_slopes_countable h g hg
    apply MapsTo.countable_of_injOn (f:=fun scl : ℝ ↦ c*scl) _ _ hS
    · intro scl hscl
      obtain ⟨s,t,hst,hs,ht⟩ := hscl.2.2
      refine ⟨s,t,hst,?_,?_⟩
      · intro u hu
        have hh := hs hu
        change criterion hv hb hj c (scl•z) u≤criterion hv hb hj c (scl•z) s at hh
        simp_rw [criterion_scale hv hb hj c z hscl.1] at hh
        exact hh
      · intro u hu
        have hh := ht hu
        change criterion hv hb hj c (scl•z) u≤criterion hv hb hj c (scl•z) t at hh
        simp_rw [criterion_scale hv hb hj c z hscl.1] at hh
        exact hh
    · intro x hx y hy he
      exact mul_left_cancel₀ hc.ne' he
  · have he : {scl : ℝ | 0<scl ∧ scl•z∈Bad hv hb hj c}=∅ := by
      ext scl; simp only [mem_setOf_eq,mem_empty_iff_false,iff_false,not_and]
      intro hscl hbad
      exact (not_lt_of_ge (mul_nonpos_of_nonneg_of_nonpos hscl.le (le_of_not_gt hz))) hbad.1
    simp [he]

/-- Lebesgue-null nonuniqueness: use Fubini along positive radial
dilations and Haar equivalence under a fixed nonzero dilation.
No polar-coordinate Jacobian is needed. -/
theorem bad_volume_zero {k : ℕ} {v b j c : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hc : 0<c) :
    (volume : Measure (ℝ×(Fin k→ℝ))) (Bad hv hb hj c)=0 := by
  let E := ℝ×(Fin k→ℝ)
  let μ : Measure ℝ := volume.restrict (Ioo 1 2)
  let B : Set E := Bad hv hb hj c
  have hB : MeasurableSet B := bad_measurable hv hb hj c
  have hmeas : MeasurableSet {p : ℝ×E | p.1•p.2∉B} :=
    hB.compl.preimage (measurable_fst.smul measurable_snd)
  have he : ∀ᵐ z : E ∂volume,∀ᵐ scl ∂μ,scl•z∉B := by
    apply ae_of_all _
    intro z
    have hnull := (bad_ray_countable hv hb hj hc z).measure_zero (μ:=volume)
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
theorem ae_radius_unique {v b j c : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hc : 0<c) :
    ∀ᵐ R : ℝ ∂volume,∀ k : ℕ,∀ᵐ u : Fin k→ℝ ∂volume,
      0<R→∀ s t : K,IsMaxOn (criterion hv hb hj c (R,u)) univ s→
        IsMaxOn (criterion hv hb hj c (R,u)) univ t→s=t := by
  apply ae_all_iff.mpr
  intro k
  have h : ∀ᵐ z : ℝ×(Fin k→ℝ) ∂volume,z∉Bad hv hb hj c := by
    rw [ae_iff]
    simpa using bad_volume_zero (k:=k) hv hb hj hc
  have he : ∀ᵐ R : ℝ ∂volume,∀ᵐ u : Fin k→ℝ ∂volume,(R,u)∉Bad hv hb hj c :=
    (Measure.ae_prod_iff_ae_ae (bad_measurable (k:=k) hv hb hj c).compl).mp h
  filter_upwards [he] with R hR
  filter_upwards [hR] with u hu hpos s t hs ht
  by_contra hne
  exact hu ⟨hpos,s,t,hne,hs,ht⟩


#print axioms ae_radius_unique
end Asymptotics.HalfHeldPositiveUnique
end
