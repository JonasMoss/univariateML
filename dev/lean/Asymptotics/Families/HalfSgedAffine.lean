module
public import Asymptotics.Families.HalfHeldScaleTransfer

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfSgedAffine
open SgedKernel (Parameter)
open SgedRegular (halfMoment secondMoment)
open SgedHalfFaceExperiment (halfLaw)
open HalfHeldCrossingRate (translatedLaw toInward toPhysical inward_physical)

def domain : Set Parameter := {q | 0<q.1 ∧ 0≤q.2.2.1 ∧ 0≤q.2.2.2 ∧ 0<q.2.2.1+q.2.2.2}

noncomputable def density (q : Parameter) (x : ℝ) : ℝ :=
  if (x<q.2.1 ∧ q.2.2.1=0) ∨ (q.2.1<x ∧ q.2.2.2=0) then 0
  else exp (-(SgedKernel.loss x q))/((q.2.2.1+q.2.2.2)*Gamma (1+1/q.1))

noncomputable def mean (q : Parameter) := q.2.1+halfMoment q.1*(q.2.2.2-q.2.2.1)
noncomputable def variance (q : Parameter) :=
  secondMoment q.1*q.2.2.1*q.2.2.2+(secondMoment q.1-halfMoment q.1^2)*(q.2.2.2-q.2.2.1)^2
noncomputable def sd (q : Parameter) := sqrt (variance q)

noncomputable def inward (right : Bool) (e : ℝ) (q : Parameter) : Parameter :=
  (q.1,toInward right e q.2.1,if right then q.2.2.1 else q.2.2.2,
    if right then q.2.2.2 else q.2.2.1)
noncomputable def outward (right : Bool) (e : ℝ) (q : Parameter) : Parameter :=
  (q.1,toPhysical right e q.2.1,if right then q.2.2.1 else q.2.2.2,
    if right then q.2.2.2 else q.2.2.1)
noncomputable def scale (b : ℝ) (q : Parameter) : Parameter :=
  (q.1,q.2.1/b,q.2.2.1/b,q.2.2.2/b)

theorem scale_mem {b : ℝ} (hb : 0<b) {q : Parameter} (hq : q∈domain) : scale b q∈domain := by
  exact ⟨hq.1,div_nonneg hq.2.1 hb.le,div_nonneg hq.2.2.1 hb.le,
    by change 0<q.2.2.1/b+q.2.2.2/b; rw [← add_div]; exact div_pos hq.2.2.2 hb⟩

theorem inward_mem (right : Bool) (e : ℝ) {q : Parameter} (hq : q∈domain) : inward right e q∈domain := by
  cases right
  · exact ⟨hq.1,hq.2.2.1,hq.2.1,by simpa [inward,add_comm] using hq.2.2.2⟩
  · exact hq

theorem outward_mem (right : Bool) (e : ℝ) {q : Parameter} (hq : q∈domain) : outward right e q∈domain := by
  cases right
  · exact ⟨hq.1,hq.2.2.1,hq.2.1,by simpa [outward,add_comm] using hq.2.2.2⟩
  · exact hq

theorem inward_outward (right : Bool) (e : ℝ) (q : Parameter) :
    inward right e (outward right e q)=q := by
  cases right <;> simp [inward,outward,inward_physical]

theorem scale_inverse {b : ℝ} (hb : 0<b) (q : Parameter) : scale b (scale b⁻¹ q)=q := by
  simp [scale,div_inv_eq_mul,hb.ne']

theorem mean_scale {b : ℝ} (hb : 0<b) (q : Parameter) : mean (scale b q)=mean q/b := by
  unfold mean scale
  dsimp only
  ring

theorem variance_scale {b : ℝ} (hb : 0<b) (q : Parameter) : variance (scale b q)=variance q/b^2 := by
  unfold variance scale
  dsimp only
  ring

theorem sd_scale {b : ℝ} (hb : 0<b) (q : Parameter) : sd (scale b q)=sd q/b := by
  unfold sd
  rw [variance_scale hb,sqrt_div' (variance q) (sq_nonneg b),sqrt_sq hb.le]

theorem mean_inward (right : Bool) (e : ℝ) (q : Parameter) :
    mean (inward right e q)=toInward right e (mean q) := by
  cases right <;> simp [mean,inward,toInward] <;> ring

theorem variance_inward (right : Bool) (e : ℝ) (q : Parameter) :
    variance (inward right e q)=variance q := by
  cases right <;> simp [variance,inward] <;> ring

theorem sd_inward (right : Bool) (e : ℝ) (q : Parameter) :
    sd (inward right e q)=sd q := by unfold sd; rw [variance_inward]

theorem density_scale {b : ℝ} (hb : 0<b) (q : Parameter) (x : ℝ) :
    density (scale b q) (x/b)=b*density q x := by
  have hlt : x/b<q.2.1/b ↔ x<q.2.1 := div_lt_div_iff_of_pos_right hb
  have hgt : q.2.1/b<x/b ↔ q.2.1<x := div_lt_div_iff_of_pos_right hb
  have he : SgedKernel.loss (x/b) (scale b q)=SgedKernel.loss x q := by
    unfold SgedKernel.loss scale
    dsimp only
    have hmax (z : ℝ) : max (z/b) 0=max z 0/b := by
      simp only [div_eq_mul_inv]
      rw [max_mul_of_nonneg _ _ (inv_nonneg.mpr hb.le),zero_mul]
    rw [← sub_div,← sub_div,hmax,hmax]
    simp [div_div_div_cancel_right₀ hb.ne']
  unfold density
  rw [he]
  simp only [scale,hlt,hgt,div_eq_zero_iff,hb.ne',or_false]
  split
  · simp
  · rw [← add_div]
    by_cases hz : q.2.2.1+q.2.2.2=0
    · simp [hz]
    · by_cases hg : Gamma (1+1/q.1)=0
      · rw [hg]; simp
      · field_simp [hb.ne',hz,hg]

theorem density_inward (right : Bool) (e : ℝ) (q : Parameter) (x : ℝ) :
    density (inward right e q) (toInward right e x)=density q x := by
  cases right
  · have hlt : e-x<e-q.2.1 ↔ q.2.1<x := by constructor <;> intro h <;> linarith
    have hgt : e-q.2.1<e-x ↔ x<q.2.1 := by constructor <;> intro h <;> linarith
    have h₁ : e-q.2.1-(e-x)=x-q.2.1 := by ring
    have h₂ : e-x-(e-q.2.1)=q.2.1-x := by ring
    simp [density,inward,toInward,hlt,hgt,SgedKernel.loss,h₁,h₂,add_comm,or_comm]
  · have hlt : x-e<q.2.1-e ↔ x<q.2.1 := by constructor <;> intro h <;> linarith
    have hgt : q.2.1-e<x-e ↔ q.2.1<x := by constructor <;> intro h <;> linarith
    simp [density,inward,toInward,hlt,hgt,SgedKernel.loss]

/-- All eight held masks, relative to a common truth. No shape or scale
normalization is imposed on the original maximizer. -/
def held (hm hv hs : Bool) (truth q : Parameter) :=
  (hm=true→mean q=mean truth) ∧ (hv=true→q.1=truth.1) ∧ (hs=true→sd q=sd truth)

theorem held_scale {b : ℝ} (hb : 0<b) (hm hv hs : Bool) (truth q : Parameter) :
    held hm hv hs (scale b truth) (scale b q) ↔ held hm hv hs truth q := by
  unfold held
  rw [mean_scale hb,mean_scale hb,sd_scale hb,sd_scale hb]
  simp only [scale,div_left_inj₀ hb.ne']

theorem held_inward (right : Bool) (e : ℝ) (hm hv hs : Bool) (truth q : Parameter) :
    held hm hv hs (inward right e truth) (inward right e q) ↔ held hm hv hs truth q := by
  unfold held
  rw [mean_inward,mean_inward,sd_inward,sd_inward]
  cases right <;> simp [inward,toInward]

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def globalFit (hm hv hs : Bool) (truth : Parameter) {ν : Measure ℝ}
    (s : IIDSample P ν) (n : ℕ) (ω : Ω) (q : Parameter) :=
  q∈domain ∧ held hm hv hs truth q ∧ ∀ p∈domain,held hm hv hs truth p→
      (∏ i∈Finset.range n,density p (s.obs i ω))≤∏ i∈Finset.range n,density q (s.obs i ω)

theorem scaled_fit {v b : ℝ} (hv : 0<v) (hb : 0<b) (hm hν hs : Bool)
    (truth : Parameter) (s : IIDSample P (halfLaw v b)) (n : ℕ) (ω : Ω) {q : Parameter}
    (hf : globalFit hm hν hs truth s n ω q) :
    globalFit hm hν hs (scale b truth) (HalfHeldScaleTransfer.scaledSample hv hb s) n ω (scale b q) := by
  refine ⟨scale_mem hb hf.1,(held_scale hb _ _ _ _ _).mpr hf.2.1,fun p hp hh ↦ ?_⟩
  let p' := scale b⁻¹ p
  have hpi : scale b p'=p := scale_inverse hb p
  have hp' : p'∈domain := scale_mem (inv_pos.mpr hb) hp
  have hh' : held hm hν hs truth p' := (held_scale hb _ _ _ _ _).mp (by rwa [hpi])
  have ho := hf.2.2 p' hp' hh'
  have he (i : ℕ) : (HalfHeldScaleTransfer.scaledSample hv hb s).obs i ω=s.obs i ω/b := rfl
  simp_rw [he,← hpi,density_scale hb,Finset.prod_mul_distrib,Finset.prod_const,Finset.card_range]
  exact mul_le_mul_of_nonneg_left ho (pow_nonneg hb.le _)

/-- Exact normalization of the optimizer for every held mask and both
oriented half-law truths. This transfers a global fit, not a local
likelihood equation; it is therefore usable independently of the
remaining escape-control proofs. -/
theorem inward_fit {v b : ℝ} (right : Bool) (e : ℝ) (hm hv hs : Bool) (truth : Parameter)
    (s : IIDSample P (translatedLaw right e v b)) (n : ℕ) (ω : Ω) {q : Parameter}
    (hf : globalFit hm hv hs truth s n ω q) :
    globalFit hm hv hs (inward right e truth) (HalfHeldScaleTransfer.inwardSample right e s) n ω (inward right e q) := by
  refine ⟨inward_mem right e hf.1,(held_inward right e _ _ _ _ _).mpr hf.2.1,fun p hp hh ↦ ?_⟩
  let p' := outward right e p
  have hpi : inward right e p'=p := inward_outward right e p
  have hp' : p'∈domain := outward_mem right e hp
  have hh' : held hm hv hs truth p' := (held_inward right e _ _ _ _ _).mp (by rwa [hpi])
  have ho := hf.2.2 p' hp' hh'
  have he (i : ℕ) : (HalfHeldScaleTransfer.inwardSample right e s).obs i ω=toInward right e (s.obs i ω) := rfl
  simp_rw [he,← hpi,density_inward]
  exact ho

end Sample
#print axioms scaled_fit
#print axioms inward_fit
#print axioms density_scale
end Asymptotics.HalfSgedAffine
end
