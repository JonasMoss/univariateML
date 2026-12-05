module
public import Asymptotics.Families.Twopiece2MovingUniformDeterministic
public import Asymptotics.Families.Twopiece2MovingUniformRate

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformLimit
open Threshold Twopiece2MovingUniformGeometry

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ σ : ℝ}

def fitEvent (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : Prop :=
  1≤(m.estimate n w).2 ∧ ∀ c : ℝ, ∀ z≥(1:ℝ),
    UnivariateML.Ged.logLik z (fun i : Fin n ↦ s.obs i w) (c,σ)≤
      UnivariateML.Ged.logLik (m.estimate n w).2 (fun i : Fin n ↦ s.obs i w) ((m.estimate n w).1,σ)

noncomputable def scaledFit (m : EstimatorSequence Ω (ℝ×ℝ)) (μ : ℝ) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*((m.estimate n w).1-μ),(n:ℝ)*log n/(m.estimate n w).2)

noncomputable def scaledMid (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*(midpoint s n w-μ),(n:ℝ)*(1-radius s (sqrt 3*σ) n w))

/-- Simultaneous localization of both fitted coordinates, without
any hypothesized argmax tightness. -/
theorem joint_error (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ scaledFit m μ n w-scaledMid s n w)
      atTop (fun _ ↦ 0) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hwidth))
  have hlim := uniform_joint_limit hwidth s
  rw [tendstoInMeasure_iff_dist]
  intro δ hδ
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/5
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  have het : e≠∞ := ENNReal.div_ne_top ((min_le_right η 1).trans_lt (by norm_num)).ne (by norm_num)
  obtain ⟨r0,hr0,R',hR',M,hM,htight⟩ := Twopiece2HeldUniformDepth.tight_bounds hρ s e he het
  obtain ⟨R,hR,htail⟩ := boundedInProbability_of_limit hlim e he
  let W := R+1
  have hW : 0<W := by dsimp [W]; linarith
  obtain ⟨a,ha,hdet⟩ := Twopiece2MovingUniformDeterministic.endpoint_error hσ s hr0 hW hM hδ
  let B (n : ℕ) := {w | ∃ c v : ℝ, 1≤v ∧ v≤(n:ℝ)/a ∧
    0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ s.obs i w) (c,σ)+
      (n:ℝ)*log (2*(sqrt 3*σ))}
  have hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) :=
    Twopiece2MovingUniformRate.competitive_reciprocal_shape hσ s ha
  filter_upwards [eventually_gt_atTop (0:ℕ),hdet,htail,hfit.eventually (Iio_mem_nhds he),
    hB.eventually (Iio_mem_nhds he)] with n hn hnE hnTail hnfit hnB
  obtain ⟨hlow,_,hpow⟩ := htight n hn
  let L : Set Ω := {w | (n:ℝ)*Twopiece2HeldUniformDepth.depth s n w<r0}
  let H : Set Ω := {w | R<‖((n:ℝ)*(sampleMin s n w-(μ-ρ)),(n:ℝ)*(μ+ρ-sampleMax s n w))‖}
  let S : Set Ω := {w | M<Twopiece2HeldUniformPeel.powerSum s n (n:ℝ) w}
  let F : Set Ω := {w | ¬fitEvent s m n w}
  let U := (((F∪B n)∪L)∪H)∪S
  have hsub : ∀ᵐ w ∂P, w∈{w | δ≤dist (scaledFit m μ n w-scaledMid s n w) 0} → w∈U := by
    filter_upwards [Twopiece2HeldUniformDepth.observations_ae hρ s,
      GedUniformHeldMoments.finite_witness_ae hσ s hn] with w hw hfinite
    intro hbad
    by_contra! hnot
    have hnF : w∉F := fun h ↦ hnot (Or.inl (Or.inl (Or.inl (Or.inl h))))
    have hnB' : w∉B n := fun h ↦ hnot (Or.inl (Or.inl (Or.inl (Or.inr h))))
    have hnL : w∉L := fun h ↦ hnot (Or.inl (Or.inl (Or.inr h)))
    have hnH : w∉H := fun h ↦ hnot (Or.inl (Or.inr h))
    have hnS : w∉S := fun h ↦ hnot (Or.inr h)
    have hfitw : fitEvent s m n w := not_not.mp hnF
    let c := (m.estimate n w).1
    let v := (m.estimate n w).2
    have hv : (n:ℝ)/a≤v := by
      by_contra! hlt
      obtain ⟨z,hz,hzw⟩ := hfinite
      have hcomp := hfitw.2 μ z hz
      exact hnB' ⟨c,v,hfitw.1,hlt.le,by linarith⟩
    have hbound : ‖((n:ℝ)*(sampleMin s n w-(μ-ρ)),(n:ℝ)*(μ+ρ-sampleMax s n w))‖≤R :=
      le_of_not_gt hnH
    have hl : (n:ℝ)*(sampleMin s n w-(μ-ρ))≤W :=
      ((le_abs_self _).trans ((norm_fst_le _).trans hbound)).trans (by dsimp [W]; linarith)
    have hh : (n:ℝ)*(μ+ρ-sampleMax s n w)≤W :=
      ((le_abs_self _).trans ((norm_snd_le _).trans hbound)).trans (by dsimp [W]; linarith)
    obtain ⟨hc,hv'⟩ := hnE w c v hw (le_of_not_gt hnL) hl hh (le_of_not_gt hnS) hv hfitw.2
    change δ≤dist (scaledFit m μ n w-scaledMid s n w) 0 at hbad
    rw [dist_zero_right,Prod.norm_def] at hbad
    simp only [scaledFit,scaledMid,Prod.fst_sub,Prod.snd_sub,Real.norm_eq_abs] at hbad
    rw [show (n:ℝ)*(c-μ)-(n:ℝ)*(midpoint s n w-μ)=(n:ℝ)*(c-midpoint s n w) by ring] at hbad
    exact (not_lt_of_ge hbad) (max_lt hc hv')
  have hU : P U<η := by
    have h0 : P (F∪B n)<e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add hnfit hnB)
    have h1 : P ((F∪B n)∪L)<e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h0 hlow)
    have h2 : P (((F∪B n)∪L)∪H)<e+e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h1 hnTail)
    have h3 : P U<e+e+e+e+e :=
      (measure_union_le _ _).trans_lt (ENNReal.add_lt_add h2 hpow)
    have heq : e+e+e+e+e=min η 1 := by
      rw [← two_mul,← add_one_mul,← add_one_mul,← add_one_mul,
        show (2:ℝ≥0∞)+1+1+1=5 by norm_num]
      exact ENNReal.mul_div_cancel (by norm_num) (by norm_num)
    exact h3.trans_le (heq ▸ min_le_left _ _)
  exact (measure_mono_ae hsub).trans_lt hU

/-- GED at the uniform face with SD held, location free. The joint
law is a linear image of the independent exponential endpoint gaps. -/
theorem mle_limit (hσ : 0<σ)
    (s : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    let ρ := sqrt 3*σ
    let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*ρ by positivity))
    TendstoInDistribution (scaledFit m μ) atTop
      (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,(z.1+z.2)/(2*ρ))) (fun _ ↦ P)
      ((expMeasure (1/(2*ρ))).prod (expMeasure (1/(2*ρ)))) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0<2*ρ by positivity))
  have hab : μ-ρ<μ+ρ := by linarith
  have h := uniform_joint_limit hab s
  have he : μ+ρ-(μ-ρ)=2*ρ := by ring
  have h' : TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(sampleMin s n w-(μ-ρ)),
      (n:ℝ)*(μ+ρ-sampleMax s n w))) atTop id (fun _ ↦ P) ((expMeasure (1/(2*ρ))).prod (expMeasure (1/(2*ρ)))) := by
    simpa only [he] using h
  have hf : Continuous (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,(z.1+z.2)/(2*ρ))) := by fun_prop
  have hm : TendstoInDistribution (scaledMid s) atTop
      (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,(z.1+z.2)/(2*ρ))) (fun _ ↦ P)
      ((expMeasure (1/(2*ρ))).prod (expMeasure (1/(2*ρ)))) :=
    (h'.continuous_comp hf).congr
      (fun n ↦ ae_of_all _ fun w ↦ by
        apply Prod.ext
        · simp [scaledMid,Twopiece2MovingUniformGeometry.midpoint]; ring
        · simp [scaledMid,radius,ρ]; field_simp [show sqrt 3≠0 by positivity,hσ.ne']; ring)
      (ae_of_all _ fun _ ↦ rfl)
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ hm (joint_error hσ s m hfit)
    (fun n ↦ ((measurable_const.mul ((m.measurable_estimate n).fst.sub measurable_const)).prodMk
      (measurable_const.div (m.measurable_estimate n).snd)).aemeasurable)

#print axioms mle_limit
end Asymptotics.Twopiece2MovingUniformLimit
