module

public import Asymptotics.Families.GB2CubicSeparation

set_option linter.style.header false

/-! # Global localization, attainment and strict departure from double Pareto

The two separation bounds confine all competitive trials to a compact
subset of the rate and width chart. Compact attainment then gives a
global maximum over the full closed family. Every maximizing density
has a finite GB2 representation with probability tending to one.

## Deviations

The fit uses centered log excesses and a held minimum. All probability
statements concern simultaneous comparisons and allow finite-sample ties.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope LeftGB2DoubleParetoDrift SgedSubunit Face
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B : ℝ}

def competitors (s : IIDSample P (law A B)) (W : ℝ) (n : ℕ) (ω : Ω) :=
  {z : Triple × ℝ | z.1 ∈ fixedRateDomain ∧ 0 ≤ z.2 ∧
    jointLog n (data s ω) 0 (0,A,B) ≤ jointLog n (data s ω) z.2 (regular A B z.1) + W}

theorem confinement (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    (W : ℝ) {b : ℝ} (hb : 0 < b) :
    ∀ᶠ i in highProbability P, ∀ z ∈ competitors s W i.1 i.2, energy z.1 z.2 < b := by
  obtain ⟨η,hη,H⟩ := away_gap hA hB s hb
  have ht : Tendsto (fun n : ℕ ↦ W/n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  filter_upwards [H,highProbability_atTop P (ht.eventually (gt_mem_nhds hη))] with i hi hn
  rintro ⟨q,t⟩ ⟨hq,ht,hw⟩
  by_contra! he
  have h := hi q hq t ht he
  rw [mean_model,mean_truth] at h
  rw [div_eq_inv_mul] at hn
  have hh := mul_le_mul_of_nonneg_left hw (by positivity : 0 ≤ (i.1:ℝ)⁻¹)
  dsimp only at hh
  linarith only [h,hn,hh]

/-- Uniform bounds on all trials within a fixed total loss of truth or better. -/
theorem global_rates (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {W : ℝ} (hW : 0 ≤ W) {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∀ z ∈ competitors s W n ω,
      ‖z.1-center‖ ≤ M / sqrt (n:ℝ) ∧ z.2 ≤ step n*M} < η := by
  refine consistent_rates hA hB s hW ?_ hη
  intro b hb
  have h := highProbability_iff.mp (confinement hA hB s W hb)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hw hi
  exact hw fun z hz ↦ ⟨hz.1,hz.2.1,(hi z hz).le,hz.2.2⟩

def Global (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (z : Triple × ℝ) : Prop :=
  z.1 ∈ fixedRateDomain ∧ 0 ≤ z.2 ∧ ∀ D g, GB2Normal.ClosedTrial D g →
    (∀ j : Fin n, s.obs j ω ∈ D) →
    (∑ j ∈ Finset.range n, g (s.obs j ω)) ≤ jointLog n (data s ω) z.2 (regular A B z.1)

omit [IsProbabilityMeasure P] in
theorem Global.compare {s : IIDSample P (law A B)} {n : ℕ} {ω : Ω} {z : Triple × ℝ}
    (h : Global s n ω z) (hA : 0 < A) (hB : 0 < B)
    {q : Triple} (hq : q ∈ fixedRateDomain) {t : ℝ} (ht : 0 ≤ t) :
    jointLog n (data s ω) t (regular A B q) ≤ jointLog n (data s ω) z.2 (regular A B z.1) :=
  h.2.2 _ _ (model_closed hA hB hq ht) (fun _ ↦ mem_univ _)

omit [IsProbabilityMeasure P] in
theorem Global.competes {s : IIDSample P (law A B)} {n : ℕ} {ω : Ω} {z : Triple × ℝ}
    (h : Global s n ω z) (hA : 0 < A) (hB : 0 < B) : z ∈ competitors s 0 n ω := by
  refine ⟨h.1,h.2.1,?_⟩
  rw [add_zero,← regular_center]
  exact h.compare hA hB (fixedTruth_mem (sharpModel A B)) le_rfl

private theorem compact_winner (hA : 0 < A) (hB : 0 < B) (n : ℕ) (x : ℕ → ℝ) :
    ∃ z : Triple × ℝ, z.1 ∈ fixedRateDomain ∧ 0 ≤ z.2 ∧
      ∀ q : Triple, ∀ t : ℝ, 0 ≤ t → energy q t ≤ 1/4 →
      jointLog n x t (regular A B q) ≤ jointLog n x z.2 (regular A B z.1) := by
  let F := Metric.closedBall center (1/2)
  have hc : center ∈ F := Metric.mem_closedBall_self (by norm_num)
  have hf : F ⊆ fixedRateDomain := by
    intro q hq
    have hn : ‖q-center‖ ≤ 1/2 := by simpa [F,Metric.mem_closedBall,dist_eq_norm] using hq
    have h (i) := (PiLp.norm_apply_le (q-center) i).trans hn
    have h₁ : |q 1-1| ≤ 1/2 := by simpa [center] using h 1
    have h₂ : |q 2-1| ≤ 1/2 := by simpa [center] using h 2
    exact ⟨by linarith [(abs_le.mp h₁).1],by linarith [(abs_le.mp h₂).1]⟩
  let K : Search :=
    { region := regular A B '' F
      compact := (isCompact_closedBall _ _).image (by unfold regular; fun_prop)
      ne := ⟨_,center,hc,rfl⟩
      pos := by
        rintro _ ⟨q,hq,rfl⟩
        exact ⟨mul_pos hA (hf hq).1,mul_pos hB (hf hq).2⟩ }
  let I := Icc (0:ℝ) 1
  have hn : I.Nonempty := ⟨0,le_rfl,zero_le_one⟩
  have hu : ContinuousOn (maximum K n x) I := by
    apply continuousOn_iff_continuous_domRestrict.mpr
    exact maximum_cont K n (x := fun _ : I ↦ x) continuous_const continuous_subtype_val
      (fun u ↦ u.property.1)
  obtain ⟨u,hu,hm⟩ := isCompact_Icc.exists_isMaxOn hn hu
  obtain ⟨_,⟨w,hw,rfl⟩,heq,_⟩ := attained K n x hu.1
  refine ⟨(w,u),hf hw,hu.1,?_⟩
  intro q t ht he
  unfold energy at he
  have hk : q ∈ F := by
    rw [show F = Metric.closedBall center (1/2) from rfl,Metric.mem_closedBall,dist_eq_norm]
    nlinarith only [he,pow_nonneg ht 3]
  have ht' : t ≤ 1 := by
    by_contra! hh
    linarith only [one_lt_pow₀ hh (by decide : 3 ≠ 0),he,sq_nonneg ‖q-center‖]
  obtain ⟨p,_,hp,hp'⟩ := attained K n x ht
  have htu : maximum K n x t ≤ maximum K n x u := hm ⟨ht,ht'⟩
  rw [hp,heq] at htu
  exact (hp' _ ⟨q,hk,rfl⟩).trans htu

theorem global_attainment (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∀ᶠ i in highProbability P, ∃ z, Global s i.1 i.2 z := by
  obtain ⟨η,hη,H⟩ := other_gap hA hB s
  filter_upwards [H,confinement hA hB s 0 (show (0:ℝ) < 1/4 by norm_num)] with i hi hc
  obtain ⟨z,hq,ht,hm⟩ := compact_winner hA hB i.1 (data s i.2)
  have h₀ := hm center 0 le_rfl (by norm_num [energy])
  rw [regular_center] at h₀
  refine ⟨z,hq,ht,?_⟩
  intro D g hg hy
  rcases classify hA hB hg with he|⟨_,q,hq',t,ht',rfl⟩
  · have h := hi D g hg he hy
    rw [mean_truth,empiricalMean,smul_eq_mul] at h
    refine le_trans (le_of_not_gt fun hbad ↦ ?_) h₀
    have hu := mul_le_mul_of_nonneg_left hbad.le (by positivity : 0 ≤ (i.1:ℝ)⁻¹)
    linarith only [h,hu,hη]
  · change jointLog _ (data s i.2) t (regular A B q) ≤ _
    rcases le_total (jointLog i.1 (data s i.2) t (regular A B q))
      (jointLog i.1 (data s i.2) 0 (0,A,B)) with h|h
    · exact h.trans h₀
    exact hm q t ht' (hc (q,t) ⟨hq',ht',by simpa using h⟩).le

theorem global_positive (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) :
    ∀ᶠ i in highProbability P, ∀ z, Global s i.1 i.2 z → 0 < z.2 := by
  have h : ∀ᶠ i in highProbability P, ∃ q ∈ fixedRateDomain, ∃ u ∈ Ioc 0 (step i.1*1),
      (∀ z ∈ fixedRateDomain, jointLog i.1 (data s i.2) 0 (regular A B z) ≤
        jointLog i.1 (data s i.2) 0 (regular A B q)) ∧
      jointLog i.1 (data s i.2) 0 (regular A B q) <
        jointLog i.1 (data s i.2) u (regular A B q) :=
    highProbability_iff.mpr (beat_all_sharp hA hB one_pos s)
  filter_upwards [h] with i hi
  obtain ⟨q,hq,u,hu,hm,hg⟩ := hi
  intro z hz
  refine hz.2.1.lt_of_ne fun he ↦ ?_
  have hh := hz.compare hA hB hq hu.1.le
  rw [← he] at hh
  exact hg.not_ge (hh.trans (hm _ hz.1))

end
end Asymptotics.GB2Cubic
end
