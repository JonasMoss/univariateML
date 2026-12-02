module

public import Asymptotics.Monotone.Crossings
public import Asymptotics.Threshold.JumpScaleLimits
import all Asymptotics.Threshold.JumpScaleLimits

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Monotone

open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- JumpScale sign consistency, including plug-in residual arrays, using the
generic bracketing theorem on the positive scale chart. -/
theorem scale_root_consistency_of_signs
    (z : (n : ℕ) → Ω → Fin n → ℝ) (u : ℕ → Ω → ℝ)
    {a t c : ℝ} (ha : 0 < a) (ht : 0 < t)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧
      (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)}) atTop (𝓝 0))
    (hleft : ∀ l, 0 < l → l < t → ∃ L > c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) l)/(n:ℝ))
        atTop (fun _ ↦ L))
    (hright : ∀ r, t < r → ∃ R < c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) r)/(n:ℝ))
        atTop (fun _ ↦ R)) :
    Consistent P u t := by
  let score (n : ℕ) (w : Ω) (s : ℝ) := (∑ i, scaleFraction a (z n w i) s)-(n:ℝ)*c
  apply consistent_of_signs u t (Ioi 0) score (fun _ _ ↦ Ioi 0)
  · intro ε hε
    let δ := min (t/2) (ε/2)
    have hd : 0 < δ := lt_min (by positivity) (by positivity)
    have hdt : δ ≤ t/2 := min_le_left _ _
    have hde : δ ≤ ε/2 := min_le_right _ _
    let l := t-δ
    let r := t+δ
    have hl : 0 < l := by dsimp [l]; linarith
    have hlt : l < t := by dsimp [l]; linarith
    have htr : t < r := by dsimp [r]; linarith
    obtain ⟨L,hL,hLm⟩ := hleft l hl hlt
    obtain ⟨R,hR,hRm⟩ := hright r htr
    have hL' := (tendstoInMeasure_iff_norm.mp hLm) (L-c) (sub_pos.mpr hL)
    have hR' := (tendstoInMeasure_iff_norm.mp hRm) (c-R) (sub_pos.mpr hR)
    refine ⟨l,r,hl,ht.trans htr,by dsimp [l]; linarith,hlt,htr,by dsimp [r]; linarith,?_⟩
    have hs := hL'.add hR'
    simp only [add_zero] at hs
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hs
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    refine (measure_mono (t := {ω | L-c ≤ ‖(∑ i, scaleFraction a (z n ω i) l)/(n:ℝ)-L‖} ∪
      {ω | c-R ≤ ‖(∑ i, scaleFraction a (z n ω i) r)/(n:ℝ)-R‖}) ?_).trans
      (measure_union_le _ _)
    intro w hw
    by_contra h
    have hbl : L-c > ‖(∑ i, scaleFraction a (z n w i) l)/(n:ℝ)-L‖ :=
      lt_of_not_ge (fun hh ↦ h (Or.inl hh))
    have hcr : c-R > ‖(∑ i, scaleFraction a (z n w i) r)/(n:ℝ)-R‖ :=
      lt_of_not_ge (fun hh ↦ h (Or.inr hh))
    rw [Real.norm_eq_abs] at hbl hcr
    have hn' : (0:ℝ) < n := Nat.cast_pos.mpr hn
    have hb : (n:ℝ)*c < (∑ i, scaleFraction a (z n w i) l) := by
      rw [mul_comm, ← lt_div_iff₀ hn']
      linarith [(abs_lt.mp hbl).1]
    have hc : (∑ i, scaleFraction a (z n w i) r) < (n:ℝ)*c := by
      rw [mul_comm, ← div_lt_iff₀ hn']
      linarith [(abs_lt.mp hcr).2]
    exact hw.elim (fun hh ↦ hh (Or.inr (sub_pos.mpr hb)))
      (fun hh ↦ hh ⟨ht.trans htr,sub_neg.mpr hc⟩)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hroot
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,sub_eq_zero.mpr h.2.2,?_,?_⟩
    · intro l hl r hr hlr
      apply sub_le_sub_right
      exact Finset.sum_le_sum (fun i _ ↦ scaleFraction_antitone ha (h.2.1 i) hl hlr)
    · intro l hl r hr _
      exact hr

variable [IsProbabilityMeasure P]

/-- The secant-linearized scale equation has the same root as the estimator;
the Gaussian transfer is applied to that equivalent score after the existing
model-specific expansion and moment identities. -/
theorem hcauchy_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^2).toNNReal) := by
  let law := jumpLaw μ (hcauchyDensity μ σ)
  let : IsProbabilityMeasure law := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hc,hexp⟩ := hcauchy_known_scale_expansion hσ sample m hmax
  let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
  let K := 4*σ
  let g := fun x ↦ K*(U x-1/2)
  obtain ⟨hmean,_,hvar⟩ := hcauchy_fraction_moments (μ:=μ) hσ
  have hLp := fraction_Lp (Q:=law) 1 (σ^2) μ one_pos (sq_pos_of_pos hσ)
  have hg : Measurable g := by dsimp [g,U,scaleFraction]; fun_prop
  have hgLp : MemLp g 2 law := (hLp.sub (memLp_const _)).const_mul _
  have hgmean : (∫ x, g x ∂law) = 0 := by
    dsimp [g]
    rw [integral_const_mul,integral_sub (hLp.integrable (by norm_num)) (integrable_const _),hmean]
    simp
  have hgvar : Var[g;law] = 2*σ^2 := by
    dsimp [g]
    rw [variance_const_mul,variance_sub_const hLp.aestronglyMeasurable,hvar]
    dsimp [K]
    ring
  have hZ := scale_score_clt sample g hg hgLp hgmean
  rw [hgvar] at hZ
  refine ⟨hc,?_⟩
  let r : ℕ → ℝ := fun n ↦ Real.sqrt n
  let Z := normalizedScore sample g
  let τ := (2*σ^2).toNNReal
  let W := fun (n : ℕ) (w : Ω) ↦ r n * (m.estimate n w-σ)
  let R := fun (n : ℕ) (w : Ω) ↦ W n w - Z n w
  have hR : TendstoInMeasure P R atTop (fun _ ↦ 0) := by
    simpa [R,W,r,Z,g,U,K,rootNError,smul_eq_mul] using hexp
  have hRm (n : ℕ) : AEMeasurable (R n) P :=
    (((m.measurable_estimate n).sub_const σ).aemeasurable.const_mul _).sub
      (hZ.forall_aemeasurable n)
  have h := gaussian_limit m.estimate Z σ 1 one_pos r
    (fun n ↦ (m.measurable_estimate n).aemeasurable)
    (by filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
        exact Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn))
    τ (fun v n w ↦ W n w-v) (fun _ ↦ R) (fun _ _ ↦ ∅)
    hZ (fun _ ↦ hR) (fun _ ↦ hRm)
    (by intro v n w; dsimp [R]; ring)
    (by intro v; simp)
    (by
      intro v
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
      apply ae_of_all
      intro w
      have hrn : 0 < r n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
      change (w ∈ (∅ : Set Ω) ∪ {w | 0 < W n w-v}) ↔ σ+v/r n < m.estimate n w
      simp only [empty_union, mem_ofPred_eq, sub_pos]
      dsimp [W]
      rw [← div_lt_iff₀' hrn]
      constructor <;> intro hh <;> linarith)
  have he : τ / (NNReal.mk ((1:ℝ)^2) (sq_nonneg 1)) = τ := by
    ext
    rw [NNReal.coe_div]
    change (τ : ℝ) / 1^2 = (τ : ℝ)
    norm_num
  have h' : TendstoInDistribution (fun n w ↦ r n * (m.estimate n w - σ))
      atTop id (fun _ ↦ P) (gaussianReal 0 τ) := by
    convert h using 1
    exact (congrArg (gaussianReal 0) he).symm
  exact h'.congr (fun n ↦ ae_of_all _ fun w ↦ by
    simp only [rootNError,smul_eq_mul,r]) (ae_of_all _ fun _ ↦ rfl)

end Asymptotics.Monotone

end
