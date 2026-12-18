module

public import Asymptotics.Chaining.Local
public import Asymptotics.Confine.Basic

set_option linter.style.header false

/-! # Local comparison with moving support

The empirical criterion is allowed to be extended-real outside feasible
neighborhoods. Localization uses a one-sided quadratic bound on competitors;
the local Gaussian comparison only needs values at the estimate and the
quadratic oracle, on a common good event.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.MovingSupport

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- A union bound for clearance of a shrinking observation exclusion set.
No independence is needed for this step. -/
theorem clearance_failure_le {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (s : IIDSample P ν) (n : ℕ) (A : Set X) (hA : MeasurableSet A) :
    P {w | ∃ i : Fin n, s.obs i w ∈ A} ≤ (n : ℝ≥0∞) * ν A := by
  rw [show {w | ∃ i : Fin n, s.obs i w ∈ A} =
      ⋃ i : Fin n, s.obs i ⁻¹' A by ext w; simp]
  have h := measure_iUnion_le (μ := P) (fun i : Fin n ↦ s.obs i ⁻¹' A)
  have he (i : Fin n) : P (s.obs i ⁻¹' A) = ν A := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable hA, (s.law i).map_eq]
  simp_rw [he] at h
  simpa [tsum_fintype, Finset.sum_const, nsmul_eq_mul] using h

theorem clearance_failure_tendsto {X : Type*} [MeasurableSpace X] {ν : Measure X}
    (s : IIDSample P ν) (A : ℕ → Set X) (hA : ∀ n, MeasurableSet (A n))
    (hrare : Tendsto (fun n : ℕ ↦ (n : ℝ≥0∞) * ν (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n, s.obs i w ∈ A n}) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hrare
    (Eventually.of_forall fun _ ↦ bot_le)
    (Eventually.of_forall fun n ↦ clearance_failure_le s n (A n) (hA n))

variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- Root-n localization follows from an upper quadratic bound at the
competitive estimate. In root-n coordinates, the linear coefficient is
tight and the total-likelihood slack is bounded in probability.
The bound is required only on events whose failure probability vanishes. -/
theorem bounded_of_curvature [IsProbabilityMeasure P]
    {a u : ℕ → Ω → E} {G : ℕ → Set Ω} {k C : ℝ}
    (hk : 0 < k) (hC : 0 ≤ C) (hu : BoundedInProbability P u)
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hbound : ∀ n w, w ∈ G n →
      k * ‖a n w‖^2 ≤ ⟪u n w,a n w⟫ + C) :
    BoundedInProbability P a := by
  intro η hη
  have hη' : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hu (η/2) hη'
  let M := (R+C+1)/k+1
  have hM : 0 ≤ M := by dsimp [M]; positivity
  refine ⟨M,hM,?_⟩
  filter_upwards [hRt,hG.eventually (Iio_mem_nhds hη')] with n hn hg
  have hsub : {w | M < ‖a n w‖} ⊆ {w | R < ‖u n w‖} ∪ (G n)ᶜ := by
    intro w hw
    by_contra h
    have h1 : ‖u n w‖ ≤ R := le_of_not_gt (fun h' ↦ h (Or.inl h'))
    have h2 : w ∈ G n := by by_contra h'; exact h (Or.inr h')
    have ha : M < ‖a n w‖ := hw
    have h3 := hbound n w h2
    have h4 := real_inner_le_norm (u n w) (a n w)
    have h5 := mul_le_mul_of_nonneg_right h1 (norm_nonneg (a n w))
    have h6 : R+C+1 < k*‖a n w‖ := by
      have hh := (div_lt_iff₀ hk).mp (show (R+C+1)/k < ‖a n w‖ by dsimp [M] at ha; linarith)
      linarith
    have h7 : 1 ≤ ‖a n w‖ := by
      have hh : 0 ≤ (R+C+1)/k := by positivity
      dsimp [M] at ha
      linarith
    have h8 := mul_lt_mul_of_pos_right h6 (show 0 < ‖a n w‖ by linarith)
    nlinarith [mul_nonneg hC (sub_nonneg.mpr h7)]
  calc
    _ ≤ P ({w | R < ‖u n w‖} ∪ (G n)ᶜ) := measure_mono hsub
    _ ≤ P {w | R < ‖u n w‖} + P (G n)ᶜ := measure_union_le _ _
    _ < η := by
      have h := ENNReal.add_lt_add hn hg
      simpa [ENNReal.add_halves] using h

/-- Tight root-n coordinates fit in any deterministic window growing on
the root-n scale. This is the step that converts localization into
support-safe shrinking neighborhoods. -/
theorem tight_shrinking_window [IsProbabilityMeasure P]
    {a : ℕ → Ω → E} (ha : BoundedInProbability P a)
    {r : ℕ → ℝ} (hr : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r n) atTop atTop) :
    Tendsto (fun n : ℕ ↦ P {w | Real.sqrt (n:ℝ)*r n ≤ ‖a n w‖}) atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,_,hR⟩ := ha η hη
  filter_upwards [hR,hr.eventually (eventually_gt_atTop R)] with n hn hn'
  exact (measure_mono (fun _ hw ↦ hn'.trans_le hw)).trans_lt hn

/-- The final local comparison, an instance of `LocalLaw.tendsto_of_comparison`.
The two criterion values can come from shrinking feasible balls, without a
real extension on a fixed ball. The errors are relative quadratic errors at
the estimate and oracle, and the estimate may lose slack `ε`. -/
theorem limit_of_local_comparison_slack [IsProbabilityMeasure P]
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {a b : ℕ → Ω → E} (ha : ∀ n, AEMeasurable (a n) P)
    (hb : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    {k : ℝ} (hk : 0 < k)
    {qa qb Aa Ab : ℕ → Ω → ℝ}
    (hgood : ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(‖a n w‖+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(‖b n w‖+‖b n w‖^2) ∧ Aa n w ≤ Ab n w + ε) :
    TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) ∧
      TendstoInDistribution a atTop Z (fun _ ↦ P) Q := by
  suffices hlin : TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) from
    ⟨hlin, limit_of_sub_tendstoInMeasure hb ha hlin⟩
  refine (LocalLaw.tendsto_of_comparison (qa := qa) (qb := qb) (Aa := Aa) (Ab := Ab) hk
    (boundedInProbability_of_limit hb)
    fun ε hε R η hη ↦ ?_).1
  obtain ⟨G, hG, hG'⟩ := hgood (ε/2) (half_pos hε)
  filter_upwards [hG.eventually (Iio_mem_nhds hη)] with n hn
  refine ⟨G n, hn, fun w hw _ ↦ ?_⟩
  obtain ⟨hgap, hA, hB, hAB⟩ := hG' n w hw
  have hrel (x : ℝ) : ε/2*(x+x^2) ≤ ε*(1+x^2) := by
    nlinarith [mul_nonneg hε.le (sq_nonneg (x - 1/2))]
  exact ⟨hgap, hA.trans (hrel _), hB.trans (hrel _), by linarith⟩

/-- `limit_of_local_comparison_slack` without slack. -/
theorem limit_of_local_comparison [IsProbabilityMeasure P]
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {a b : ℕ → Ω → E} (ha : ∀ n, AEMeasurable (a n) P)
    (hb : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    {k : ℝ} (hk : 0 < k)
    {qa qb Aa Ab : ℕ → Ω → ℝ}
    (hgood : ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(‖a n w‖+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(‖b n w‖+‖b n w‖^2) ∧ Aa n w ≤ Ab n w) :
    TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) ∧
      TendstoInDistribution a atTop Z (fun _ ↦ P) Q :=
  limit_of_local_comparison_slack ha hb hk fun ε hε ↦ (hgood ε hε).imp fun _ h ↦
    ⟨h.1, fun n w hw ↦ (h.2 n w hw).imp_right fun h1 ↦ h1.imp_right fun h2 ↦
      h2.imp_right fun h3 ↦ le_add_of_le_of_nonneg h3 hε.le⟩

/-- Assemble localization and shrinking-window comparison. The local
expansion is needed only inside the deterministic window on its good
event. A separate feasible-competitor curvature bound provides the
localization, so the shrinking-window premise is not circular. -/
theorem limit_of_shrinking_window [IsProbabilityMeasure P]
    {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → E}
    {a b u : ℕ → Ω → E} (ha : ∀ n, AEMeasurable (a n) P)
    (hb : TendstoInDistribution b atTop Z (fun _ ↦ P) Q)
    {k C : ℝ} (hk : 0 < k) (hC : 0 ≤ C) (hu : BoundedInProbability P u)
    {H : ℕ → Set Ω} (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0))
    (hcurv : ∀ n w, w ∈ H n → k*‖a n w‖^2 ≤ ⟪u n w,a n w⟫+C)
    {r : ℕ → ℝ}
    (hr : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*r n) atTop atTop)
    {qa qb Aa Ab : ℕ → Ω → ℝ}
    (hlocal : ∀ ε > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n →
        ‖a n w‖ < Real.sqrt (n:ℝ)*r n →
        ‖b n w‖ < Real.sqrt (n:ℝ)*r n →
        (k/2)*‖a n w-b n w‖^2 ≤ qa n w-qb n w ∧
        |Aa n w-qa n w| ≤ ε*(‖a n w‖+‖a n w‖^2) ∧
        |Ab n w-qb n w| ≤ ε*(‖b n w‖+‖b n w‖^2) ∧ Aa n w ≤ Ab n w) :
    BoundedInProbability P a ∧
      TendstoInMeasure P (fun n w ↦ a n w-b n w) atTop (fun _ ↦ 0) ∧
      TendstoInDistribution a atTop Z (fun _ ↦ P) Q := by
  have hta := bounded_of_curvature hk hC hu hH hcurv
  have htb := boundedInProbability_of_limit hb
  have hwa := tight_shrinking_window hta hr
  have hwb := tight_shrinking_window htb hr
  refine ⟨hta,limit_of_local_comparison ha hb hk (qa:=qa) (qb:=qb) (Aa:=Aa) (Ab:=Ab) ?_⟩
  intro ε hε
  obtain ⟨G,hG,hGl⟩ := hlocal ε hε
  let J (n : ℕ) := G n ∩ {w | ‖a n w‖ < Real.sqrt (n:ℝ)*r n} ∩
    {w | ‖b n w‖ < Real.sqrt (n:ℝ)*r n}
  refine ⟨J,?_,?_⟩
  · have hsum := (hG.add hwa).add hwb
    simp only [add_zero] at hsum
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ ?_
    rw [show (J n)ᶜ = (G n)ᶜ ∪ {w | Real.sqrt (n:ℝ)*r n ≤ ‖a n w‖} ∪
      {w | Real.sqrt (n:ℝ)*r n ≤ ‖b n w‖} by ext w; simp [J, not_lt]]
    exact (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
  · intro n w hw
    exact hGl n w hw.1.1 hw.1.2 hw.2

/-- A deterministic Taylor estimate from a Hessian bound along a segment.
It only requires derivative witnesses on the single segment, so it can be
applied after clearance on a shrinking sample-dependent neighborhood. -/
theorem scalar_segment_remainder {f g h : ℝ → ℝ} {c ε : ℝ}
    (hε : 0 ≤ ε)
    (hf : ∀ t ∈ Icc (0:ℝ) 1, HasDerivAt f (g t) t)
    (hg : ∀ t ∈ Icc (0:ℝ) 1, HasDerivAt g (h t) t)
    (hh : ∀ t ∈ Icc (0:ℝ) 1, |h t-c| ≤ ε) :
    |f 1-f 0-g 0-c/2| ≤ ε := by
  let D (t : ℝ) := g t-c*t
  have hD (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt D (h t-c) t := by
    have H := (hg t ht).sub ((hasDerivAt_id t).const_mul c)
    convert H using 1
    · rfl
    · simp
  have hbound (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : |D t-D 0| ≤ ε := by
    have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun z hz ↦ (hD z hz).hasFDerivAt.hasFDerivWithinAt)
      (fun z hz ↦ by simpa [Real.norm_eq_abs] using hh z hz)
      (convex_Icc (0:ℝ) 1) (show (0:ℝ) ∈ Icc 0 1 by norm_num) ht
    have ht1 : |t| ≤ 1 := by rw [abs_of_nonneg ht.1]; exact ht.2
    have hh' : |D t-D 0| ≤ ε*|t| := by simpa [Real.norm_eq_abs] using hmv
    exact hh'.trans (by simpa using mul_le_mul_of_nonneg_left ht1 hε)
  let F (t : ℝ) := f t-g 0*t-c*t^2/2
  have hF (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt F (D t-D 0) t := by
    have H := ((hf t ht).sub ((hasDerivAt_id t).const_mul (g 0))).sub
      ((((hasDerivAt_id t).pow 2).const_mul c).div_const 2)
    convert H using 1
    · funext z; simp [F]
    · simp [D]; ring
  have hmv := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun z hz ↦ (hF z hz).hasFDerivAt.hasFDerivWithinAt)
    (fun z hz ↦ by simpa [Real.norm_eq_abs] using hbound z hz)
    (convex_Icc (0:ℝ) 1) (show (0:ℝ) ∈ Icc 0 1 by norm_num)
    (show (1:ℝ) ∈ Icc 0 1 by norm_num)
  simp only [F,Real.norm_eq_abs,one_pow,zero_pow (by decide : (2:ℕ) ≠ 0),
    mul_one,mul_zero,zero_div,sub_zero,abs_one] at hmv
  convert hmv using 1; ring

end Asymptotics.MovingSupport

end
