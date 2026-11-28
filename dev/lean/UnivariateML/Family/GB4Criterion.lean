module

public import UnivariateML.Family.GB4Failure
public import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! The joint boundary envelope and the finite GB2 stationary witness. -/

@[expose] public section

open Real Filter Set Topology

namespace UnivariateML.GB4Criterion

open GB4Failure GB4Modal

noncomputable section

private theorem domain_open : IsOpen Domain :=
  isOpen_univ.prod (isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioi))

private theorem objective_differentiable {n : ℕ} (y : Fin n → ℝ) {z : Param}
    (hz : z ∈ Domain) :
    DifferentiableAt ℝ (objective y) z := by
  let a : Param → ℝ := fun w ↦ w.2.1
  let p : Param → ℝ := fun w ↦ w.2.2.1
  let q : Param → ℝ := fun w ↦ w.2.2.2
  have dv : DifferentiableAt ℝ (fun w : Param ↦ w.1) z := by fun_prop
  have da : DifferentiableAt ℝ a z := by unfold a; fun_prop
  have dp : DifferentiableAt ℝ p z := by unfold p; fun_prop
  have dq : DifferentiableAt ℝ q z := by unfold q; fun_prop
  have ha : 0 < a z := hz.2.1
  have hp : 0 < p z := hz.2.2.1
  have hq : 0 < q z := hz.2.2.2
  have hg {x : ℝ} (hx : 0 < x) : DifferentiableAt ℝ Real.Gamma x :=
    Real.differentiableAt_Gamma (fun j ↦ by linarith only [hx, Nat.cast_nonneg (α := ℝ) j])
  have hB : DifferentiableAt ℝ (fun w ↦ Beta.logBeta (p w, q w)) z := by
    unfold Beta.logBeta Beta.normalizer
    have hp' : DifferentiableAt ℝ (fun w : Param ↦ Real.Gamma (p w)) z :=
      (hg hp).comp z dp
    have hq' : DifferentiableAt ℝ (fun w : Param ↦ Real.Gamma (q w)) z :=
      (hg hq).comp z dq
    have hs : DifferentiableAt ℝ (fun w : Param ↦ Real.Gamma (p w + q w)) z :=
      DifferentiableAt.comp (g := Real.Gamma) (f := p + q) z (hg (add_pos hp hq)) (dp.add dq)
    have hb : DifferentiableAt ℝ
        (fun w : Param ↦ Real.Gamma (p w) * Real.Gamma (q w) / Real.Gamma (p w + q w)) z := by
      simp only [div_eq_mul_inv]
      exact (hp'.mul hq').mul (hs.inv (Gamma_pos_of_pos (add_pos hp hq)).ne')
    exact hb.log (div_pos (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq))
      (Gamma_pos_of_pos (add_pos hp hq))).ne'
  unfold objective
  simp only [div_eq_mul_inv]
  apply DifferentiableAt.mul_const
  apply DifferentiableAt.fun_sum
  intro i _
  let u (w : Param) := sigmoid (a w * (y i - w.1))
  have hu : DifferentiableAt ℝ u z :=
    differentiableAt_sigmoid.comp z (da.mul (dv.const_sub (y i)))
  change DifferentiableAt ℝ (fun w ↦ log (a w) - Beta.logBeta (p w, q w) +
    p w * log (u w) + q w * log (1 - u w)) z
  exact (((da.log ha.ne').sub hB).add (dp.mul (hu.log (sigmoid_pos _).ne'))).add
    (dq.mul ((hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'))

private theorem objective_continuousAt {n : ℕ} (y : Fin n → ℝ) {z : Param}
    (hz : z ∈ Domain) :
    ContinuousAt (objective y) z :=
  (objective_differentiable y hz).continuousAt

private theorem escapeSize_continuousAt {z : Param} (hz : z ∈ Domain) :
    ContinuousAt escapeSize z := by
  have ha : ContinuousAt (fun w : Param ↦ w.2.1) z := by fun_prop
  have hp : ContinuousAt (fun w : Param ↦ w.2.2.1) z := by fun_prop
  have hq : ContinuousAt (fun w : Param ↦ w.2.2.2) z := by fun_prop
  exact (ha.max (ha.inv₀ (show 0 < z.2.1 from hz.2.1).ne')).max (hp.max hq)

private theorem objective_bounded_above {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ B : ℝ, ∀ z ∈ Domain, objective y z ≤ B := by
  obtain ⟨H, _, hH⟩ := GBTGB2.log_sample_superlevel hn y hne 0
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  have hmax : 0 < max H 1 := zero_lt_one.trans_le (le_max_right _ _)
  refine ⟨log (max H 1), fun z hz ↦ ?_⟩
  have ha : 0 < z.2.1 := hz.2.1
  have hp : 0 < z.2.2.1 := hz.2.2.1
  have hq : 0 < z.2.2.2 := hz.2.2.2
  rcases le_or_gt 0 (objective y z) with h | h
  · let m := mode z.1 z.2.1 z.2.2.1 z.2.2.2
    have hpeak : exp (logDensity z m) ≤ max H 1 :=
      (hH z.1 ha hp hq h).2.1.trans (le_max_left _ _)
    have hlog : logDensity z m ≤ log (max H 1) := by
      simpa only [log_exp] using log_le_log (exp_pos _) hpeak
    have hpoint (i : Fin n) : logDensity z (y i) ≤ logDensity z m := by
      have h := (modal_loss_convex z.1 ha hp hq).2.2 (y i - m)
      change 0 ≤ logDensity z m - logDensity z (m + (y i - m)) at h
      rwa [← add_sub_assoc, add_sub_cancel_left, sub_nonneg] at h
    have hsum := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ (hpoint i).trans hlog)
    apply (div_le_iff₀ hnR).mpr
    simpa only [objective, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, mul_comm (n : ℝ)] using hsum
  · exact h.le.trans (log_nonneg (le_max_right _ _))

/-- The greatest face height is a maximum over all supported Gaussian,
oriented log transformed-gamma, and possibly one-sided exponential faces. -/
def GreatestFaceHeight {n : ℕ} (y : Fin n → ℝ) (B : ℝ) : Prop :=
  (∃ f : Face, f.supported y ∧ f.height y = B) ∧
    ∀ f : Face, f.supported y → f.height y ≤ B

/-- The joint face envelope has a greatest finite height. A diagonal
sequence following the realizing paths cannot converge to a finite fit. -/
theorem greatest_face_height {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) :
    ∃ B : ℝ, GreatestFaceHeight y B := by
  let S : Set ℝ := {h | ∃ f : Face, f.supported y ∧ f.height y = h}
  have hS : S.Nonempty := by
    refine ⟨_, .normal 0 1, ⟨zero_lt_one, fun i ↦ ?_⟩, rfl⟩
    change 0 < exp (-(1 / 2 : ℝ) * (y i - 0) ^ 2) / sqrt (π / (1 / 2))
    positivity
  obtain ⟨M, hM⟩ := objective_bounded_above hn y hne
  have hBdd : BddAbove S := by
    refine ⟨M, ?_⟩
    rintro b ⟨f, hf, rfl⟩
    obtain ⟨z, hz, _, _, ht⟩ := full_face_reachable y f hf
    exact le_of_tendsto ht (.of_forall fun j ↦ hM (z j) (hz j))
  let B := sSup S
  let ε (j : ℕ) := ((j : ℝ) + 1)⁻¹
  have hε (j : ℕ) : 0 < ε j := by unfold ε; positivity
  have hε₁ (j : ℕ) : ε j ≤ 1 := inv_le_one_of_one_le₀ (by
    have h := Nat.cast_nonneg (α := ℝ) j
    linarith)
  have hε₀ : Tendsto ε atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp
      (tendsto_atTop_add_const_right atTop (1 : ℝ) tendsto_natCast_atTop_atTop)
  have hf (j : ℕ) : ∃ f : Face, f.supported y ∧ B - ε j < f.height y := by
    obtain ⟨b, ⟨f, hf, rfl⟩, hb⟩ :=
      exists_lt_of_lt_csSup hS (sub_lt_self B (hε j))
    exact ⟨f, hf, hb⟩
  choose f hf hnear using hf
  have hseq (j : ℕ) :
      ∃ z ∈ Domain, (j : ℝ) ≤ escapeSize z ∧
        objective y z ∈ Ioo ((f j).height y - ε j) ((f j).height y + ε j) := by
    obtain ⟨z, hz, hsize, _, ht⟩ := full_face_reachable y (f j) (hf j)
    have hmem := ht.eventually (Ioo_mem_nhds
      (sub_lt_self _ (hε j)) (lt_add_of_pos_right _ (hε j)))
    have hbig := hsize.eventually (eventually_ge_atTop (j : ℝ))
    obtain ⟨i, hi, hi'⟩ := (hbig.and hmem).exists
    exact ⟨z i, hz i, hi, hi'⟩
  choose z hz hsize hnear' using hseq
  have hupper (j : ℕ) : (f j).height y ≤ B := le_csSup hBdd ⟨f j, hf j, rfl⟩
  have hlo (j : ℕ) : B - 2 * ε j ≤ objective y (z j) := by
    exact le_of_lt (by linarith only [hnear j, (hnear' j).1])
  have hhi (j : ℕ) : objective y (z j) ≤ B + ε j :=
    (hnear' j).2.le.trans (add_le_add (hupper j) le_rfl)
  have hlevel (j : ℕ) : B - 2 ≤ objective y (z j) :=
    (show B - 2 ≤ B - 2 * ε j by linarith only [hε₁ j]).trans (hlo j)
  have hlim : Tendsto (fun j ↦ objective y (z j)) atTop (𝓝 B) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le
      (by simpa only [mul_zero, sub_zero] using (hε₀.const_mul 2).const_sub B)
      (by simpa only [add_zero] using hε₀.const_add B) hlo hhi
  obtain ⟨φ, hφ, hφL⟩ := superlevel_exhaustion hn y hne (B - 2) z hz hlevel
  refine ⟨B, ?_, fun f hf ↦ le_csSup hBdd ⟨f, hf, rfl⟩⟩
  rcases hφL with ⟨b, hb, hlimb⟩ | ⟨g, hg, θ, hθ, ht⟩
  · have hfin := (escapeSize_continuousAt hb).tendsto.comp hlimb
    have hinf : Tendsto (escapeSize ∘ z) atTop atTop :=
      tendsto_atTop_mono hsize tendsto_natCast_atTop_atTop
    exact (not_tendsto_atTop_of_tendsto_nhds hfin (hinf.comp hφ.tendsto_atTop)).elim
  · obtain ⟨c, hc, htrace⟩ :=
      sample_trace_height hn y (z := z ∘ φ) hg hθ ht
    have he := tendsto_nhds_unique htrace (hlim.comp hφ.tendsto_atTop)
    exact ⟨g, hg, le_antisymm (le_csSup hBdd ⟨g, hg, rfl⟩) (he ▸ hc)⟩

/-- Every superlevel strictly above all supported face heights is compact
in the four finite GB2 coordinates. -/
theorem superlevel_compact {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {c : ℝ}
    (hc : ∀ f : Face, f.supported y → f.height y < c) :
    IsCompact {z ∈ Domain | c ≤ objective y z} := by
  apply IsSeqCompact.isCompact
  intro z hz
  obtain ⟨φ, hφ, hlim⟩ :=
    superlevel_exhaustion hn y hne c z (fun j ↦ (hz j).1) (fun j ↦ (hz j).2)
  rcases hlim with ⟨b, hb, hbL⟩ | ⟨f, hf, θ, hθ, ht⟩
  · have hL := (objective_continuousAt y hb).tendsto.comp hbL
    exact ⟨b, ⟨hb, ge_of_tendsto hL (.of_forall fun j ↦ (hz (φ j)).2)⟩, φ, hφ, hbL⟩
  · obtain ⟨d, hd, hdL⟩ := sample_trace_height hn y (z := z ∘ φ) hf hθ ht
    have hcd : c ≤ d := ge_of_tendsto hdL (.of_forall fun j ↦ (hz (φ j)).2)
    exact ((hc f hf).not_ge (hcd.trans hd)).elim

/-- A finite stationary witness reaching the greatest face height is
equivalent to finite attainment. Equality with a face is allowed. -/
theorem stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {B : ℝ} (hB : GreatestFaceHeight y B) :
    (∃ z ∈ Domain, IsMaxOn (objective y) Domain z) ↔
      ∃ z ∈ Domain, fderiv ℝ (objective y) z = 0 ∧ B ≤ objective y z := by
  constructor
  · rintro ⟨z, hz, hm⟩
    obtain ⟨f, hf, hB⟩ := hB.1
    obtain ⟨w, hw, _, _, ht⟩ := full_face_reachable y f hf
    rw [← hB]
    exact ⟨z, hz, (hm.isLocalMax (domain_open.mem_nhds hz)).fderiv_eq_zero,
      le_of_tendsto ht (.of_forall fun j ↦ hm (hw j))⟩
  · rintro ⟨z, hz, _, hBz⟩
    by_cases hm : IsMaxOn (objective y) Domain z
    · exact ⟨z, hz, hm⟩
    · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
      push Not at hm
      obtain ⟨w, hw, hzw⟩ := hm
      have hK := superlevel_compact hn y hne
        (fun f hf ↦ (hB.2 f hf).trans_lt (hBz.trans_lt hzw))
      have hcont : ContinuousOn (objective y) {w' ∈ Domain | objective y w ≤ objective y w'} :=
        fun _ h ↦ (objective_continuousAt y h.1).continuousWithinAt
      obtain ⟨b, hb, hmax⟩ := hK.exists_isMaxOn ⟨w, hw, le_rfl⟩ hcont
      refine ⟨b, hb.1, fun t ht ↦ ?_⟩
      by_cases h' : objective y w ≤ objective y t
      · exact hmax ⟨ht, h'⟩
      · exact (le_of_not_ge h').trans hb.2

/-- Constants are unbounded. For every nonconstant log sample there is a
greatest optimized face height, and a finite MLE exists exactly when a
finite stationary point reaches it. -/
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) :
    ((∀ i, y i = y ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < objective y z) ∧
    ((∃ i j, y i ≠ y j) → ∃ B, GreatestFaceHeight y B ∧
      ((∃ z ∈ Domain, IsMaxOn (objective y) Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ (objective y) z = 0 ∧ B ≤ objective y z)) := by
  refine ⟨constant_unbounded hn y _, fun hne ↦ ?_⟩
  obtain ⟨B, hB⟩ := greatest_face_height hn y hne
  exact ⟨B, hB, stationary_criterion hn y hne hB⟩

end
end UnivariateML.GB4Criterion
end
