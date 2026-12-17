module

public import Asymptotics.Families.SkewTHalfLocalization
public import Asymptotics.Families.SkewTHalfUnique

set_option linter.style.header false

/-! # Agreement of skew-Student edge decisions

For each consistent global maximizing sequence, localization gives one
compact set of smooth trials separated from zero. Adding the limiting
winner to this set if it is smooth allows the hard-versus-smooth
selection theorem to compare just these trials. Thus we require
localization of the chosen sequence only.

## Deviations

The comparison is pathwise and assumes the two empirical limits in
`SkewTHalfBulk.Good`. Gain is relative to a hard fit with the same scale
and inverse degrees of freedom. The latter is clipped to [0,1] when
defining the statistic outside the model.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfAgreement

open TwoPieceStudentRegular (V)
open HalfSkewStudentConfine (D truth)
open LeftEMGEdgeWindow (Point smooth gap_upper_ae)
open LeftEMGEdgeUnique (good good_ae)
open Twopiece4GedPathLaw Twopiece4GedProfilePath
open SkewTHalfLocalization SkewTHalfProfile SkewTHalfQuantile SkewTHalfRace
open SkewTHalfUnique
open SkewTHalfWindow (limit)
open SkewTHalfBulk (Good gain)
open SkewTHalfPenalty (term)

abbrev Report := ℝ × Point × ℝ × ℝ

noncomputable def sample (C : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) (p : Point) :=
  if hn : 0 < n then trial C hn y (q 1) (min 1 (max 0 (q 3))) p else 0

noncomputable def report (C : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) : Report :=
  let p := point C (low n y) n q
  (n * C * low n y, p, sample C n y q p, if q 2 = 1 then 1 else 0)

variable {b t : ℝ} {n : ℕ}

noncomputable def target (ht : t ∈ Icc (0 : ℝ) 1) (x : ℕ → ℝ) : Report :=
  (x 0, winner ht x, value ht x, if winner ht x = 0 then 1 else 0)

theorem measurable_target (ht : t ∈ Icc (0 : ℝ) 1) : Measurable (target ht) :=
  (measurable_pi_apply 0).prodMk ((measurable_winner ht).prodMk
    ((measurable_value ht).prodMk (Measurable.ite
      (measurableSet_eq_fun (measurable_winner ht) measurable_const)
      measurable_const measurable_const)))

theorem sample_eq (C : ℝ) (hn : 0 < n) (y : Fin n → ℝ) {q : V} (hq : q ∈ D) (p : Point) :
    sample C n y q p = trial C hn y (q 1) (q 3) p := by
  rw [sample, dite_eq_left hn, max_eq_right hq.2.2.1, min_eq_right hq.2.2.2]

theorem report_perm (C : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : V) :
    report C n (y ∘ σ) q = report C n y q := by
  by_cases hn : 0 < n
  · simp only [report, low, sample, dite_eq_left hn, first_perm, trial_perm]
  · simp only [report, low, sample, dite_eq_right hn]

private theorem clipped (z : ℝ) : min 1 (max 0 z) ∈ Icc (0 : ℝ) 1 :=
  ⟨le_min zero_le_one (le_max_left _ _), min_le_left _ _⟩

private theorem continuous_kernel : Continuous (fun z : ℝ × ℝ ↦
    TwoPieceStudentRegular.kernel (min 1 (max 0 z.1)) z.2) := by
  simp_rw [HalfStudentNormalConfine.kernel_eq (clipped _)]
  exact SkewStudentNormalCDF.kernel_continuousOn.comp_continuous
    (f := fun z : ℝ × ℝ ↦ (min 1 (max 0 z.1), z.2)) (by fun_prop)
    (fun z ↦ by
      have ht := (clipped z.1).1
      exact ⟨by dsimp; linarith, by dsimp; nlinarith [mul_nonneg ht (sq_nonneg z.2)]⟩)

private theorem continuous_cdf : Continuous (fun z : ℝ × ℝ ↦
    SkewStudentCDF.cdfInv (min 1 (max 0 z.1)) z.2) :=
  SkewStudentCDF.cdfInv_continuousOn.comp_continuous
    (f := fun z : ℝ × ℝ ↦ (min 1 (max 0 z.1), z.2)) (by fun_prop) (fun z ↦ (clipped z.1).1)

@[fun_prop] private theorem measurable_kernel {X : Type*} [MeasurableSpace X]
    {k z : X → ℝ} (hk : Measurable k) (hz : Measurable z) :
    Measurable (fun x ↦ TwoPieceStudentRegular.kernel (min 1 (max 0 (k x))) (z x)) :=
  continuous_kernel.measurable.comp (hk.prodMk hz)

@[fun_prop] private theorem measurable_cdf {X : Type*} [MeasurableSpace X]
    {k z : X → ℝ} (hk : Measurable k) (hz : Measurable z) :
    Measurable (fun x ↦ SkewStudentCDF.cdfInv (min 1 (max 0 (k x))) (z x)) :=
  continuous_cdf.measurable.comp (hk.prodMk hz)

private theorem measurable_sample (C : ℝ) (n : ℕ) :
    Measurable (fun z : (Fin n → ℝ) × V × Point ↦ sample C n z.1 z.2.1 z.2.2) := by
  unfold sample
  by_cases hn : 0 < n
  · simp only [dite_eq_left hn, trial]
    have h := (first_continuous hn).measurable
    refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd.snd) ?_
      measurable_const
    refine Measurable.sub (Finset.measurable_fun_sum _ fun i _ ↦ ?_)
      (Finset.measurable_fun_sum _ fun i _ ↦ ?_)
    · unfold HalfStudentFiniteTruth.H
      fun_prop
    · unfold term SkewTHalfPenalty.loss
      fun_prop
  · simp only [dite_eq_right hn]
    exact measurable_const

theorem measurable_report (C : ℝ) (n : ℕ) : Measurable (Function.uncurry (report C n)) := by
  have hl : Measurable (low n) := by
    unfold low
    by_cases hn : 0 < n
    · simp only [dite_eq_left hn]
      exact (first_continuous hn).measurable
    · simp only [dite_eq_right hn]
      exact measurable_const
  have hp : Measurable (fun z : (Fin n → ℝ) × V ↦ point C (low n z.1) n z.2) := by
    unfold point width
    fun_prop
  exact ((measurable_const.mul (hl.comp measurable_fst))).prodMk (hp.prodMk
    (((measurable_sample C n).comp (measurable_fst.prodMk (measurable_snd.prodMk hp))).prodMk
      (Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
        measurable_const measurable_const)))

/-- It suffices to localize the chosen maximizers when the smooth
comparison is available at every fixed positive width. -/
theorem localized_selection {K : Set Point} {F : Point → ℝ} {f : ℕ → Point → ℝ}
    {w : ℕ → Point} {a : Point} (hK : IsCompact K) (hs : K ⊆ smooth)
    (hF : F 0 = 0) (hf : ∀ j, f j 0 = 0)
    (hw : ∀ᶠ j in atTop, w j ∈ insert 0 K ∧ IsMaxOn (f j) (insert 0 smooth) (w j))
    (hu : ∀ p, (p ∈ insert (0 : Point) smooth ∧ IsMaxOn F (insert 0 smooth) p) ↔ p = a)
    (hm : ∀ v : ℕ → ℕ, Tendsto v atTop atTop → ∀ z : ℕ → Point, ∀ p ∈ smooth,
      Tendsto z atTop (𝓝 p) → Tendsto (fun j ↦ f (v j) (z j)) atTop (𝓝 (F p))) :
    Tendsto (fun j ↦ ((w j, f j (w j)), if w j = 0 then (1 : ℝ) else 0))
      atTop (𝓝 ((a, F a), if a = 0 then (1 : ℝ) else 0)) := by
  obtain ⟨ha, hma⟩ := (hu a).mpr rfl
  obtain ⟨L,hL,hi,hsub,ha'⟩ : ∃ L : Set Point, IsCompact L ∧ K ⊆ L ∧ L ⊆ smooth ∧
      a ∈ insert (0 : Point) L := by
    rcases ha with rfl | h
    · exact ⟨K,hK,Subset.rfl,hs,mem_insert _ _⟩
    · exact ⟨insert a K,hK.insert a,subset_insert _ _,insert_subset h hs,Or.inr (mem_insert _ _)⟩
  have W : SmoothingWinner.Window (0 : Point) (fun _ ↦ L) f L F L := by
    refine ⟨hL, Subset.rfl, fun h ↦ (show 0 ∉ smooth by simp [smooth]) (hsub h), hF,
      .of_forall (fun j ↦ ⟨hf j, fun _ h _ ↦ h⟩), ?_, ?_⟩
    · exact fun p hp ↦ ⟨.of_forall fun _ ↦ hp, hm id tendsto_id _ _ (hsub hp) tendsto_const_nhds⟩
    · exact fun v hv z p hp ↦ hm v hv z p (hsub hp)
  have huniq (p : Point) (hp : p ∈ insert 0 L) (hp' : IsMaxOn F (insert 0 L) p) : p = a :=
    (hu p).mp ⟨insert_subset_insert hsub hp, fun _ hy ↦ (hma hy).trans (hp' ha')⟩
  exact W.selection (fun p hp q hq ↦ (huniq p hp.1 hp.2).trans (huniq q hq.1 hq.2).symm)
    ha' (fun _ hy ↦ hma (insert_subset_insert hsub hy))
    (hw.mono fun _ hj ↦
      ⟨insert_subset_insert hi hj.1, fun _ h ↦ hj.2 (insert_subset_insert hsub h)⟩)

variable {x : ℕ → ℝ} {N : ℕ → ℕ} {q : ℕ → V}

theorem moving (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hx : x ∈ good)
    (hN : Tendsto N atTop atTop) (hy : Good b t (N := N) (fun j ↦ obs b t (N j) x))
    (hq : Tendsto q atTop (𝓝 (truth b t))) (hf : ∀ᶠ j in atTop, q j ∈ D)
    {z : ℕ → Point} {p : Point} (hp : p ∈ smooth) (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ sample (c b t) (N j) (obs b t (N j) x) (q j) (z j))
      atTop (𝓝 (limit t x p)) := by
  have hw : 0 < p.2 := hp
  have hr : Tendsto (fun j ↦ q j 1) atTop (𝓝 b) :=
    ((PiLp.continuous_apply 2 _ 1).tendsto _).comp hq
  have hk : Tendsto (fun j ↦ q j 3) atTop (𝓝 t) :=
    ((PiLp.continuous_apply 2 _ 3).tendsto _).comp hq
  have hk' := hf.mono fun _ h ↦ h.2.2
  have hm := (low_limit hb ht hx.1).comp hN
  have hδ := hz.fst_nhds.div_atTop (((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const
    (c_pos hb t))
  have hl := hm.add hδ
  rw [add_zero] at hl
  obtain ⟨a,ha,he⟩ := SkewTHalfBulk.expansion hb ht hN hy hr hk hk' hm hl
  obtain ⟨B,hB⟩ := depth_lower hb ht hx.1 hx.2.1
  have hP := SkewTHalfPenalty.moving (c_pos hb t) hb ht hw hN hr hk hk'
    hz.fst_nhds hz.snd_nhds (Z := fun j ↦ depth b t (N j) x) (x := x)
    (fun i ↦ (depth_limit hb ht hx.1 i).comp hN) (.of_forall fun j ↦ hB (N j))
  have hG := ha.mul hz.fst_nhds
  rw [one_mul] at hG
  rw [limit, ite_eq_left hw]
  apply (hG.sub hP).congr'
  filter_upwards [he,hf,hN.eventually (eventually_gt_atTop 0),
    hz.snd_nhds.eventually (lt_mem_nhds hw)] with j hj hjq hn hjz
  rw [sample_eq _ hn _ hjq, trial, ite_eq_left (show 0 < (z j).2 from hjz)]
  simp only [Function.comp_apply, low, dite_eq_left hn, add_sub_cancel_left] at hj
  rw [hj, SkewTHalfLocalization.split hb ht hn hx.1]
  have hc : (N j : ℝ) * c b t ≠ 0 := by positivity [c_pos hb t]
  rw [show HalfStudentFiniteTruth.H b t 0 = c b t from rfl, mul_div_cancel₀ _ hc]

/-- A common full-measure spacing event suffices for every diverging
sequence of sample sizes and every consistent global maximizing choice. -/
theorem agreement (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    ∀ᵐ x ∂stdExpSpace, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      Good b t (N := N) (fun j ↦ obs b t (N j) x) → ∀ q : ℕ → V,
      Tendsto q atTop (𝓝 (truth b t)) → (∀ᶠ j in atTop, win (obs b t (N j) x) (q j)) →
      Tendsto (fun j ↦ report (c b t) (N j) (obs b t (N j) x) (q j)) atTop (𝓝 (target ht x)) := by
  filter_upwards [good_ae gap_upper_ae, unique_winner ht] with x hx hu
  intro N hN hy q hq hf
  let y (j : ℕ) := obs b t (N j) x
  let w (j : ℕ) := point (c b t) (low (N j) (y j)) (N j) (q j)
  let f (j : ℕ) := sample (c b t) (N j) (y j) (q j)
  obtain ⟨K,hK,hs,hc⟩ := confine hb ht hx hN hy hq hf
  have hm : ∀ᶠ j in atTop, IsMaxOn (f j) (insert 0 smooth) (w j) ∧ (w j = 0 ↔ q j 2 = 1) := by
    filter_upwards [hf,hN.eventually (eventually_gt_atTop 0)] with j hj hn
    have h := profile (c_pos hb t) hn hj.1 hj.2.1 hj.2.2.1 hj.2.2.2
    have he : f j = trial (c b t) hn (y j) (q j 1) (q j 3) :=
      funext (sample_eq _ hn _ hj.1)
    rw [he]
    simp only [w, low, dite_eq_left hn]
    exact h.2
  have hsel := localized_selection (f := f) (w := w) hK hs (by simp [limit])
    (fun j ↦ by unfold f sample; split <;> simp [trial])
    (hc.and (hm.mono fun _ h ↦ h.1)) hu
    (fun v hv _ _ hp hz ↦ moving hb ht hx (hN.comp hv) (hy.subseq hv)
      (hq.comp hv) (hv.eventually (hf.mono fun _ hj ↦ hj.1)) hp hz)
  have hi : Tendsto (fun j ↦ if q j 2 = 1 then (1 : ℝ) else 0) atTop
      (𝓝 (if winner ht x = 0 then 1 else 0)) := by
    apply hsel.snd_nhds.congr'
    filter_upwards [hm] with j hj
    simp [hj.2]
  exact ((low_scaled_limit hb ht hx.1).comp hN).prodMk_nhds
    (hsel.fst_nhds.fst_nhds.prodMk_nhds (hsel.fst_nhds.snd_nhds.prodMk_nhds hi))

end Asymptotics.SkewTHalfAgreement
