module

public import Asymptotics.Families.FKMLUniformScore
public import Asymptotics.Basic.PathwiseTransfer
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Transferring the uniform FKML quadratic limit to fitted reports

The report contains the two inward endpoint movements times n in physical
units, the reciprocal shape deficits times √n and twice the total gain over
the uniform on the sample span. Exact faces are recorded separately.

## Deviations
The likelihood sandwich and derivative bounds along convergent input
subsequences are assumptions. No finite sample uniqueness is required.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.FKMLGlobal.Uniform.Cone

abbrev Data := (ℝ × ℝ) × Plane
abbrev Report := (ℝ × ℝ) × Pair × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))
  (f : Bool → Bool) (T : ℕ → Ω → Report)

/-- The lower trial can depend on the limiting score. The upper bound charges
half the total scaled clearance in units of the true scale. -/
def Sandwich : Prop :=
  ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
    Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
    ∃ A B : ℕ → ℝ, Tendsto A atTop (𝓝 0) ∧
      Tendsto B atTop (𝓝 (objective (pair z.2) (solution f (pair z.2)))) ∧
      ∀ᶠ j in atTop,
        let p := inputs y (N j) w
        let t := T (N j) w
        t.2.1 ∈ feasible f ∧ t.1.1 ≤ p.1.1 ∧ t.1.2 ≤ p.1.2 ∧ B j ≤ t.2.2 / 2 ∧
        t.2.2 / 2 ≤ objective (pair p.2) t.2.1 -
          ((p.1.1 - t.1.1) / S + (p.1.2 - t.1.2) / S) / 2 + A j

/-- Only active free coordinates need a derivative bound. -/
def DerivativeBound : Prop :=
  ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
    Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
    ∀ b, f b = true → signal f (pair z.2) b ≠ 0 →
    ∃ a : ℕ → ℝ, Tendsto a atTop (𝓝 0) ∧ ∀ᶠ j in atTop,
      let v := (T (N j) w).2.1
      0 < v b → 0 ≤ gradient (pair (inputs y (N j) w).2) v b + a j

private theorem pair_continuous : Continuous pair := by
  apply continuous_pi
  intro b
  cases b <;> simp only [pair, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop

omit [IsProbabilityMeasure P] in
theorem report_paths (hs : 0 < S) (h : Sandwich y f T) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ T (N j) w) atTop (𝓝 (project f z)) ∧
      ∀ᶠ j in atTop, (T (N j) w).2.1 ∈ feasible f := by
  filter_upwards [h] with w hw N hn z hz
  obtain ⟨A, B, ha, hb, hc⟩ := hw N hn z hz
  let t := fun j ↦ T (N j) w
  have hp := (pair_continuous.tendsto _).comp hz.snd_nhds
  obtain ⟨hv, hx, hy, hg⟩ := stability f _ (V := fun j ↦ (t j).2.1)
    (X := fun j ↦ (t j).1.1 / S) (Y := fun j ↦ (t j).1.2 / S)
    (G := fun j ↦ (t j).2.2 / 2) hp (hz.fst_nhds.fst_nhds.div_const S)
    (hz.fst_nhds.snd_nhds.div_const S) ha hb (by
      filter_upwards [hc] with j hj
      obtain ⟨h1, h2, h3, h4, h5⟩ := hj
      exact ⟨h1, div_le_div_of_nonneg_right h2 hs.le, div_le_div_of_nonneg_right h3 hs.le,
        h4, by simpa only [sub_div] using! h5⟩)
  have hl := hx.mul_const S
  have hr := hy.mul_const S
  simp only [div_mul_cancel₀ _ hs.ne'] at hl hr
  simp only [mul_div_cancel₀ _ (by norm_num : (2 : ℝ) ≠ 0)] at hg
  exact ⟨(hl.prodMk_nhds hr).prodMk_nhds (hv.prodMk_nhds hg), hc.mono fun _ hj ↦ hj.1⟩

private theorem transfer {F : Type*} [NormedAddCommGroup F] [MeasurableSpace F]
    [BorelSpace F] [SecondCountableTopology F] (hs : 0 < S)
    {R : ℕ → Ω → F} {g : Data → F} (hc : Continuous g) (hm : ∀ n, AEMeasurable (R n) P)
    (h : ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ R (N j) w) atTop (𝓝 (g z))) :
    let := source_prob hs
    TendstoInDistribution R atTop g (fun _ ↦ P) (source S) := by
  let := source_prob hs
  have hx := inputs_limit y hs
  have hx' := hx.congr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk) (ae_of_all _ fun _ ↦ rfl)
  let Y := fun n ↦ (hm n).mk (R n)
  have ht : TendstoInDistribution Y atTop (g ∘ id) (fun _ ↦ P) (source S) := by
    refine limit_of_pathwise_subsequences hc hx'
      (fun n ↦ (hx.forall_aemeasurable n).measurable_mk) (fun n ↦ (hm n).measurable_mk) ?_
    filter_upwards [h, ae_all_iff.mpr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk),
      ae_all_iff.mpr (fun n ↦ (hm n).ae_eq_mk)] with w hw hi ho N hn z hz
    exact (hw N hn z (hz.congr fun j ↦ (hi _).symm)).congr fun j ↦ ho _
  exact ht.congr (fun n ↦ (hm n).ae_eq_mk.symm) (ae_of_all _ fun _ ↦ rfl)

private theorem project_continuous : Continuous (project f) := by
  have := pair_continuous
  have := continuous_solution f
  unfold project energy
  fun_prop

theorem report_limit (hs : 0 < S) (hm : ∀ n, AEMeasurable (T n) P) (h : Sandwich y f T) :
    let := source_prob hs
    TendstoInDistribution T atTop (project f) (fun _ ↦ P) (source S) := by
  refine transfer y hs (project_continuous f) hm ?_
  filter_upwards [report_paths y f T hs h] with w hw N hn z hz
  exact (hw N hn z hz).1

/-- A strictly positive coordinate of the margin encodes a nonzero deficit.
Held shapes have constant negative margin. -/
def margin (p : Data) (b : Bool) := if f b then signal f (pair p.2) b else (-1 : ℝ)

private theorem margin_continuous : Continuous (margin f) := by
  have := pair_continuous
  apply continuous_pi
  intro b
  unfold margin signal
  split_ifs <;> fun_prop

private theorem margin_null (hs : 0 < S) :
    ∀ᵐ p ∂source S, ∀ b, margin f p b ≠ 0 := by
  filter_upwards [no_ties hs f] with p hp b
  unfold margin
  split
  · exact hp b
  · norm_num

private theorem margin_spec (z : Data) (b : Bool) :
    solution f (pair z.2) b = 0 ↔ margin f z b ≤ 0 := by
  unfold margin
  cases h : f b
  · simp [(mem f _ b).2 h]
  · exact zero_iff f _ h

/-- Encode exact equality even when a fitted coordinate is arbitrarily small. -/
def signed (p : Data) (t : Report) (n : ℕ) : Pair := fun b ↦
  let a := |margin f p b| + 1 / ((n : ℝ) + 1)
  if t.2.1 b = 0 then -a else a

private theorem signed_meas (n : ℕ) :
    Measurable (fun p : Data × Report ↦ signed f p.1 p.2 n) := by
  apply measurable_pi_iff.mpr
  intro b
  have hc := margin_continuous f
  unfold signed
  apply Measurable.ite
  · exact measurableSet_eq_fun (by fun_prop) measurable_const
  all_goals fun_prop

omit [IsProbabilityMeasure P] in
private theorem signed_path (hs : 0 < S) (h : Sandwich y f T) (hd : DerivativeBound y f T) :
    ∀ᵐ w ∂P, ∀ N : ℕ → ℕ, StrictMono N → ∀ z,
      Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 z) →
      Tendsto (fun j ↦ signed f (inputs y (N j) w) (T (N j) w) (N j)) atTop
        (𝓝 (margin f z)) := by
  filter_upwards [report_paths y f T hs h, hd] with w hw hg N hn z hz
  obtain ⟨ht, hf⟩ := hw N hn z hz
  refine tendsto_pi_nhds.mpr fun b ↦ ?_
  let a := fun j ↦ |margin f (inputs y (N j) w) b| + 1 / ((N j : ℝ) + 1)
  have ha : Tendsto a atTop (𝓝 |margin f z b|) := by
    have hm := tendsto_pi_nhds.mp (((margin_continuous f).tendsto _).comp hz) b
    simpa only [add_zero] using! hm.abs.add
      (tendsto_one_div_add_atTop_nhds_zero_nat.comp hn.tendsto_atTop)
  by_cases h0 : margin f z b = 0
  · rw [h0, abs_zero] at ha
    rw [h0, tendsto_zero_iff_norm_tendsto_zero]
    refine ha.congr fun j ↦ ?_
    have hp : 0 ≤ a j := by unfold a; positivity
    change a j = ‖if (T (N j) w).2.1 b = 0 then -(a j) else a j‖
    split <;> simp [Real.norm_eq_abs, abs_of_nonneg hp]
  have he : ∀ᶠ j in atTop, (T (N j) w).2.1 b = 0 ↔ margin f z b ≤ 0 := by
    simp_rw [← margin_spec]
    cases hb : f b
    · exact hf.mono fun _ hj ↦ iff_of_true ((hj b).2 hb) ((mem f _ b).2 hb)
    have hs' : signal f (pair z.2) b ≠ 0 := by simpa [margin, hb] using h0
    obtain ⟨d, hd', hd''⟩ := hg N hn z hz b hb hs'
    exact selection f _ (V := fun j ↦ (T (N j) w).2.1)
      ((pair_continuous.tendsto _).comp hz.snd_nhds) ht.snd_nhds.fst_nhds
      hd' hs' hf (hd''.mono fun _ hj _ ↦ hj)
  rcases lt_or_gt_of_ne h0 with hneg|hpos
  · have hna := ha.neg
    rw [abs_of_neg hneg, neg_neg] at hna
    refine hna.congr' ?_
    filter_upwards [he] with j hj
    exact (ite_eq_left (hj.mpr hneg.le)).symm
  rw [abs_of_pos hpos] at ha
  refine ha.congr' ?_
  filter_upwards [he] with j hj
  exact (ite_eq_right (mt hj.mp hpos.not_ge)).symm

theorem joint_selection_limit (hs : 0 < S) (hm : ∀ n, AEMeasurable (T n) P)
    (h : Sandwich y f T) (hd : DerivativeBound y f T) :
    let := source_prob hs
    TendstoInDistribution
      (fun n w ↦ (T n w, signed f (inputs y n w) (T n w) n))
      atTop (fun z ↦ (project f z, margin f z)) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  refine transfer y hs ((project_continuous f).prodMk (margin_continuous f)) ?_ ?_
  · intro n
    exact (hm n).prodMk ((signed_meas f n).comp_aemeasurable
      (((inputs_limit y hs).forall_aemeasurable n).prodMk (hm n)))
  filter_upwards [report_paths y f T hs h, signed_path y f T hs h hd] with w hw ht N hn z hz
  exact (hw N hn z hz).1.prodMk_nhds (ht N hn z hz)

/-- The mask d specifies exactly which deficits are zero, i.e. shapes equal one. -/
def face (d : Bool → Bool) (v : Pair) : Prop := ∀ b, v b = 0 ↔ d b = true

private def test (d : Bool → Bool) (u : Pair) : ℝ :=
  min (if d false then -u false else u false) (if d true then -u true else u true)

private theorem test_nonzero (d : Bool → Bool) {u : Pair} (hu : ∀ b, u b ≠ 0) :
    test d u ≠ 0 := by
  unfold test
  rcases min_choice (if d false then -u false else u false)
      (if d true then -u true else u true) with h|h <;> rw [h] <;>
    split <;> simp [hu]

private theorem test_spec (d : Bool → Bool) {u v : Pair} (hu : ∀ b, u b ≠ 0)
    (he : ∀ b, v b = 0 ↔ u b ≤ 0) : 0 < test d u ↔ face d v := by
  have ht (b : Bool) : 0 < (if d b then -u b else u b) ↔ (v b = 0 ↔ d b = true) := by
    rw [he b]
    cases d b
    · simp
    · simp [le_iff_lt_or_eq, hu b]
  rw [test, lt_min_iff, ht, ht]
  exact ⟨fun ⟨hl, hr⟩ b ↦ by cases b <;> assumption, fun h ↦ ⟨h false, h true⟩⟩

omit [IsProbabilityMeasure P] in
private theorem test_signed (d : Bool → Bool) (n : ℕ) (w : Ω) :
    0 < test d (signed f (inputs y n w) (T n w) n) ↔ face d (T n w).2.1 := by
  apply test_spec
  · intro b
    unfold signed
    split <;> first | exact neg_ne_zero.mpr (by positivity) | positivity
  intro b
  unfold signed
  split
  · exact iff_of_true (by assumption) (neg_nonpos.mpr (by positivity))
  · exact iff_of_false (by assumption) (not_le.mpr (by positivity))

/-- The limiting mass of each exact face, including masks with held coordinates. -/
theorem face_probability (hs : 0 < S) (hm : ∀ n, AEMeasurable (T n) P)
    (h : Sandwich y f T) (hd : DerivativeBound y f T) (d : Bool → Bool) :
    Tendsto (fun n ↦ P {w | face d (T n w).2.1}) atTop
      (𝓝 (source S {z | face d (solution f (pair z.2))})) := by
  let := source_prob hs
  have hc : Continuous (fun p : Report × Pair ↦ test d p.2) := by
    unfold test
    split_ifs <;> fun_prop
  let X := fun n w ↦ test d (signed f (inputs y n w) (T n w) n)
  let g := fun z ↦ test d (margin f z)
  have ht : TendstoInDistribution X atTop g (fun _ ↦ P) (source S) :=
    (joint_selection_limit y f T hs hm h hd).continuous_comp hc
  have hz : (source S).map g (frontier (Ioi 0)) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable ht.aemeasurable_limit
      (measurableSet_singleton _)]
    change source S {z | g z = 0} = 0
    have he := (margin_null f hs).mono fun _ hu ↦ test_nonzero d hu
    simpa only [ae_iff, not_not, g] using he
  have hl := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' ht.tendsto hz
  change Tendsto (fun n ↦ (P.map (X n)) (Ioi 0)) atTop (𝓝 ((source S).map g (Ioi 0))) at hl
  rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit measurableSet_Ioi] at hl
  have he : source S (g ⁻¹' Ioi 0) = source S {z | face d (solution f (pair z.2))} := by
    apply measure_congr
    filter_upwards [margin_null f hs] with z hu
    exact test_spec d hu (margin_spec f z)
  rw [he] at hl
  refine hl.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n) measurableSet_Ioi]
  exact congrArg P (Set.ext (test_signed y f T d n))

end Asymptotics.FKMLGlobal.Uniform.Cone
