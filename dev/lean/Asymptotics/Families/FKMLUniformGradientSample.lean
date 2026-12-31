module

public import Asymptotics.Families.FKMLUniformFit
public import Asymptotics.Families.FKMLUniformGradientPoint
public import Asymptotics.Families.FKMLUniformMoveFit
public import Asymptotics.Families.FKMLUniformTransfer
import all Asymptotics.Families.FKMLUniformMoveTrial
import all Asymptotics.Families.FKMLUniformSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape selection at the free FKML maximum

An active shape must beat the trial with that coordinate at one. The
secant bound rules this out on the strict inactive branch of the limit.

## Deviations
The likelihood sandwich is required for localization and convergence
of the continuous coordinates. There is no derivative hypothesis.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open scoped InnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Secant
open Move

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m S l u : ℝ}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω}
  {f : Bool → Bool} {n : ℕ} {C : Pair} {b : Bool}

private theorem score_sum (hs : 0 < S) (b : Bool) (n : ℕ) (w : Ω) :
    pair (inputs y n w).2 b = (√(n : ℝ))⁻¹ *
      ∑ i ∈ Finset.range n, (1 + log (coord b m S (y.obs i w))) / 2 := by
  cases b <;>
    simp only [pair, inputs, normalizedScore, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply,
      physical, Function.comp_apply, score, Matrix.cons_val_zero, Matrix.cons_val_one,
      Bool.false_eq_true, ite_false, ite_true, smul_eq_mul]
  · simp [left, div_eq_mul_inv]
  have h (x : ℝ) : coord true m S x = 1 - coord false m S x := coord_flip hs false
  simp [right, left, h, div_eq_mul_inv]

def coefficient (b : Bool) (m S x : ℝ) := limit (coord b m S x)

theorem coefficient_mean (hs : 0 < S) (b : Bool) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ empiricalMean y (coefficient b m S) n w) atTop (𝓝 (r / 4)) := by
  have hm := (unitSample y hs).empiricalMean_tendsto_ae measurable_limit integrable_limit
  rw [mean] at hm
  cases b
  · exact hm
  have he : coefficient true m S = coefficient false m S := by
    funext x
    have h : coord true m S x = 1 - coord false m S x := coord_flip hs false
    simp only [coefficient, h, limit, kernel, rpow_zero, sub_sub_cancel]
    ring
  rw [he]
  exact hm

private theorem sum_bound (hs : 0 < S) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ {b : Bool} {l u : ℝ} {C : Pair} {n : ℕ} {w : Ω} {f : Bool → Bool},
      l < u → 0 < n → (∀ i, y.obs i w ∈ Ioo (m - S) (m + S)) →
      C ∈ feasible f → (∀ a, C a ≤ δ) → 0 < C b → motion m S l u / (2 * S) ≤ δ →
      Positive y n w (chart l u C) →
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (chart l u C) →
      0 ≤ pair (inputs y n w).2 b +
        √(n : ℝ) * errorFactor m S l u * empiricalMean y (moment m S) n w +
        (√(n : ℝ) * C b) * empiricalMean y (depth b m S) n w +
        (√(n : ℝ) * C (!b)) * (empiricalMean y (coefficient b m S) n w +
          ε * (1 + empiricalMean y (depth b m S) n w + empiricalMean y (depth (!b) m S) n w)) := by
  obtain ⟨δ, hδ, h⟩ := point (m := m) hs he
  refine ⟨δ, hδ, ?_⟩
  intro b l u C n w f hl hn hx hc hC hb hd hp hm
  have hv := fun i : Fin n ↦ drop_pos b hc hl (hp i)
  have hle := beat y (chart_mem hl hc) hm (chart_mem hl (drop_mem b hc)) hv
  rw [relative, relative, Uniform.gain, Uniform.gain, Real.log_prod (fun i _ ↦ (hv i).ne'),
    Real.log_prod (fun i _ ↦ (hp i).ne'), sub_le_sub_iff_right, add_le_add_iff_right] at hle
  have hsum := Finset.sum_le_sum (s := (Finset.univ : Finset (Fin n))) fun i _ ↦
    h hl (hx i) (fun a ↦ ⟨(hc a).1, hC a⟩) hb hd (hp i)
  rw [Finset.sum_sub_distrib, ← Finset.mul_sum] at hsum
  have ht := nonneg_of_mul_nonneg_right ((sub_nonneg.mpr hle).trans hsum) hb
  rw [score_sum y hs]
  simp only [Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, mul_one] at ht
  have hn' : 0 < (n : ℝ) := by positivity
  have hn'' : 0 < √(n : ℝ) := by positivity
  simp only [empiricalMean, smul_eq_mul, coefficient, ← Fin.sum_univ_eq_sum_range]
  apply le_of_mul_le_mul_left _ hn''
  rw [mul_zero]
  convert ht using 1
  field_simp
  ring_nf
  simp [sq_sqrt hn'.le]
  ring

private theorem error_zero {L U : ℕ → ℝ} {x v : ℝ} {N : ℕ → ℕ}
    (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (hl : Tendsto (fun j ↦ (N j : ℝ) * (L j - (m - S))) atTop (𝓝 x))
    (hu : Tendsto (fun j ↦ (N j : ℝ) * (m + S - U j)) atTop (𝓝 v)) :
    Tendsto (fun j ↦ √(N j : ℝ) * errorFactor m S (L j) (U j)) atTop (𝓝 0) := by
  have ht := tendsto_natCast_atTop_atTop (R := ℝ) |>.comp hn
  have he : Tendsto (fun j ↦ (N j : ℝ) * motion m S (L j) (U j)) atTop (𝓝 (|x|+|v|)) := by
    refine (hl.abs.add hu.abs).congr fun j ↦ ?_
    rw [abs_mul, abs_mul, Nat.abs_cast, motion, mul_add, abs_sub_comm (m + S)]
  have hk := ((he.div_const S).rpow_const (p := exponent) (Or.inr
    (by norm_num [exponent]))).const_mul 4
  have hd := (tendsto_rpow_atTop (show (0 : ℝ) < 1 / 4 by norm_num)).comp ht
  refine (hk.div_atTop hd).congr' ?_
  filter_upwards [hn.eventually (eventually_gt_atTop 0)] with j hj
  have hp : 0 < (N j : ℝ) := by positivity
  have hr := motion_nonneg m S (L j) (U j)
  change 4 * ((N j : ℝ) * motion m S (L j) (U j) / S) ^ exponent / (N j : ℝ) ^ ((1 : ℝ) / 4) = _
  rw [errorFactor, mul_div_assoc (N j : ℝ) (motion m S (L j) (U j)) S,
    mul_rpow hp.le (by positivity),
    show 2 * (motion m S (L j) (U j) / (2 * S)) = motion m S (L j) (U j) / S by ring,
    show (N j : ℝ) ^ exponent = √(N j : ℝ) * (N j : ℝ) ^ ((1 : ℝ) / 4) by
      rw [sqrt_eq_rpow, ← rpow_add hp];norm_num [exponent]]
  field_simp

variable [IsProbabilityMeasure P]

theorem derivative_bound (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    DerivativeBound y f (fitReport y q) := by
  have ht : param m S ∈ freeDomain f := by
    refine ⟨Uniform.mem m hs, ⟨trivial, trivial⟩, ?_, ?_⟩ <;>
      unfold mask <;> split <;> simp [allowed, param]
  filter_upwards [hf, Strong.consistent ht.1 y, ae_all_iff.mpr (fun b ↦ regular_sample y b hs),
    Move.edge_moments y hs, ae_all_iff.mpr (fun b ↦ coefficient_mean y hs b),
    report_paths y f _ hs (fit_sandwich y hs f q hf)] with
    w hw hcons hx hm hk hpaths N hN z hz b hb _
  have hn := hN.tendsto_atTop
  let Q := fun j ↦ q (N j) w
  have hq : Tendsto Q atTop (𝓝 (param m S)) := (hcons (fun n ↦ q n w) (fun _ ↦ 0)
    tendsto_const_nhds (by
      filter_upwards [hw] with n h
      exact ⟨h.1.1, by simpa using isMaxOn_iff.mp h.2 _ ht⟩)).comp hn
  have hl : Tendsto (fun j ↦ (Q j).2.1) atTop (𝓝 1) := hq.snd_nhds.fst_nhds
  have hr : Tendsto (fun j ↦ (Q j).2.2) atTop (𝓝 1) := hq.snd_nhds.snd_nhds
  have hd (a : Bool) : Tendsto (fun j ↦ deficit (Q j) a) atTop (𝓝 0) := by
    cases a
    · simpa only [inv_one, sub_self] using! ((hl.inv₀ one_ne_zero).sub_const 1)
    · simpa only [inv_one, sub_self] using! ((hr.inv₀ one_ne_zero).sub_const 1)
  let Z := fun j ↦ pair (inputs y (N j) w).2
  let V := fun j ↦ scaled (N j) (deficit (Q j))
  let v := solution f (pair z.2)
  let g := gradient (pair z.2) v b
  have hv' := (hpaths N hN z hz).1
  have hv (a : Bool) : Tendsto (fun j ↦ V j a) atTop (𝓝 (v a)) :=
    tendsto_pi_nhds.mp hv'.snd_nhds.fst_nhds a
  have hZ : Tendsto (fun j ↦ Z j b) atTop (𝓝 (pair z.2 b)) :=
    tendsto_pi_nhds.mp (pair_limit hz.snd_nhds) b
  have hg : Tendsto (fun j ↦ gradient (Z j) (V j) b) atTop (𝓝 g) :=
    hZ.sub (((hv b).sub ((hv (!b)).const_mul r)).div_const 4)
  rcases (kkt f (pair z.2) hb).1.eq_or_lt with h0|h0
  · change g = 0 at h0
    rw [h0] at hg
    refine ⟨_, by simpa only [neg_zero] using hg.neg, Eventually.of_forall ?_⟩
    intro j _ _
    exact le_of_eq (add_neg_cancel (gradient (Z j) (V j) b)).symm
  have hzero : v b = 0 := ((mem f _ b).1.eq_or_lt.resolve_right
    (fun h ↦ h0.ne ((kkt f _ hb).2 h))).symm
  have hstrict : pair z.2 b + v (!b) * (r / 4) < 0 := by
    change g < 0 at h0
    unfold g gradient at h0
    rw [hzero] at h0
    linarith
  obtain ⟨ε, hε, hε'⟩ : ∃ ε > (0 : ℝ), pair z.2 b + v (!b) * (r / 4 + ε * (1 + 1 + 1)) < 0 := by
    have hh : Continuous (fun ε : ℝ ↦ pair z.2 b + v (!b) * (r / 4 + ε * (1 + 1 + 1))) := by
      fun_prop
    have hh' := (hh.continuousWithinAt (s := Ioi 0) (x := 0)).tendsto.eventually
      (gt_mem_nhds (by simpa using hstrict : pair z.2 b + v (!b) * (r / 4 + 0 * (1 + 1 + 1)) < 0))
    exact (Eventually.and (show ∀ᶠ ε in 𝓝[>] (0 : ℝ), 0 < ε from self_mem_nhdsWithin) hh').exists
  obtain ⟨δ, hδ, hbound⟩ := sum_bound y hs hε
  obtain ⟨M, hm⟩ := hm
  let L := fun j ↦ lo (Q j)
  let U := fun j ↦ hi (Q j)
  have he := error_zero (L := L) (U := U) hs hn hv'.fst_nhds.fst_nhds hv'.fst_nhds.snd_nhds
  have hm' := he.mul (hm.comp hn)
  have hd1 := (hx b).2.1.comp hn
  have hd2 := (hx (!b)).2.1.comp hn
  have ht' := ((hZ.add hm').add ((hv b).mul hd1)).add
    ((hv (!b)).mul (((hk b).comp hn).add (((hd1.const_add 1).add hd2).const_mul ε)))
  rw [hzero, zero_mul, zero_mul, add_zero, add_zero] at ht'
  have hh := ht'.eventually (gt_mem_nhds hε')
  have hL : Tendsto L atTop (𝓝 (m - S)) := by
    simpa only [div_one] using! (hq.fst_nhds.fst_nhds.sub
      (hq.fst_nhds.snd_nhds.div hl one_ne_zero))
  have hU : Tendsto U atTop (𝓝 (m + S)) := by
    simpa only [div_one] using! (hq.fst_nhds.fst_nhds.add
      (hq.fst_nhds.snd_nhds.div hr one_ne_zero))
  have hD := ((hL.sub_const (m - S)).abs.add (hU.sub_const (m + S)).abs).div_const (2 * S)
  rw [sub_self, sub_self, abs_zero, add_zero, zero_div] at hD
  refine ⟨fun _ ↦ 0, tendsto_const_nhds, ?_⟩
  filter_upwards [hh, hn.eventually hw, hn.eventually (eventually_gt_atTop 0),
    hl.eventually (lt_mem_nhds zero_lt_one), hr.eventually (lt_mem_nhds zero_lt_one),
    hL.eventually_lt hU (by linarith), hD.eventually (gt_mem_nhds hδ),
    (hd false).eventually (gt_mem_nhds hδ), (hd true).eventually (gt_mem_nhds hδ),
    (span_width_limit y hn hz.fst_nhds).eventually (lt_mem_nhds (by positivity : 0 < 2 * S))]
    with j hj hf' hn' ha hb' hLU hD' h1 h2 hs' _ hpos
  have hc : 0 < deficit (Q j) b :=
    pos_of_mul_pos_right hpos (sqrt_nonneg (N j : ℝ))
  have hpos' := (beats_span y hn' hs' hf'.1 hf'.2).1
  obtain ⟨hfe, hr'⟩ := recover hf'.1 ha hb'
  have hr'' : chart (L j) (U j) (deficit (Q j)) = Q j := hr'
  have hle := hbound hLU hn' (w := w) (hx b).1 hfe
    (by rintro (_|_) <;> first | exact h1.le | exact h2.le) hc hD'.le
    (by rw [hr''];exact hpos') (by rw [hr''];exact hf'.2)
  exact (not_lt_of_ge hle hj).elim

end Asymptotics.FKMLGlobal.Uniform.Cone.Secant

namespace Asymptotics.FKMLGlobal.Uniform.Cone

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

/-- The fitted report jointly with signed margins. Each sign records exact
shape equality for every positive sample size, and limiting ties are null. -/
theorem fit_joint_selection (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    let := source_prob hs
    TendstoInDistribution (fun n w ↦ (fitReport y q n w,
      signed f (inputs y n w) (fitReport y q n w) n)) atTop
      (fun z ↦ (project f z, margin f z)) (fun _ ↦ P) (source S) :=
  joint_selection_limit y f _ hs (fit_meas y q hm) (fit_sandwich y hs f q hf)
    (Secant.derivative_bound y hs f q hf)

omit [IsProbabilityMeasure P] in
theorem fit_shape_zero {n : ℕ} (hn : 0 < n) (q : ℕ → Ω → Chart) (w : Ω) (b : Bool) :
    (fitReport y q n w).2.1 b = 0 ↔ shape b (q n w) = 1 := by
  have hn' : 0 < √(n : ℝ) := by positivity
  simp [fitReport, scaled, deficit, hn'.ne', sub_eq_zero]

/-- For every mask d the joint probability of exactly those shapes equal to
one converges to the corresponding mass under the Gaussian projection. -/
theorem fit_face_probability (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) (d : Bool → Bool) :
    Tendsto (fun n ↦ P {w | ∀ b, shape b (q n w) = 1 ↔ d b = true}) atTop
      (𝓝 (source S {z | face d (solution f (pair z.2))})) := by
  refine (face_probability y f _ hs (fit_meas y q hm) (fit_sandwich y hs f q hf)
    (Secant.derivative_bound y hs f q hf) d).congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  congr 1
  ext w
  simp only [Set.mem_ofPred_eq, face, fit_shape_zero y hn]


/-- The exact uniform event is the negative orthant on free score coordinates. -/
theorem fit_uniform_probability (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w)) :
    Tendsto (fun n ↦ P {w | (q n w).2 = (1, 1)}) atTop
      (𝓝 (multivariateGaussian (0 : Plane) info {z | ∀ b, f b = true → pair z b ≤ 0})) := by
  have ht := fit_face_probability y hs f q hm hf (fun _ ↦ true)
  have he : source S {z | face (fun _ ↦ true) (solution f (pair z.2))} =
      multivariateGaussian (0 : Plane) info {z | ∀ b, f b = true → pair z b ≤ 0} := by
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
    rw [show {z : Data | face (fun _ ↦ true) (solution f (pair z.2))} =
      (univ : Set (ℝ × ℝ)) ×ˢ {z | ∀ b, f b = true → pair z b ≤ 0} by
        ext z
        simp only [mem_prod, mem_univ, true_and, mem_ofPred_eq, ← uniform_iff,
          face, iff_true, funext_iff, Pi.zero_apply]]
    simp only [source, Measure.prod_prod, measure_univ, one_mul]
  rw [he] at ht
  refine ht.congr fun n ↦ ?_
  congr 1
  ext w
  simp [Bool.forall_bool, shape, Prod.ext_iff]

/-- One free shape gives exactly one half in the limit, on either side. -/
theorem fit_uniform_half (hs : 0 < S) (f : Bool → Bool) (q : ℕ → Ω → Chart)
    (hm : ∀ n, Measurable (q n))
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, q n w ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q n w))
    (hb : f false ≠ f true) :
    Tendsto (fun n ↦ P {w | (q n w).2 = (1, 1)}) atTop (𝓝 (1 / 2)) := by
  have h (i : Fin 2) :
      multivariateGaussian (0 : Plane) info {z | z i ≤ 0} = 1 / 2 := by
    let v : Plane := EuclideanSpace.single i 1
    have hv : v ≠ 0 := by
      intro hh
      simpa [v] using congrArg (fun z : Plane ↦ z i) hh
    have hp : 0 < ⟪v, Matrix.toEuclideanCLM (𝕜 := ℝ) info v⟫_ℝ := by
      rw [Matrix.inner_toEuclideanCLM]
      exact (Matrix.posDef_iff_dotProduct_mulVec.mp positive).2
        (fun h ↦ hv (WithLp.ofLp_injective _ h))
    have hl := Face.gaussian_information_coordinate positive.posSemidef v
    have hh := Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr hp).ne'
    rw [← hl.map_eq, Measure.map_apply_of_aemeasurable hl.aemeasurable measurableSet_Iic] at hh
    simpa [Set.preimage, v, EuclideanSpace.inner_single_left] using! hh
  have ht := fit_uniform_probability y hs f q hm hf
  cases h0 : f false <;> cases h1 : f true <;>
    simp [Bool.forall_bool, pair, h0, h1, h] at ht hb
  all_goals simpa only [one_div] using ht

end Asymptotics.FKMLGlobal.Uniform.Cone
