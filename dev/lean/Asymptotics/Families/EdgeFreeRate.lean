module

public import Asymptotics.Families.EdgeJointApprox
import all Asymptotics.Families.EdgeRate
import Asymptotics.Convex.Quadratic

set_option linter.style.header false

/-! # Tightness of a competitive fit with free log scale and shape

Positive definite information supplies a quadratic lower bound for the
joint regular coordinates. Combined with the count margin this controls
the scaled join, width and regular norm as soon as the physical trial is
close to truth. Shrinking neighborhoods account for the random radius
of the local expansion.

## Deviations

Physical consistency on the allowed shape range and a joint expansion
are hypotheses. The chosen fit must be measurable up to null sets and
competitive with truth with probability tending to one.
-/

@[expose] public section

open Real MeasureTheory Filter Topology Set RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.ThinEdge

local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def FreeConsistent (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c m : ℝ) : Prop :=
  ∀ ε > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ (D A : ℝ) (r : JointParam),
    Admissible (depths s c n ω) D A → m ≤ jointTrial v n r 1 →
    0 ≤ freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A r →
    |D / (n * c)| < ε ∧ A / n < ε ∧ ‖jointTrial v n r - (jointPoint v).truth‖ < ε})
    atTop (𝓝 0)

variable {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ} {f : ℝ → JointParam}
    {J : Matrix (Fin 2) (Fin 2) ℝ}

private theorem control_score {k R : ℝ} (hk : 0 < k) {z : JointParam} (hz : ‖z‖ ≤ R)
    (r : JointParam) :
    ⟪z, r⟫ ≤ k / 8 * ‖r‖ ^ 2 + 2 * R ^ 2 / k := by
  apply ((real_inner_le_norm z r).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg r))).trans
  field_simp
  nlinarith only [sq_nonneg (k * ‖r‖ - 4 * R)]

theorem JointExpansion.free_box {s : IIDSample P ν}
    (hb : JointExpansion s N φ v c f (op J)) (hc : 0 < c) (hJ : J.PosDef)
    {δ e K : ℝ} (hδ : 0 < δ) (he : 0 < e) (hK : 0 < K)
    (L : ℝ → ℝ → ℝ) (R : ℝ) :
    ∃ B > 0, ∀ᵐ ω ∂P, ∃ ρ > 0, ∀ᶠ n : ℕ in atTop, ∀ (D A : ℝ) (r : JointParam),
      Margin L v (depths s c n ω) δ e K →
      ‖normalizedScore s f n ω‖ ≤ R →
      Admissible (depths s c n ω) D A →
      0 ≤ freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A r →
      |D / (n * c)| < ρ ∧ A / n < ρ ∧ ‖jointTrial v n r - (jointPoint v).truth‖ < ρ →
      |D| ≤ B ∧ A ≤ B ∧ ‖r‖ ≤ B := by
  have hpos (x : JointParam) (hx : x ≠ 0) : 0 < ⟪op J x, x⟫ := by
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using hJ.dotProduct_mulVec_pos
      (show WithLp.ofLp x ≠ 0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))
  obtain ⟨k, hk, hquad⟩ := exists_quadratic_lower_bound (op J) hpos
  obtain ⟨B, hB, hbox⟩ := rate_box he hk (show 0 < K + 2 * R ^ 2 / k by positivity)
  refine ⟨B, hB, ?_⟩
  filter_upwards [hb] with ω hw
  let b := min (e * c) (k / 8)
  obtain ⟨a, ha, hh⟩ := hw b (by unfold b; positivity)
  have hl : 0 < log (1 + δ) := log_pos (by linarith)
  let ρ := min a (min δ (min (δ / c) (log (1 + δ))))
  refine ⟨ρ, by unfold ρ; positivity, ?_⟩
  filter_upwards [hh, eventually_gt_atTop 0] with n hn hn0 D A r hm hz hf hg hu
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn0
  have hd := hu.1.trans_le (min_le_left _ _)
  have hr := hu.2.2.trans_le (min_le_left _ _)
  have hD : D < δ * n := by
    have hl' : D / (n * c) < δ / c := (lt_of_le_of_lt (le_abs_self _) hu.1).trans_le
      ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
    exact ((div_lt_iff₀ (by positivity)).mp hl').trans_eq (by field_simp)
  have hA : A ≤ δ * n := ((div_lt_iff₀ hn').mp
    (hu.2.1.trans_le ((min_le_right _ _).trans (min_le_left _ _)))).le
  have hcoord (i : Fin 2) : |jointTrial v n r i - (jointPoint v).truth i| < ρ :=
    (PiLp.norm_apply_le (jointTrial v n r - (jointPoint v).truth) i).trans_lt hu.2.2
  have hscale : exp (jointTrial v n r 0) ≤ 1 + δ := by
    have hw0 : |jointTrial v n r 0| < ρ := by
      simpa only [show (jointPoint v).truth 0 = 0 from rfl, sub_zero] using hcoord 0
    exact (le_log_iff_exp_le (by positivity)).mp (((le_abs_self _).trans hw0.le).trans
      ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))))
  have hshape : |jointTrial v n r 1 - v| < δ :=
    (hcoord 1).trans_le ((min_le_right _ _).trans (min_le_left _ _))
  have heD : (n : ℝ) * (D / (n * c)) * c = D := by field_simp
  have hlin : ⟪∑ i : Fin n, f (s.obs i ω), jointTrial v n r - (jointPoint v).truth⟫ =
      ⟪normalizedScore s f n ω, r⟫ := by
    rw [normalizedScore, ← Fin.sum_univ_eq_sum_range (fun i ↦ f (s.obs i ω)),
      jointTrial, add_sub_cancel_left, real_inner_smul_left, real_inner_smul_right]
  have hJr : (n : ℝ) * ⟪op J (jointTrial v n r - (jointPoint v).truth),
      jointTrial v n r - (jointPoint v).truth⟫ = ⟪op J r, r⟫ := by
    rw [jointTrial, add_sub_cancel_left, map_smul, real_inner_smul_left, real_inner_smul_right,
      ← mul_assoc (sqrt n)⁻¹, ← sq, inv_pow, sq_sqrt hn'.le, mul_inv_cancel_left₀ hn'.ne']
  have hrem := (abs_le.mp (hn _ _ hd hr)).2
  rw [heD, hlin, hJr, jointTrial_norm, abs_div, abs_of_pos (mul_pos hn' hc),
    div_pow, sq_sqrt hn'.le, mul_add] at hrem
  have hfirst : b * n * (|D| / (n * c)) ≤ e * |D| := by
    apply (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (min_le_left _ _) hn'.le) (by positivity)).trans_eq
    field_simp
  have hsecond : b * n * (‖r‖ ^ 2 / n) ≤ k / 8 * ‖r‖ ^ 2 := by
    rw [mul_assoc, mul_div_cancel₀ _ hn'.ne']
    exact mul_le_mul_of_nonneg_right (min_le_right _ _) (sq_nonneg _)
  have hout := hm.competitive (a := k / 4) (t := ‖r‖) (U := 2 * R ^ 2 / k) (V := 0)
    (bulk := ∑ i : Fin n, jointGain N φ v (s.obs i ω) (D / (n * c)) (jointTrial v n r))
    hshape hD hA (exp_pos _) hscale hf
    (by linarith only [hrem, hfirst, hsecond, control_score hk hz r, hquad r])
    (by rw [neg_zero]; exact hg)
  rw [add_zero] at hout
  simpa only [abs_norm] using hbox D A ‖r‖ hf.1 hout

variable [IsProbabilityMeasure P]

theorem Family.free_rate (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hcons : FreeConsistent s L N φ v c m)
    (hb : JointExpansion s N φ v c f (op J))
    (hs : ScoreMoments (halfLaw (L v) c) f J)
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (Admissible (depths s c n ω) (D n ω) (A n ω) ∧
      m ≤ jointTrial v n (r n ω) 1 ∧
      0 ≤ freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))})
      atTop (𝓝 0)) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
      P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ ‖r n ω‖ ≤ B)} ≤ ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal (ε / 5)
  have hη : 0 < η := ENNReal.ofReal_pos.mpr (by positivity)
  obtain ⟨δ, hδ, e, he, C, hC, hmargin⟩ := h.sample s
  obtain ⟨R, _, hscore⟩ := exists_eventually_norm_tail (hs.clt s) hη
  let W := C / (ε / 5)
  have hW : 0 < W := by unfold W; positivity
  let K := C * (W + 2)
  have hK : 0 < K := by unfold K; positivity
  obtain ⟨B, hB, hbox⟩ := hb.free_box h.peak hs.posDef hδ he hK L R
  refine ⟨B, hB, ?_⟩
  let M (n : ℕ) := {ω | ¬ Margin L v (depths s c n ω) δ e K}
  let S (n : ℕ) := {ω | R ≤ ‖normalizedScore s f n ω‖}
  let F (n : ℕ) := {ω | ¬ (Admissible (depths s c n ω) (D n ω) (A n ω) ∧
      m ≤ jointTrial v n (r n ω) 1 ∧
      0 ≤ freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))}
  let bad (n : ℕ) := toMeasurable P (M n ∪ S n ∪ F n)
  let escape (n : ℕ) := {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ ‖r n ω‖ ≤ B)}
  let near (n : ℕ) (t : ℝ) := {ω | |D n ω / (n * c)| < t ∧ A n ω / n < t ∧
    ‖jointTrial v n (r n ω) - (jointPoint v).truth‖ < t}
  let E (n : ℕ) (t : ℝ) := (escape n ∩ near n t) \ bad n
  have hm (n : ℕ) (t : ℝ) : NullMeasurableSet (E n t) P := by
    have hd : AEMeasurable (D n) P := measurable_fst.comp_aemeasurable (hmeas n)
    have ha : AEMeasurable (A n) P :=
      (measurable_fst.comp measurable_snd).comp_aemeasurable (hmeas n)
    have hr : AEMeasurable (r n) P :=
      (measurable_snd.comp measurable_snd).comp_aemeasurable (hmeas n)
    have habs {g : Ω → ℝ} (hg : AEMeasurable g P) : AEMeasurable (fun ω ↦ |g ω|) P :=
      continuous_abs.measurable.comp_aemeasurable hg
    have hrt : AEMeasurable (fun ω ↦ ‖jointTrial v n (r n ω) - (jointPoint v).truth‖) P := by
      simp_rw [jointTrial_norm]
      exact hr.norm.div_const _
    have hm' : NullMeasurableSet (escape n) P :=
      ((nullMeasurableSet_le (habs hd) aemeasurable_const).inter
        ((nullMeasurableSet_le ha aemeasurable_const).inter
          (nullMeasurableSet_le hr.norm aemeasurable_const))).compl
    have hn : NullMeasurableSet (near n t) P :=
      (nullMeasurableSet_lt (habs (hd.div_const _)) aemeasurable_const).inter
        ((nullMeasurableSet_lt (ha.div_const _) aemeasurable_const).inter
          (nullMeasurableSet_lt hrt aemeasurable_const))
    exact (hm'.inter hn).diff (measurableSet_toMeasurable _ _).nullMeasurableSet
  have hmono (n : ℕ) : Monotone (E n) := by
    rintro a b hab ω ⟨⟨hw, h₁, h₂, h₃⟩, hgood⟩
    exact ⟨⟨hw, h₁.trans_le hab, h₂.trans_le hab, h₃.trans_le hab⟩, hgood⟩
  have hevent : ∀ᵐ ω ∂P, ∃ t > 0, ∀ᶠ n in atTop, ω ∉ E n t := by
    filter_upwards [hbox] with ω hw
    obtain ⟨t, ht, he'⟩ := hw
    refine ⟨t, ht, ?_⟩
    filter_upwards [he'] with n hn hE
    have hgood : ω ∉ M n ∪ S n ∪ F n := fun H ↦ hE.2 (subset_toMeasurable _ _ H)
    have hM : Margin L v (depths s c n ω) δ e K :=
      not_not.mp fun hno ↦ hgood (Or.inl (Or.inl hno))
    have hS : ‖normalizedScore s f n ω‖ ≤ R :=
      le_of_not_ge fun hno ↦ hgood (Or.inl (Or.inr hno))
    have hF : ω ∉ F n := fun hno ↦ hgood (Or.inr hno)
    obtain ⟨hf, _, hg⟩ := not_not.mp hF
    exact hE.1.1 (hn _ _ _ hM hS hf hg hE.1.2)
  obtain ⟨t, ht, ht'⟩ := shrink_window hm hmono hevent hη
  have hc := hcons t ht
  filter_upwards [ht', hscore, hfit.eventually (gt_mem_nhds hη),
    hc.eventually (gt_mem_nhds hη), eventually_gt_atTop 0] with n hn hs' hf' hc' hn0
  have hM : P (M n) ≤ η := by
    apply (hmargin hn0 hW).trans
    have hne : C / W = ε / 5 := by unfold W; field_simp
    rw [hne]
  have hbad : P (bad n) ≤ η + η + η := by
    unfold bad
    rw [measure_toMeasurable]
    exact (measure_union_le _ _).trans (add_le_add
      ((measure_union_le _ _).trans (add_le_add hM hs'.le)) hf'.le)
  have hbound : η + (η + η + η) + η = ENNReal.ofReal ε := by
    unfold η
    rw [← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity)]
    congr 1
    ring
  rw [← hbound]
  refine le_trans ?_ (add_le_add ((measure_union_le _ _).trans (add_le_add hn hbad)) hc'.le)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hno : ω ∈ bad n
  · exact Or.inl (Or.inr hno)
  apply or_iff_not_imp_right.mpr
  intro hcons'
  have hF : ω ∉ F n := fun hh ↦ hno (subset_toMeasurable _ _ (Or.inr hh))
  obtain ⟨hf, hm, hg⟩ := not_not.mp hF
  exact Or.inl ⟨⟨hw, not_not.mp hcons' _ _ _ hf hm hg⟩, hno⟩

end Asymptotics.ThinEdge

end
