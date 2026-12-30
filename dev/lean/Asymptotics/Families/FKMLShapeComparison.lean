module

public import Asymptotics.Families.FKMLSlowExpansion
public import Asymptotics.Families.FKMLSlowSlice
public import Asymptotics.Families.FKMLRegularGain
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# One free FKML shape opposite a fixed shape anywhere in the square

Compare the actual maximized log total with all bounded local trials.
Keeping the squared step in both remainder bounds permits exact decisions
even when the fitted step is much smaller than the root-n scale.

## Deviations
The free shape is below one half and may be at minus one. Location,
scale and the opposite shape are held at truth. These are pointwise
statements for eventual global maximizers, in either orientation.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.SingleShape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {q : Chart} {a b : Option ℝ} {Q : ℕ → Ω → Chart}

def variance (t r : ℝ) := ∫ p, rightScore t r p ^ 2 ∂unitLaw

def cost (J Z v : ℝ) := J * v ^ 2 / 2 - Z * v

def sumAt (q : Chart) (n : ℕ) (w : Ω) (u : ℝ) :=
  ∑ i ∈ Finset.range n, logAt q (s.obs i w) (u • slowAxis)

private theorem identity (q : Chart) {n : ℕ} (hn : 0 < n) (w : Ω) (u : ℝ) :
    (∑ i ∈ Finset.range n, residual q (u • slowAxis) (s.obs i w)) +
      n * variance q.2.1 q.2.2 * u ^ 2 / 2 =
    sumAt s q n w u - sumAt s q n w 0 +
      cost (variance q.2.1 q.2.2) (normalizedScore s (rightScore q.2.1 q.2.2) n w)
        (√(n : ℝ) * u) := by
  simp only [FKMLRegular.residual, real_inner_smul_right, slow_inner, Finset.sum_sub_distrib,
    ← Finset.mul_sum, sumAt, zero_smul, cost, normalizedScore, smul_eq_mul, mul_pow,
    sq_sqrt (Nat.cast_nonneg n)]
  field_simp
  ring

structure Comparison (J Z r R ε X G : ℝ) : Prop where
  feasible : r = -1 → 0 ≤ X
  upper : G + cost J Z X ≤ ε * X ^ 2
  lower : ∀ v : ℝ, |v| ≤ R → (r = -1 → 0 ≤ v) → -(G + cost J Z v) ≤ ε * v ^ 2

variable [IsProbabilityMeasure P]

theorem comparison (d : Bool) (hq : q ∈ domain)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hu : side d b a = none)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q)
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      Comparison (variance x.2.1 x.2.2)
        (normalizedScore (fromSide s d) (rightScore x.2.1 x.2.2) n w)
        x.2.2 R ε (√(n : ℝ) * ((orient d (Q n w)).2.2 - x.2.2)) (sampleGain s q Q n w) := by
  let x := orient d q
  let S := fromSide s d
  let H : Holds := ⟨some q.1.1, some q.1.2, a, b⟩
  have hx := orient_domain d hq
  have hk : q ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hu <;> simp [hd, hu, holds, allowed]
  obtain ⟨δ, hδ, hquad⟩ := slow_expansion_square S hx.1 hx.2.1 hr hR he
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have low : ∀ᶠ n : ℕ in atTop, x.2.2 = -1 ∨ R / √(n : ℝ) < x.2.2 - (-1) := by
    rcases hr.1.eq_or_lt with h | h
    · exact Eventually.of_forall fun _ ↦ .inl h.symm
    filter_upwards [hlim.eventually_lt_const (sub_pos.mpr h)] with n hn using .inr hn
  filter_upwards [Strong.held_mle hq (observed s hq), hf, sample_interior s, hquad,
    all_slow_windows S hx.1 hr.2, gain_eq_total s hq (b := H) hk hf]
    with w hc hw hint hQ hW hG
  have hl := (hc (some q.1.1) (some q.1.2) a b hk).2 (fun n ↦ Q n w) hw
  have ho : Continuous (fun z ↦ (orient d z).2.2) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hcons := Metric.tendsto_nhds.mp ((ho.tendsto q).comp hl) δ hδ
  filter_upwards [hw, hQ, hW R, hG, hcons, hlim.eventually_lt_const hδ, low,
    hlim.eventually_lt_const (sub_pos.mpr (hr.2.trans (by norm_num : (1 : ℝ) / 2 < 1))),
    eventually_gt_atTop 0] with n hn hquad' hwin hgain hfit hsmall hlo hhi hn'
  let u := (orient d (Q n w)).2.2 - x.2.2
  let L := sumAt S x n w
  let G := sampleGain s q Q n w
  have hN : 0 < √(n : ℝ) := by positivity
  have hsq (y : ℝ) : (n : ℝ) * y ^ 2 = (√(n : ℝ) * y) ^ 2 := by
    rw [mul_pow, sq_sqrt (by positivity)]
  have htrue : extendedTotal (observed s hq) logE n w q = ↑(L 0) := by
    refine slow_total s d hq hint q hq (h := (0 : ℝ) • slowAxis) (by simp) ?_
    intro i _
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hint i)]
    exact weight_pos hq (hint i)
  rw [htrue, ← EReal.coe_add] at hgain
  have hp := total_positive (observed s hq) n w hn.1.1 (by
    rw [hgain]
    exact (EReal.bot_lt_coe _).ne')
  have hmove := slow_move d hq _ hn.1 hd
  have heq : L u = L 0 + G := EReal.coe_injective
    ((slow_total s d hq hint _ hn.1.1 hmove hp).symm.trans hgain)
  refine ⟨fun h ↦ mul_nonneg hN.le (sub_nonneg.mpr
    (h.symm ▸ (orient_domain d hn.1.1).2.2.1)), ?_, ?_⟩
  · rw [Real.dist_eq] at hfit
    have h := (hquad' u hfit.le).1 (by rw [hmove]; exact orient_domain d hn.1.1) (by
      intro i hi
      rw [slow_density s d hq hint _ hn.1.1 hmove i]
      exact hp i hi)
    change _ + n * variance x.2.1 x.2.2 * u ^ 2 / 2 ≤ _ at h
    unfold L at heq
    rw [identity S x hn' w u, hsq u, heq, add_sub_cancel_left] at h
    exact h
  intro v hv hv'
  let y := v / √(n : ℝ)
  have hy : |y| ≤ R / √(n : ℝ) := by
    rw [show y = _ from rfl, abs_div, abs_of_pos hN]
    exact div_le_div_of_nonneg_right hv hN.le
  have hy' := abs_le.mp hy
  have hdom : move x (y • slowAxis) ∈ domain := by
    have hm : -1 ≤ x.2.2 + y := by
      rcases hlo with hh | hh
      · rw [hh]
        exact le_add_of_nonneg_right (div_nonneg (hv' hh) hN.le)
      linarith [hy'.1]
    have hM : x.2.2 + y ≤ 1 := by change R / _ < 1 - x.2.2 at hhi; linarith [hy'.2]
    simpa [domain, move, slowAxis] using
      (show 0 < x.1.2 ∧ x.2.1 ∈ Icc (-1 : ℝ) 1 ∧ x.2.2 + y ∈ Icc (-1 : ℝ) 1 from
        ⟨hx.1, hx.2.1, hm, hM⟩)
  let z := orient d (move x (y • slowAxis))
  have hz := orient_domain d hdom
  have hstep : move x (y • slowAxis) = orient d z := by cases d <;> simp [z, orient]
  have hheld : z ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hu <;> simp [hd, hu, z, x, orient, move, slowAxis,
      holds, allowed]
  have hpos : ∀ i < n, 0 < density ((observed s hq).obs i w) z := by
    intro i hi
    rw [← slow_density s d hq hint z hz hstep i]
    exact hwin _ (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis])
      (by rw [norm_smul, norm_slowAxis, mul_one, norm_eq_abs]; exact hy) hdom i hi
  have hmax : L y ≤ L 0 + G := by
    have h := isMaxOn_iff.mp hn.2 z ⟨hz, hheld⟩
    rwa [slow_total s d hq hint z hz hstep hpos, hgain, EReal.coe_le_coe_iff] at h
  have h := (hquad' y (hy.trans hsmall.le)).2 hy
  change -(_ + n * variance x.2.1 x.2.2 * y ^ 2 / 2) ≤ _ at h
  rw [identity S x hn' w y, hsq y, show √(n : ℝ) * y = v from mul_div_cancel₀ _ hN.ne'] at h
  exact le_trans (neg_le_neg (add_le_add_left (sub_le_iff_le_add'.mpr hmax) _)) h

end Asymptotics.FKMLMixed.SingleShape
