module

public import Asymptotics.Families.FKMLSlowExpansion
public import Asymptotics.Families.FKMLSlowSlice
public import Asymptotics.Families.FKMLSlowOptimizer
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global mixed FKML limit with only the slow shape free

## Deviations
Issue #114. Either orientation is allowed. The selection is measurable
and almost surely eventually globally maximizing, with location, scale
and fast shape held at truth. The lower face uses a one-sided projection.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

private theorem slow_contrast {l m l₀ u v B C ε η R : ℝ}
    (hl : l - l₀ + B ≤ η * u ^ 2) (hm : -(m - l₀ + C) ≤ η * v ^ 2)
    (he : 0 < η) (h₁ : η ≤ ε) (h₂ : η * R ^ 2 ≤ ε)
    (hv : 0 ≤ v) (hR : v ≤ R) :
    l - m ≤ C - B + ε * (1 + u ^ 2) := by
  linarith only [hl, hm, mul_le_mul_of_nonneg_right h₁ (sq_nonneg u),
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hv hR 2) he.le, h₂]

theorem slow_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hk : q ∈ holds (some q.1.1) (some q.1.2) a b)
    (hd : side d a b = some (orient d q).2.1)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    SliceControl s d hq q.1.1 (some q.1.2) a b Q := by
  intro R hR ε hε
  let η := ε / (1 + R ^ 2)
  have he : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := div_le_self hε.le (le_add_of_nonneg_right (sq_nonneg R))
  have h₂ : η * R ^ 2 ≤ ε := by
    unfold η
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)]
    linarith
  let x := orient d q
  let S := fromSide s d
  have hx : x ∈ domain := orient_domain d hq
  obtain ⟨r, hpos, hquad⟩ := slow_expansion S hx.1 ht hr hR he
  have hlim : Tendsto (fun n : ℕ ↦ R / √(n : ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine ⟨fun _ ↦ True, Eventually.of_forall fun _ ↦ trivial, ?_⟩
  filter_upwards [Strong.held_mle hq (observed s hq), hf, sample_interior s, hquad,
    all_slow_windows S hx.1 hr.2] with w hc hw hu heq hwin
  have hl := (hc (some q.1.1) (some q.1.2) a b hk).2 (fun n ↦ Q n w) hw
  have ho : Continuous (fun z ↦ (orient d z).2.2) := by
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hcons := Metric.tendsto_nhds.mp ((ho.tendsto q).comp hl) r hpos
  filter_upwards [hw, heq, hwin R, hcons, hlim.eventually_lt_const hpos, eventually_gt_atTop 0]
    with n hn hQ hW hfit hRr hn' _
  rw [Real.dist_eq] at hfit
  let f := fixed d (some q.1.2) a b
  let step := fun z : Chart ↦ (orient d z).2.2 - x.2.2
  let v := fun z : Chart ↦ slice f x (orient d z) n
  let L := fun z : Chart ↦ ∑ i ∈ Finset.range n, logAt x (S.obs i w) (step z • slowAxis)
  let L₀ := ∑ i ∈ Finset.range n, logAt x (S.obs i w) 0
  let B := Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info x.2.1 x.2.2))
    (central s d q n w)
  have hcomp (z : Chart) (hz : z ∈ domain ∩ holds (some q.1.1) (some q.1.2) a b)
      (hrz : |step z| ≤ r) :
      ((∀ i < n, 0 < density ((observed s hq).obs i w) z) →
        L z - L₀ + B (v z) ≤ η * ‖v z‖ ^ 2) ∧
      (|step z| ≤ R / √(n : ℝ) → -(L z - L₀ + B (v z)) ≤ η * ‖v z‖ ^ 2) := by
    obtain ⟨hsq, hcrit⟩ := slow_criterion S x (orient d z) ht hr f rfl hn' w
    have hstep := slow_move d hq z hz hd
    have hB : L z - L₀ + B (v z) =
        (∑ i ∈ Finset.range n, residual x (step z • slowAxis) (S.obs i w)) +
          n * (∫ p, rightScore x.2.1 x.2.2 p ^ 2 ∂unitLaw) * step z ^ 2 / 2 := by
      change L z - L₀ + Face.criterion _ (normalizedScore S (score x.2.1 x.2.2) n w)
        (slice f x (orient d z) n) = _
      rw [hcrit]
      simp only [FKMLRegular.residual, Finset.sum_sub_distrib, L, L₀, step]
      ring
    change ‖v z‖ ^ 2 = n * step z ^ 2 at hsq
    rw [hB, hsq]
    refine ⟨fun h ↦ (hQ _ hrz).1 (by rw [hstep]; exact orient_domain d hz.1) ?_, (hQ _ hrz).2⟩
    intro i hi
    rw [slow_density s d hq hu z hz.1 hstep i]
    exact h i hi
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have h := isMaxOn_iff.mp hn.2 q ⟨hq, hk⟩
  rw [total_real _ _ _ _ htrue] at h
  have hp := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) h))
  have hub := (hcomp (Q n w) hn.1 hfit.le).1 hp
  dsimp only [SliceAt]
  intro z hz _ hv
  change ‖v z‖ ≤ R at hv
  have hz' := hv
  unfold v f x at hz'
  rw [slow_slice_norm] at hz'
  have hzn : |step z| ≤ R / √(n : ℝ) := by
    rw [le_div_iff₀ (by positivity), mul_comm]
    exact hz'
  have hstep := slow_move d hq z hz hd
  have hzpos : ∀ i < n, 0 < density ((observed s hq).obs i w) z := by
    intro i hi
    rw [← slow_density s d hq hu z hz.1 hstep i]
    apply hW _ (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis]) _
      (by rw [hstep]; exact orient_domain d hz.1) i hi
    rw [norm_smul, norm_slowAxis, mul_one, norm_eq_abs]
    exact hzn
  refine ⟨L (Q n w), L z, slow_total s d hq hu _ hn.1.1 (slow_move d hq _ hn.1 hd) hp,
    slow_total s d hq hu z hz.1 hstep hzpos, ?_⟩
  exact slow_contrast hub ((hcomp z hz (hzn.trans hRr.le)).2 hzn) he h₁ h₂ (norm_nonneg _) hv

/-- The slow-only global MLE is asymptotically Gaussian in the interior.
At the lower boundary the same Gaussian is projected onto the nonnegative ray. -/
theorem slow_shape_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ √(n : ℝ) *
      ((orient d (Q n w)).2.2 - (orient d q).2.2)) atTop
      (slowProjection (orient d q).2.1 (orient d q).2.2) (fun _ ↦ P)
      (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal) := by
  have hk : q ∈ holds (some q.1.1) (some q.1.2) a b := by
    cases d <;> simp [side, orient] at hd hr' <;> simp [hd, hr', holds, allowed]
  exact slow_shape_of_bound s d hq ht hr hk hd hr' hm hf (slow_control s d hq ht hr hk hd hf)

end Asymptotics.FKMLMixed
