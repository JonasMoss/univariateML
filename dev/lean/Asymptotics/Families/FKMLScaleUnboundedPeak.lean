module

public import Asymptotics.Families.FKMLScaleUnboundedError
public import Asymptotics.Families.FKMLScaleLinear
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fractional endpoint limit with scale free and an unbounded opposite tail

## Deviations
Issue #114. The scale equation controls the scale displacement by the
central score and endpoint movement. The common sign of the pole changes
then absorbs the endpoint movement. Both shapes are held at truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

private theorem scale_cost {I M X n z H : ℝ} (hI : 0 < I) (hn : 0 ≤ n)
    (hs : |X - n * z * I| ≤ n * (M * |H| + I / 2 * |z|)) :
    n * (|H| + |z|) ≤ (1 + 2 / I * M) * n * |H| + 2 / I * |X| := by
  have hx := abs_sub X (X - n * z * I)
  rw [sub_sub_cancel, abs_mul, abs_mul, abs_of_nonneg hn, abs_of_pos hI] at hx
  field_simp
  linarith only [hs,hx]

private theorem absorb_two {n : ℕ} {U B E F W : ℕ → ℝ} {K H k I M z X : ℝ}
    (hk : 0 < k) (hk' : k ≤ 1 / 8) (hK : 0 < K) (hI : 0 < I)
    (hs : (∀ i < n, B i ≤ U i) ∨ (∀ i < n, U i ≤ B i))
    (hw : ∑ i ∈ Finset.range n, W i ≤ K * n)
    (hb : K * (1 + 2 / I * M) / k * n * |H| ≤ ∑ i ∈ Finset.range n, |U i - B i|)
    (hz : ∑ i ∈ Finset.range n, E i = 0)
    (he : ∀ i < n, |E i - (U i + F i)| ≤ k * |U i - B i| + (|H| + |z|) * W i)
    (hc : |X - n * z * I| ≤ n * (M * |H| + I / 2 * |z|)) :
    |∑ i ∈ Finset.range n, U i| ≤ 4 * (|∑ i ∈ Finset.range n, F i| +
      2 * k * |∑ i ∈ Finset.range n, B i| + K * (2 / I) * |X|) := by
  have hdiff : ∑ i ∈ Finset.range n, |U i - B i| =
      |(∑ i ∈ Finset.range n, U i) - ∑ i ∈ Finset.range n, B i| := by
    rw [← Finset.sum_sub_distrib]
    rcases hs with h | h
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonneg.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonneg (Finset.sum_nonneg hp)]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonneg (hp i hi)
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonpos.mpr (h i (Finset.mem_range.mp hi))
      rw [abs_of_nonpos (Finset.sum_nonpos hp), ← Finset.sum_neg_distrib]
      exact Finset.sum_congr rfl fun i hi ↦ abs_of_nonpos (hp i hi)
  rw [hdiff, div_mul_eq_mul_div, div_mul_eq_mul_div, div_le_iff₀ hk] at hb
  have hh := hb.trans (mul_le_mul_of_nonneg_right (abs_sub _ _) hk.le)
  have hu := absorb hk.le (by linarith) hs hz he
  have hw' := mul_le_mul_of_nonneg_left hw (show 0 ≤ |H| + |z| by positivity)
  have hc' := mul_le_mul_of_nonneg_left (scale_cost hI (Nat.cast_nonneg n) hc) hK.le
  linarith only [hh, hu, hw', hc', mul_le_mul_of_nonneg_right hk'
    (abs_nonneg (∑ i ∈ Finset.range n, U i)), abs_nonneg (∑ i ∈ Finset.range n, U i)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {q : Chart} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

theorem unbounded_accurate (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q)
    (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2) ε := by
  let x := orient d q
  let g := gaps s d q
  let a := fromSide s d
  let I := info x.2.1 x.2.2 0 0
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr' : x.2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1, by unfold x; linarith [hr.2]⟩
  have hI : 0 < I := (moments ht hr').posDef.diag_pos
  have hr1 := (orient_domain d hq).2.2
  obtain ⟨M,hM,hscale⟩ := scale_relative s d hq ht hr hf (half_pos hI)
  apply highProbability_of_bounded (truth_tight ht hr1 g)
  intro T hT
  let k := min (1 / 8) (ε / 16 / (1+T))
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1 / 8 := min_le_left _ _
  have hkT : k * T ≤ ε / 16 := by
    have : k * (1+T) ≤ ε / 16 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    linarith
  obtain ⟨W,hWm,hWi,_,hW⟩ := unbounded_error ht hr hk (by linarith)
  let K := |∫ p, W p ∂unitLaw| + 1
  have hK : 0 < K := by unfold K; positivity
  have hmean : (∫ p, W p ∂unitLaw) < K :=
    (le_abs_self _).trans_lt (lt_add_one _)
  obtain ⟨b,hb,hdom⟩ := pole_dominates a ht hr1
    (show 0 < K * (1+2 / I * M) / k by positivity)
  have h := (remainder_small ht hr' a).abs.add
    ((central_small a ht hr' 0).abs.const_mul (K * (2 / I)))
  rw [abs_zero,mul_zero,zero_add] at h
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds (show 0 < ε / 8 by positivity))) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    exact accurate_null g (shift_measurable d q hm n) n ε
  filter_upwards [joint_equations s d hq ht (by linarith [hr.2]) hf, hscale,
    sample_interior s, sample_interior a, hdom, a.empiricalMean_tendsto_ae hWm hWi,
    Strong.held_mle hq (observed s hq), hf] with w he hc hi hp hd hw hcons hf'
  have hl := (hcons none none (some q.2.1) (some q.2.2)
    (by simp [holds, allowed])).2 (fun n ↦ Q n w) hf'
  have hρ := hl.fst_nhds.snd_nhds.div_const q.1.2
  rw [div_self hq.1.ne'] at hρ
  have hz := (hρ.sub_const 1).abs
  rw [sub_self, abs_zero] at hz
  have ho : Continuous (orient d) := by
    cases d <;> unfold orient <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hs : ContinuousAt (shift (orient d q)) (orient d q) := by
    unfold shift lower
    fun_prop (disch := exact ht0.ne')
  have hH := (hs.tendsto.comp ((ho.tendsto q).comp hl)).abs
  rw [show shift (orient d q) (orient d q) = 0 by simp [shift], abs_zero] at hH
  have hu := hH.add hz
  rw [zero_add] at hu
  filter_upwards [he,hc,hd,hw.eventually (ge_mem_nhds hmean),hH.eventually (ge_mem_nhds hb),
    hu.eventually (ge_mem_nhds (show 0 < k / 4 by positivity)),
    hf',eventually_gt_atTop 0] with n hfit hlin hdom' hsum hh hδ hn' hn hrem htrue
  let H := shift x (orient d (Q n w))
  let p := fun i ↦ a.obs i w
  have hg (i) : g.obs i w = gap x.2.1 x.2.2 (p i) := by
    unfold p a g
    rw [gaps_obs s d hi, fromSide_obs s d hi]
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hpow := rpow_pos_of_pos hn0 x.2.1
  have hint : Interior x.2.1 x.2.2 p n H := by
    intro i hil
    obtain ⟨hv,heq⟩ := hfit.2.2 i hil
    exact ⟨unbounded_gap_pos ht hr (hp i),
      lt_of_lt_of_eq (mul_pos (div_pos hn'.1.1.1 hq.1) (unbounded_gap_pos ht hr hv)) heq.symm⟩
  have hsum' : ∑ i ∈ Finset.range n, W (p i) ≤ K * n := by
    simp only [empiricalMean, smul_eq_mul, inv_mul_le_iff₀ hn0] at hsum
    rwa [mul_comm K]
  have hab := absorb_two (F := fun i ↦ remainder x.2.1 x.2.2 (p i))
    hk hk' hK hI (pole_sign ht hint) hsum' (hdom' H hh hint) hfit.1 (by
      intro i hil
      obtain ⟨hv,heq⟩ := hfit.2.2 i hil
      exact (le_add_of_nonneg_right (abs_nonneg _)).trans (hW _ (hp i) _ hv _ H hδ heq)) hlin
  change Accurate g n w ((n : ℝ)^x.2.1 * H) ε
  constructor
  · intro i hil
    simp only [rate, hg]
    rw [← mul_add]
    exact mul_pos hpow (hint i hil).2
  change |residualAt g n w ((n : ℝ)^x.2.1 * H)| < ε
  rw [Real.norm_eq_abs] at htrue
  unfold residualAt at htrue ⊢
  rw [score_identity _ hn w _ hg, mul_div_cancel_left₀ _ hpow.ne',
    abs_div, abs_of_pos hpow, div_lt_iff₀ hpow]
  rw [score_identity _ hn w _ hg, zero_div, abs_div, abs_of_pos hpow,
    div_le_iff₀ hpow] at htrue
  unfold scaledSum at hrem
  rw [abs_div, abs_div, abs_of_pos hpow, ← mul_div_assoc, ← add_div, div_lt_iff₀ hpow] at hrem
  apply hab.trans_lt
  unfold basePole
  have ha := mul_le_mul_of_nonneg_left htrue hk.le
  dsimp [S, p, x] at ha hrem ⊢
  linarith only [ha, hrem, mul_le_mul_of_nonneg_right hkT hpow.le, mul_pos hε hpow]

theorem unbounded_peak (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q) := by
  have hr' : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨hr.1, by linarith [hr.2]⟩
  have hk : q ∈ holds none none (some q.2.1) (some q.2.2) := by simp [holds, allowed]
  exact global_peak s d hq ht hr' hk hm hf
    (small_drift_of_accurate s d hq ht hr' hk hm hf (unbounded_accurate s d hq ht hr hm hf))

end Asymptotics.FKMLMixed
