module

import all Asymptotics.Edge.Poisson
public import Asymptotics.Families.FKMLMixedHeldBound
public import Asymptotics.Families.FKMLMixedHeldScale
public import Asymptotics.Families.FKMLMixedHeld
public import Asymptotics.Families.FKMLMixedLocation
import all Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Edge.General
import Asymptotics.Edge.SupportCommon
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Absorbing score errors at a fitted mixed FKML endpoint

## Deviations
Issue #114. The scalar reduction assumes a score envelope. The
scale-only application proves it for a positive opposite shape.
Only inward shifts need a bounded window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {q : Chart} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

theorem central_small (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (j : Fin 3) :
    Tendsto (fun i ↦ scaledSum s (fun p ↦ score t r p j) t i.1 i.2)
      (highProbability P) (𝓝 0) := by
  have hi : MemLp (fun p ↦ score t r p j) 2 unitLaw := by
    simpa [EuclideanSpace.inner_single_right] using
      (moments ht hr).square_integrable (EuclideanSpace.single j 1)
  refine moment_small s (q := 2) (by constructor <;> norm_num) (by linarith [ht.1])
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) j).measurable.comp (measurable_score t r))
    (hi.integrable (by norm_num)) ?_ ?_
  · simpa [EuclideanSpace.inner_single_right] using
      (moments ht hr).centered (EuclideanSpace.single j 1)
  simpa [sq_abs] using hi.integrable_sq

private theorem min_tight (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (s : IIDSample P (gapLaw t r)) :
    BoundedInProbability P (fun n w ↦ (n : ℝ)^t * Threshold.sampleMin s n w) := by
  have he := gap_edge (t := t) ⟨by linarith [ht.1], ht.2⟩ hr
  let := Threshold.weibullExtremeLaw_probability (α := 1/t) he.coefficient_pos
  simpa only [one_div, inv_inv] using boundedInProbability_of_limit
    (SupportEdge.minimum_limit he s)

private theorem absorb_relative {n : ℕ} {A B E F W : ℕ → ℝ} {K h k : ℝ}
    (hk : 0 < k) (hhalf : k ≤ 1 / 2)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (hw : ∑ i ∈ Finset.range n, W i ≤ K * n)
    (hb : K / (k / 2) * n * |h| ≤ ∑ i ∈ Finset.range n, |A i - B i|)
    (hz : ∑ i ∈ Finset.range n, E i = 0)
    (he : ∀ i < n, |E i - (A i + F i)| ≤ k / 2 * |A i - B i| + |h| * W i) :
    |∑ i ∈ Finset.range n, A i| ≤ 2 * (|∑ i ∈ Finset.range n, F i| +
      k * |∑ i ∈ Finset.range n, B i|) := by
  have hd := combine (D := fun i ↦ |E i - (A i + F i)|) hk hs hw hb
    (fun i hi ↦ by simpa only [add_comm, mul_comm] using he i hi)
  have hu := (Finset.abs_sum_le_sum_abs _ _).trans hd
  rw [Finset.sum_sub_distrib, hz, zero_sub, abs_neg, Finset.sum_add_distrib] at hu
  have hv := hu.trans (mul_le_mul_of_nonneg_left (abs_sub _ _) hk.le)
  have ht := abs_sub (∑ i ∈ Finset.range n, (A i + F i)) (∑ i ∈ Finset.range n, F i)
  rw [Finset.sum_add_distrib, add_sub_cancel_right] at ht
  linarith only [hv, ht, mul_le_mul_of_nonneg_right hhalf
    (abs_nonneg (∑ i ∈ Finset.range n, A i))]

theorem scalar_residual_guard (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    {r : ℝ} (hr : r < 1 / 2)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (f : ℝ → ℝ)
    (hs : Tendsto (fun i ↦ scaledSum (fromSide s d) f (orient d q).2.1 i.1 i.2)
      (highProbability P) (𝓝 0))
    (he : ∀ k ∈ Ioc (0 : ℝ) (1 / 2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∃ L > (0 : ℝ), ∀ b > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
        let x := orient d q
        let H := shift x (orient d (Q n w))
        let p := fun i ↦ (fromSide s d).obs i w
        |H| ≤ b ∧ Interior x.2.1 x.2.2 p n H ∧
        ∃ E : ℕ → ℝ, (∑ i ∈ Finset.range n, E i) = 0 ∧
          ∀ i < n, (H < 0 → |H| * L ≤ (1 - p i) ^ r / 2) →
          |E i - (poleTerm x.2.1 x.2.2 (p i) H + f (p i))| ≤
            k * |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| + |H| * W (p i)) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let x := orient d q
  let g := gaps s d q
  let a := fromSide s d
  have hr1 := (orient_domain d hq).2.2
  rw [Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq, sub_zero]
  apply highProbability_of_bounded (min_tight ht hr1 g)
  intro R hR
  apply highProbability_of_bounded (truth_tight ht hr1 g)
  intro T hT
  let k := min (1/2) (ε/8/(1+T))
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/2 := min_le_left _ _
  have hkT : k * T ≤ ε/8 := by
    have : k * (1+T) ≤ ε/8 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    linarith
  obtain ⟨W,hWm,hWi,L,hL,hW⟩ := he (k/2) ⟨half_pos hk, by linarith⟩
  let K := |∫ p, W p ∂unitLaw| + 1
  have hK : 0 < K := by unfold K; positivity
  have hmean : (∫ p, W p ∂unitLaw) < K :=
    (le_abs_self _).trans_lt (lt_add_one _)
  obtain ⟨b,hb,hdom⟩ := pole_dominates a ht hr1 (div_pos hK (half_pos hk))
  obtain ⟨_,_,hwin⟩ := weight_control a hr ht (mul_pos hR hL) zero_lt_one
  have h := hs.abs
  rw [abs_zero] at h
  refine highProbability_of_ae_imp (h.eventually (gt_mem_nhds (show 0 < ε/4 by positivity))) ?_ ?_
  · intro n
    have ho (i) := (g.law i).aemeasurable
    have hme (Y : Ω → ℝ) (hy : AEMeasurable Y P) :
        AEMeasurable (fun w ↦ residualAt g n w (Y w)) P := by
      unfold residualAt Edge.score
      fun_prop
    have hmin := (Threshold.aemeasurable_sampleMin g n).const_mul ((n : ℝ)^x.2.1)
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le (hme _ aemeasurable_const).norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hmin.norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt (hme _ (shift_measurable d q hm n)).norm aemeasurable_const
  filter_upwards [hW b hb, sample_interior s, hdom, hwin, a.empiricalMean_tendsto_ae hWm hWi]
    with w he' hi hd hw hw'
  filter_upwards [he', hd, hw, hw'.eventually (ge_mem_nhds hmean), eventually_gt_atTop 0]
    with n hf₀ hdom' hguard hsum hn hrem htrue hmin
  obtain ⟨hsmall, hint, E, hzero, herr⟩ := hf₀
  let H := shift x (orient d (Q n w))
  let p := fun i ↦ a.obs i w
  have hg (i) : g.obs i w = gap x.2.1 x.2.2 (p i) := by
    unfold p a g
    rw [gaps_obs s d hi, fromSide_obs s d hi]
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hpow := rpow_pos_of_pos hn0 x.2.1
  have hlow : -H < Threshold.sampleMin g n w := by
    apply (Threshold.lt_sampleMin_iff g hn w _).mpr
    intro i hil
    rw [hg]
    linarith [(hint i hil).2]
  rw [Real.norm_eq_abs] at hmin htrue
  have hsum' : ∑ i ∈ Finset.range n, W (p i) ≤ K * n := by
    simp only [empiricalMean, smul_eq_mul, inv_mul_le_iff₀ hn0] at hsum
    rwa [mul_comm K]
  have hab := absorb_relative (F := fun i ↦ f (p i)) hk hk' (pole_sign ht hint) hsum'
    (hdom' H hsmall hint) hzero (by
      intro i hil
      apply herr i hil
      intro hneg
      apply hguard.2 i hil
      rw [abs_of_neg hneg, ← mul_assoc]
      exact mul_le_mul_of_nonneg_right
        ((mul_le_mul_of_nonneg_left hlow.le hpow.le).trans ((le_abs_self _).trans hmin)) hL.le)
  change |residualAt g n w ((n : ℝ)^x.2.1 * H)| < ε
  unfold residualAt at htrue ⊢
  rw [score_identity _ hn w _ hg, mul_div_cancel_left₀ _ hpow.ne',
    abs_div, abs_of_pos hpow, div_lt_iff₀ hpow]
  rw [score_identity _ hn w _ hg, zero_div, abs_div, abs_of_pos hpow,
    div_le_iff₀ hpow] at htrue
  unfold scaledSum at hrem
  rw [abs_div, abs_of_pos hpow, div_lt_iff₀ hpow] at hrem
  apply hab.trans_lt
  unfold basePole
  have ha := mul_le_mul_of_nonneg_left htrue hk.le
  dsimp [p, x] at ha hrem ⊢
  linarith only [ha, hrem, mul_le_mul_of_nonneg_right hkT hpow.le, mul_pos hε hpow]

theorem scalar_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (f : ℝ → ℝ)
    (hs : Tendsto (fun i ↦ scaledSum (fromSide s d) f (orient d q).2.1 i.1 i.2)
      (highProbability P) (𝓝 0))
    (he : ∀ k ∈ Ioc (0 : ℝ) (1 / 2), ∃ W : ℝ → ℝ, Measurable W ∧ Integrable W unitLaw ∧
      ∃ L > (0 : ℝ), ∀ b > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
        let x := orient d q
        let H := shift x (orient d (Q n w))
        let p := fun i ↦ (fromSide s d).obs i w
        |H| ≤ b ∧ Interior x.2.1 x.2.2 p n H ∧
        ∃ E : ℕ → ℝ, (∑ i ∈ Finset.range n, E i) = 0 ∧
          ∀ i < n, (H < 0 → |H| * L ≤ (1 - p i) ^ x.2.2 / 2) →
          |E i - (poleTerm x.2.1 x.2.2 (p i) H + f (p i))| ≤
            k * |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| + |H| * W (p i)) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) :=
  scalar_residual_guard s d hq ht hr.2 hm f hs he

theorem held_scale_residual (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    Tendsto (fun i ↦ residualAt (gaps s d q) i.1 i.2 (scaledShift d q Q i.1 i.2))
      (highProbability P) (𝓝 0) := by
  let x := orient d q
  let g := gaps s d q
  let a := fromSide s d
  have ht0 : 0 < x.2.1 := by unfold x; linarith [ht.1]
  have hr0 : 0 < x.2.2 := hr.1
  have hr' : x.2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨by linarith, hr.2⟩
  refine scalar_residual s d hq ht hr' hm
    (fun p ↦ remainder x.2.1 x.2.2 p + score x.2.1 x.2.2 p 0) ?_ ?_
  · simpa only [scaledSum, Finset.sum_add_distrib, add_div, zero_add] using
      (remainder_small ht hr' a).add (central_small a ht hr' 0)
  intro k hk
  obtain ⟨δ,hδ,W,hWm,hWi,hW⟩ := held_pole_error ht hr hk.1 hk.2
  refine ⟨W,hWm,hWi,2 + x.2.1 / x.2.2,by positivity,?_⟩
  intro b hb
  filter_upwards [held_scale_equation s d hq ht hr' hf, sample_interior s, sample_interior a,
    Strong.held_mle hq (observed s hq), hf] with w he hi hp hc hf'
  have hq' := (hc (some q.1.1) none (some q.2.1) (some q.2.2)
    (by simp [holds, allowed])).2 (fun n ↦ Q n w) hf'
  have hs := ((hq'.fst_nhds.snd_nhds.div_const q.1.2).sub_const 1).abs
  rw [div_self hq.1.ne', sub_self, abs_zero] at hs
  filter_upwards [he, hs.eventually (ge_mem_nhds (lt_min hδ hb)), hf']
    with n hf₀ hsmall hn'
  let H := shift x (orient d (Q n w))
  let p := fun i ↦ a.obs i w
  have hρ : 0 < 1 + H := by rw [show 1 + H = _ from hf₀.2.1]; exact div_pos hn'.1.1.1 hq.1
  rw [← hf₀.2.1, add_sub_cancel_left] at hsmall
  have hint : Interior x.2.1 x.2.2 p n H := by
    intro i hil
    obtain ⟨hv,heq⟩ := hf₀.2.2 i hil
    refine ⟨(gap_inside ht0 hr0 (hp i)).1, ?_⟩
    exact lt_of_lt_of_eq (mul_pos hρ (gap_inside ht0 hr0 hv).1) heq.symm
  refine ⟨(le_min_iff.mp hsmall).2, hint, _, hf₀.1, ?_⟩
  intro i hil hguard
  obtain ⟨hv,heq⟩ := hf₀.2.2 i hil
  rw [← add_assoc]
  exact hW _ (hp i) _ hv H (le_min_iff.mp hsmall).1 heq hguard

attribute [local instance] poissonLaw_probability

/-- With location and both shapes held, relative scale itself has the
fractional endpoint rate. No residual or localization hypothesis. -/
theorem held_scale_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ioo (0 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) atTop
      (fun z : PoissonSpace × V ↦ poissonRoot (1 / (orient d q).2.1) z.1)
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hr' : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2) := ⟨by linarith [hr.1], hr.2⟩
  have hj := held_joint s d hq ht hr' (by simp [holds, allowed]) hm hf
    (fun _ ↦ held_scale_residual s d hq ht hr hm hf)
    (by cases d <;> simp [Free.tangent, fixed, free, side])
  have hl := hj.continuous_comp continuous_fst
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n : ℝ) ^ (orient d q).2.1 *
      ((Q n w).1.2 / q.1.2 - 1)) P := by fun_prop
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [held_scale_equation s d hq ht hr' hf] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  change 0 = (n : ℝ) ^ (orient d q).2.1 * ((Q n w).1.2 / q.1.2 - 1) - scaledShift d q Q n w
  rw [← hn.2.1, add_sub_cancel_left, scaledShift, sub_self]

end Asymptotics.FKMLMixed
