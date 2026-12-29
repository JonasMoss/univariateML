module

public import Asymptotics.Families.FKMLTransitionBalance
public import Asymptotics.Families.FKMLLinkedSmall
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transfer of a linked fit to the fractional pole root, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLTransition

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ}

private theorem smooth (ht : t ∈ Ioo (1/2:ℝ) 1) (hr : r ∈ Range) (hle : r ≤ t) :
    Moment t (smoothTerm r t) := by
  apply smoothTerm_moment_at hr ⟨ht.1.le,ht.2⟩
  let m := ∫ x, x⁻¹ ∂gapLaw r t
  rcases hr.1.eq_or_lt with h|h
  · refine ⟨2,by constructor <;> norm_num,by linarith [ht.1],?_⟩
    have hs : MemLp (smoothTerm r t) 2 unitLaw := by
      apply (memLp_const (120 + |m|)).mono'
      · have hg := measurable_gap r t
        have hm := basePole_measurable r t
        unfold smoothTerm endpointScore FKMLFractionalDensity.score
        fun_prop
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
      simpa only [smoothTerm,basePole,poleTerm,add_zero,norm_eq_abs,
        show 1-2*r = 0 by linarith,rpow_zero,mul_one] using
          remainder_bound_wide hr ⟨ht.1.le,ht.2⟩ m hp
    simpa [sq_abs] using hs.integrable_sq
  obtain ⟨q,hq,hq',hi⟩ := remainder_moment_wide ⟨h,hr.2⟩ ⟨ht.1.le,ht.2⟩ m
  refine ⟨q,hq,hq'.trans_le (mul_le_mul_of_nonneg_right hle (by linarith [hq.1])),?_⟩
  simpa only [smoothTerm,basePole,poleTerm,add_zero] using hi

private theorem small (s : IIDSample P unitLaw) {f : ℝ → ℝ} (hf : Moment t f)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, |∑ j ∈ Finset.range i.1, f (s.obs j i.2)| ≤ ε*(i.1:ℝ)^t := by
  have h := (hf.small s).abs
  rw [abs_zero] at h
  filter_upwards [h.eventually (ge_mem_nhds he),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hn
  have hp := rpow_pos_of_pos (Nat.cast_pos.mpr hn : 0 < (i.1:ℝ)) t
  rwa [scaledSum,abs_div,abs_of_pos hp,div_le_iff₀ hp] at hi

theorem transfer_link (s u : IIDSample P unitLaw) (g : IIDSample P (gapLaw t r))
    (loc : Bool) (ht : t ∈ Ioo (1/2:ℝ) 1) (hr : r ∈ Range) (hlt : r < t)
    (hu : ∀ j w, u.obs j w ∈ Ioo (0:ℝ) 1)
    (ho : ∀ j w, u.obs j w = 1-s.obs j w)
    (hg : ∀ᵐ w ∂P, ∀ j, g.obs j w = gap t r (s.obs j w))
    {H : ℕ → Ω → ℝ}
    (hf : ∀ᵐ w ∂P, ∀ᶠ n in atTop, Stationary loc t r (fun i ↦ s.obs i w) n (H n w))
    (hl : ∀ᵐ w ∂P, Tendsto (fun n ↦ H n w) atTop (𝓝 0))
    (hm : ∀ n : ℕ, AEMeasurable (fun w ↦ (n:ℝ)^t * H n w) P) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^t * H n w) atTop
      (poissonRoot (1/t)) (fun _ ↦ P) (poissonLaw (1/t)) := by
  have ht' : t ∈ Range := ⟨ht.1.le,ht.2⟩
  have ht0 : t ∈ Ioo (0:ℝ) 1 := ⟨pos ht',ht.2⟩
  let Z := poleFit ht0 (dom hr) g
  let c := link loc t r
  have hz : BoundedInProbability P (fun n w ↦ c * Z n w) := by
    have hs := scalar_peak ht (dom hr) g (ae_poleFit ht0 (dom hr) g) (by
      intro ε hε
      filter_upwards [highProbability_atTop P (eventually_gt_atTop 0)] with i hi
      obtain ⟨ha,hb⟩ := poleFit_spec ht0 (dom hr) g hi i.2
      exact ⟨ha,by rw [hb,abs_zero];exact hε⟩)
    exact boundedInProbability_of_limit (hs.continuous_comp (continuous_const.mul continuous_id))
  apply scalar_peak ht (dom hr) g hm
  intro ε hε
  have he : 0 < ε/32 := by positivity
  apply highProbability_of_bounded (truth_tight ht (dom hr) g)
  intro R hR
  let k := min (1/8) (ε/32/R)
  have hk : 0 < k := by unfold k; positivity
  have hbase := basePole_moment_closed hr ht (sub_pos.mpr hlt)
  rw [add_sub_cancel] at hbase
  have hfast : Moment t (smoothTerm t r) := by
    apply smoothTerm_moment_wide ht hr
    simpa only [smoothTerm,basePole,poleTerm,add_zero] using
      remainder_moment_wide ht hr (∫ x, x⁻¹ ∂gapLaw t r)
  have hgood := (FKMLLinked.small_shift_closed u hr ht hlt hu hz he).and
    ((small u hbase he).and ((small s hfast he).and (small u (smooth ht hr hlt.le) he)))
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hv : AEMeasurable (fun w ↦ residualAt g n w 0) P := by
      have h (i : ℕ) := (g.law i).aemeasurable
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hv.norm aemeasurable_const).compl.union
      (accurate_null g (hm n) n ε)
  filter_upwards [balance s loc ht' hr hk hf hl,hg] with w hw hgw
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' hgood' htrue
  obtain ⟨⟨hs,hs'⟩,hy,hf',hg'⟩ := hgood'
  obtain ⟨ha,hb,hb'⟩ := hn
  let p := fun i ↦ s.obs i w
  let D := (n:ℝ)^t
  let z := Z n w / D
  have hd : 0 < D := rpow_pos_of_pos (Nat.cast_pos.mpr hn') t
  obtain ⟨hfe,hroot⟩ := poleFit_spec ht0 (dom hr) g hn' w
  rw [score_identity g hn' w _ hgw] at hroot
  have heq : total t r p n z = 0 := (div_eq_zero_iff.mp hroot).resolve_right hd.ne'
  have hi : Interior t r p n z := by
    intro i hil
    have hx := hfe i hil
    simp only [rate,hgw] at hx
    refine ⟨(ha i hil).1, ?_⟩
    rw [show z = Z n w / D by rfl,← mul_pos_iff_of_pos_left hd,mul_add,mul_div_cancel₀ _ hd.ne']
    exact hx
  have hz' : c*Z n w/(n:ℝ)^t = c*z := mul_div_assoc _ _ _
  simp only [hz',ho] at hs hs' hy hg'
  have horder := order_bound ht' hr (link_bounds loc ht' hr) ha hb hi hs heq
  rw [norm_eq_abs,residualAt,score_identity g hn' w 0 hgw,zero_div,abs_div,
    abs_of_pos hd,div_le_iff₀ hd] at htrue
  constructor
  · intro i hil
    simp only [rate,hgw,← mul_add]
    exact mul_pos hd (ha i hil).2
  rw [score_identity g hn' w _ hgw,mul_div_cancel_left₀ _ hd.ne',abs_div,abs_of_pos hd,div_lt_iff₀ hd]
  exact absorb hd hε hk (min_le_left _ _) ((le_div_iff₀ hR).mp (min_le_right _ _))
    (link_bounds loc ht' hr).2 htrue hy hf' hg' hs' horder hb'

end Asymptotics.FKMLTransition
