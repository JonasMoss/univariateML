module

public import Asymptotics.Families.GQuantileWald
import all Asymptotics.Families.GQuantileWald

/-!
# Wald separation allowing a moving support

Clip the normalized log ratio from below at −2, using a strictly positive
floor before taking logarithms. This is continuous in a competing density
even at zero. It still lies below the tangent-line upper bound on the
logarithm, strictly away from the true density. A common polynomial envelope
for the densities supplies the boundary estimates.

## Deviations

Only the true distribution needs to put full mass in its own support.
A candidate can assign positive mass outside that support.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
open Asymptotics.GQuantileWald

namespace Asymptotics.GandhZeroWald

noncomputable section

def ratio (f : ℝ → V → ℝ) (p : V) (x : ℝ) (q : V) :=
  if 0 < f x p then f x q / f x p else 1

def d (q : V) := 1 + |log (q 1)|

theorem d_pos (q : V) : 0 < d q := by unfold d; positivity

def clip (f : ℝ → V → ℝ) (p : V) (x : ℝ) (q : V) :=
  log (max (exp (-2*d q)) (ratio f p x q)) / d q

structure Model (f : ℝ → V → ℝ) (p : V) (ν : Measure ℝ) (C : ℝ) : Prop where
  atomless : ∀ x, ν {x} = 0
  pos : ∀ᵐ x ∂ν, 0 < f x p
  entropy : Integrable (fun x ↦ log (f x p)) ν
  cont : ∀ x, ContinuousOn (f x) D
  meas : ∀ q, Measurable (fun x ↦ f x q)
  bound : ∀ x q, q ∈ D → f x q ≤ exp (L (fun y ↦ C - 2 * log (1 + |y|)) x q)
  nonneg : ∀ x q, q ∈ D → 0 ≤ f x q
  normalized : ∀ q ∈ D, Integrable (fun x ↦ ratio f p x q) ν ∧
    (∫ x, ratio f p x q ∂ν) ≤ 1
  unique : ∀ q ∈ D, (∀ᵐ x ∂ν, f x q = f x p) → q = p

variable {ν : Measure ℝ} [IsProbabilityMeasure ν] {f : ℝ → V → ℝ} {p q : V} {C : ℝ}

omit [IsProbabilityMeasure ν] in
private theorem measurable_ratio (h : Model f p ν C) (q : V) :
    Measurable (fun x ↦ ratio f p x q) :=
  Measurable.ite (measurableSet_lt measurable_const (h.meas p))
    ((h.meas q).div (h.meas p)) measurable_const

private theorem clipped_le {u : ℝ} (hu : 0 ≤ u) (q : V) :
    log (max (exp (-2*d q)) u) ≤ u - 1 ∧
    (log (max (exp (-2*d q)) u) = u - 1 → u = 1) := by
  have hd : 1 ≤ d q := by simp [d]
  rcases le_total u (exp (-2*d q)) with he|he
  · rw [max_eq_left he,log_exp]
    constructor <;> intros <;> linarith
  · have hp := (exp_pos _).trans_le he
    rw [max_eq_right he]
    refine ⟨log_le_sub_one_of_pos hp,fun e ↦ ?_⟩
    by_contra hn
    have ha := add_one_lt_exp (sub_ne_zero.mpr hn)
    rw [← e,exp_log hp] at ha
    linarith

private theorem strict_floor (h : Model f p ν C) (hq : q ∈ D) (hn : q ≠ p) :
    ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ x, clip f p x q ≤ g x) ∧ (∫ x, g x ∂ν) < 0 := by
  let r (x : ℝ) := ratio f p x q
  let b (x : ℝ) := log (max (exp (-2*d q)) (r x))
  let gap (x : ℝ) := min 1 (r x - 1 - b x)
  have hr (x : ℝ) : 0 ≤ r x := by
    unfold r ratio
    split
    · exact div_nonneg (h.nonneg x q hq) (by positivity)
    · exact zero_le_one
  have hm : Measurable r := measurable_ratio h q
  have hb : Measurable b := (measurable_const.max hm).log
  have mg : Measurable gap := measurable_const.min ((hm.sub_const 1).sub hb)
  have hn0 (x) : 0 ≤ gap x := le_min zero_le_one (sub_nonneg.mpr (clipped_le (hr x) q).1)
  have hi : Integrable gap ν := by
    refine (integrable_const (μ := ν) (1 : ℝ)).mono' mg.aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hn0 x)]; exact min_le_left _ _
  have hp : 0 < ∫ x, gap x ∂ν := by
    rw [integral_pos_iff_support_of_nonneg hn0 hi]
    by_contra! hzero
    apply hn
    apply h.unique q hq
    have he : ∀ᵐ x ∂ν, gap x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp hzero)
    filter_upwards [he,h.pos] with x hx hxp
    have hu : b x = r x - 1 := by
      refine le_antisymm (clipped_le (hr x) q).1 (le_of_not_gt ?_)
      intro hl
      exact (lt_min zero_lt_one (sub_pos.mpr hl)).ne hx.symm
    have hz := (clipped_le (hr x) q).2 hu
    simpa [r,ratio,hxp,div_eq_one_iff_eq hxp.ne'] using hz
  obtain ⟨hei,he⟩ := h.normalized q hq
  have hj : Integrable (fun x ↦ r x - 1) ν := hei.sub (integrable_const (1 : ℝ))
  refine ⟨fun x ↦ (r x - 1 - gap x) / d q, ((hm.sub_const _).sub mg).div_const _,
    (hj.sub hi).div_const _, ?_, ?_⟩
  · intro x
    apply div_le_div_of_nonneg_right _ (d_pos _).le
    change b x ≤ r x - 1 - gap x
    have hg : gap x ≤ r x - 1 - b x := min_le_right _ _
    linarith
  · rw [integral_div, integral_sub hj hi, integral_sub hei (integrable_const _),
      integral_const, probReal_univ, one_smul]
    exact div_neg_of_neg_of_pos (by linarith) (d_pos _)

private def major (C y : ℝ) := C - 2 * log (1 + |y|)

private def anchor (f : ℝ → V → ℝ) (p : V) (C x : ℝ) : V :=
  !₂[x, exp (C - log (f x p))]

private theorem tail (C : ℝ) : Tail (major C) C 2 := by
  refine ⟨?_,by norm_num,fun x ↦ ?_,fun x hx ↦ ?_⟩
  · unfold major
    fun_prop (disch := intros; positivity)
  · exact sub_le_self _ (mul_nonneg (by norm_num) (log_nonneg (by simp)))
  · unfold major
    exact sub_le_sub le_rfl (mul_le_mul_of_nonneg_left (log_le_log (abs_pos.mpr hx)
      (by linarith)) (by norm_num))

private theorem anchored (x : ℝ) : L (major C) x (anchor f p C x) = log (f x p) := by
  simp [L,major,anchor]

omit [IsProbabilityMeasure ν] in
private theorem compare (h : Model f p ν C) {x : ℝ} (hx : 0 < f x p) (hq : q ∈ D) :
    clip f p x q ≤ max (-2) (contrast (major C) (anchor f p C x) x q) := by
  unfold clip ratio
  rw [ite_eq_left hx]
  rcases le_total (f x q / f x p) (exp (-2*d q)) with hu|hu
  · rw [max_eq_left hu,log_exp,mul_div_cancel_right₀ _ (d_pos _).ne']
    exact le_max_left _ _
  · rw [max_eq_right hu]
    apply le_trans _ (le_max_right _ _)
    unfold contrast
    rw [anchored]
    apply div_le_div_of_nonneg_right _ (d_pos _).le
    have hp : 0 < f x q := by
      simpa using (lt_div_iff₀ hx).mp ((exp_pos _).trans_le hu)
    rw [log_div hp.ne' hx.ne']
    exact sub_le_sub ((log_le_iff_le_exp hp).mpr (h.bound x q hq)) le_rfl

private theorem separates (h : Model f p ν C) {z : Box} (hne : z ≠ embed p) :
    ∃ (U : Set Box) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ q ∈ D ∩ embed ⁻¹' U, clip f p x q ≤ g x) ∧
      (∫ x, g x ∂ν) < 0 := by
  have hm (q : V) : Measurable (fun x ↦ clip f p x q) :=
    (measurable_const.max (measurable_ratio h q)).log.div_const _
  have hc (x : ℝ) : ContinuousOn (clip f p x) D := by
    have hd : ContinuousOn d D :=
      continuousOn_const.add ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn.log
        (fun q hq ↦ (show 0 < q 1 from hq).ne')).abs
    have hr : ContinuousOn (ratio f p x) D := by
      unfold ratio
      by_cases hx : 0 < f x p
      · simpa [hx] using (h.cont x).div_const (f x p)
      · simp [hx,continuousOn_const]
    have he : ContinuousOn (fun q ↦ exp (-2*d q)) D := (continuousOn_const.mul hd).rexp
    exact ((he.sup hr).log (fun q _ ↦
      (lt_max_of_lt_left (exp_pos (-2*d q))).ne')).div hd (fun _ _ ↦ (d_pos _).ne')
  let u (x : ℝ) := |C| + |log (f x p)| + 1
  have hu : Integrable u ν := ((integrable_const _).add h.entropy.abs).add (integrable_const _)
  have hb : ∀ᵐ x ∂ν, ∀ q ∈ D, clip f p x q ≤ u x := by
    filter_upwards [h.pos] with x hx q hq
    refine (compare h hx hq).trans (max_le ?_ ?_)
    · unfold u
      linarith [abs_nonneg C,abs_nonneg (log (f x p))]
    simpa only [anchored] using upper (tail C) (anchor f p C x) q x
  have boundary (he : ∀ᵐ x ∂ν, bad (anchor f p C x) (major C) x z (-(1/2))) :
      ∃ (U : Set Box) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
        (∀ᵐ x ∂ν, ∀ q ∈ D ∩ embed ⁻¹' U, clip f p x q ≤ g x) ∧
        (∫ x, g x ∂ν) < 0 := by
    apply exists_integrable_neighborhood_envelope (floor := fun _ ↦ -(1/2))
      (fun q _ ↦ hm q) hc measurable_const (integrable_const _) hu hb
    · filter_upwards [he,h.pos] with x hx hp ε hε
      obtain ⟨W,hW,hw⟩ := hx
      exact ⟨W,hW,fun q hq ↦ (compare h hp hq.1).trans (max_le (by linarith)
        ((hw q hq).trans (le_add_of_nonneg_right hε.le)))⟩
    · simp
  by_cases hs : z.2 = ⊤
  · exact boundary (ae_of_all _ fun x ↦ scale_top (tail C) _ x hs)
  rcases le_or_gt z.2 0 with hz|hz
  · apply boundary
    have he : ∀ᵐ x ∂ν, x ≠ z.1.toReal := by simpa [ae_iff] using h.atomless z.1.toReal
    filter_upwards [he] with x hx
    simpa only [show (2:ℝ)-1 = 1 by norm_num] using
      scale_zero (tail C) (anchor f p C x) x hz
      (fun he ↦ hx (by rw [he, EReal.toReal_coe]))
  by_cases hmz : z.1 = ⊤ ∨ z.1 = ⊥
  · apply boundary
    refine ae_of_all _ fun x ↦ ?_
    obtain ⟨W,hW,hw⟩ := far (tail C) (anchor f p C x) x hmz hz hs
    exact ⟨W,hW,fun q hq ↦ (hw q hq).trans (by norm_num)⟩
  let q : V := !₂[z.1.toReal,z.2.toReal]
  have hq : q ∈ D := EReal.toReal_pos hz hs
  have he : embed q = z :=
    Prod.ext (EReal.coe_toReal (not_or.mp hmz).1 (not_or.mp hmz).2)
      (EReal.coe_toReal hs (ne_bot_of_gt hz))
  obtain ⟨g,hg,hi,hb',hg'⟩ := strict_floor h hq (fun e ↦ hne (he.symm.trans (congrArg _ e)))
  apply exists_integrable_neighborhood_envelope (fun q _ ↦ hm q) hc hg hi hu hb _ hg'
  refine ae_of_all _ fun x ε hε ↦ ?_
  have hw := (hc x q hq).eventually (gt_mem_nhds
    (show clip f p x q < g x + ε by linarith [hb' x]))
  obtain ⟨W,hW,hw'⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hw
  refine ⟨embed '' W, he ▸ embedding.image_mem_nhds.mpr hW, ?_⟩
  rintro a ⟨ha,b,hb'',he'⟩
  have : a ∈ W := embedding.injective he' ▸ hb''
  exact le_of_lt (hw' ⟨this,ha⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]


theorem consistent (h : Model f p ν C) (s : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
      0 ≤ ∑ i ∈ Finset.range n, clip f p (s.obs i ω) (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  classical
  have he : (fun x ↦ clip f p x p) = fun _ ↦ 0 := by
    funext x
    have hr : ratio f p x p = 1 := by
      unfold ratio
      split
      · exact div_self (by positivity)
      · rfl
    rw [clip,hr,max_eq_right (exp_le_one_iff.mpr (by linarith [d_pos p])),log_one,zero_div]
  refine consistent_of_excludes (domain := D) (K := D) (δ := 0)
    (C := meanGap s (clip f p) p) m id id
    (slack := fun _ _ ↦ 0) ?_ ?_ ?_ ?_
  · refine ⟨fun _ ↦ univ, ?_, ?_⟩
    · simp
    · simp
  · intro ε hε
    obtain ⟨U,hU,hu⟩ := embedding.isEmbedding.isInducing.isOpen_iff.mp
      (Metric.isOpen_ball (x := p) (ε := ε))
    have ht : embed p ∈ U := by
      change p ∈ embed ⁻¹' U
      rw [hu]
      exact Metric.mem_ball_self hε
    have sep (z : (Uᶜ : Set Box)) := separates h (z := z) (fun e ↦ z.prop (e ▸ ht))
    choose W g hw hz hm hi hb hg using sep
    obtain ⟨F,hF⟩ := hU.isClosed_compl.isCompact.elim_finite_subcover W hw
      (fun z h ↦ mem_iUnion.mpr ⟨⟨z,h⟩,hz _⟩)
    obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) (C := meanGap s (clip f p) p)
      F (fun i ↦ D ∩ embed ⁻¹' W i) (fun i _ ↦
        excludes_of_envelope s (by rw [he]; exact measurable_const)
          (by rw [he]; exact integrable_const _) (hm i) (hi i) (hb i)
          (by rw [he,integral_zero]; exact hg i))
    apply hE.mono _ hδ.le
    rintro q ⟨hq,hq'⟩
    have hn : embed q ∈ Uᶜ := by
      change q ∉ embed ⁻¹' U
      rw [hu, Metric.mem_ball]
      exact not_lt.mpr hq'
    obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hn)
    obtain ⟨hf,he⟩ := mem_iUnion.mp hi
    exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hf,hq,he⟩⟩
  · simp
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hg
    apply hbad
    refine ⟨hg.1, rfl, ?_⟩
    let q := m.estimate n ω
    change meanGap s (clip f p) p n ω q ≤ 0
    rw [meanGap, he]
    simp only [empiricalMean, Finset.sum_const_zero, mul_zero, zero_sub, neg_nonpos,
      smul_eq_mul]
    exact mul_nonneg (by positivity) hg.2

end
end Asymptotics.GandhZeroWald
end
