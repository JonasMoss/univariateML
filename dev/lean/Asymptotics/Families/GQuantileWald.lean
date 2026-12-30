module

public import Asymptotics.Confine.Basic
import Mathlib.LinearAlgebra.Matrix.Notation
public import Mathlib.Analysis.SpecialFunctions.Log.Basic

/-!
# Wald separation for fixed-shape location-scale quantile models

Divide each log likelihood contrast by 1 + |log σ|. This preserves comparison
with the true parameter while controlling the spike near a small scale. At a
boundary point each fixed observation except the limiting median then loses
by a strictly positive amount. The interior comparison uses the exponential
likelihood ratio, so competing log densities need not be integrable.

## Deviations

The generic theorem requires a positive continuous standard density with a
polynomial upper tail of order strictly greater than one, finite entropy under
the true law, and correct normalized likelihood ratios.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real

namespace Asymptotics.GQuantileWald

noncomputable section

abbrev V := EuclideanSpace ℝ (Fin 2)
abbrev Box := EReal × EReal

def D : Set V := {p | 0 < p 1}

def embed (p : V) : Box := ((p 0 : ℝ), (p 1 : ℝ))

theorem embedding : IsOpenEmbedding embed :=
  (EReal.isOpenEmbedding_coe.prodMap EReal.isOpenEmbedding_coe).comp
    (((PiLp.homeomorph 2 (fun _ : Fin 2 ↦ ℝ)).trans
      (Homeomorph.piFinTwo (fun _ : Fin 2 ↦ ℝ))).isOpenEmbedding)

def L (f : ℝ → ℝ) (x : ℝ) (p : V) := f ((x - p 0) / p 1) - log (p 1)

def contrast (f : ℝ → ℝ) (p : V) (x : ℝ) (q : V) :=
  (L f x q - L f x p) / (1 + |log (q 1)|)

structure Tail (f : ℝ → ℝ) (C r : ℝ) : Prop where
  cont : Continuous f
  order : 1 < r
  bound : ∀ y, f y ≤ C
  decay : ∀ y ≠ 0, f y ≤ C - r * log |y|

variable {f : ℝ → ℝ} {C r : ℝ} {p : V}

theorem Tail.meas (h : Tail f C r) (q : V) : Measurable (fun x ↦ L f x q) :=
  ((h.cont.comp ((continuous_id.sub continuous_const).div_const _)).sub
    continuous_const).measurable

theorem Tail.continuous (h : Tail f C r) (x : ℝ) : ContinuousOn (L f x) D := by
  have pos (p : V) (hp : p ∈ D) : p 1 ≠ 0 := (show 0 < p 1 from hp).ne'
  have pr (i : Fin 2) : Continuous (fun p : V ↦ p i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i
  exact (h.cont.comp_continuousOn
    ((continuous_const.sub (pr 0)).continuousOn.div (pr 1).continuousOn pos)).sub
      ((pr 1).continuousOn.log pos)

theorem Tail.distance (h : Tail f C r) {x d : ℝ} {q : V} (hq : q ∈ D)
    (hd : 0 < d) (hx : d ≤ |x - q 0|) :
    L f x q ≤ C + (r - 1) * log (q 1) - r * log d := by
  have hs : 0 < q 1 := hq
  have hn := abs_pos.mp (hd.trans_le hx)
  have hr := h.decay _ (div_ne_zero hn hs.ne')
  rw [abs_div, abs_of_pos hs, log_div (abs_pos.mpr hn).ne' hs.ne'] at hr
  unfold L
  linarith [mul_le_mul_of_nonneg_left (log_le_log hd hx) (zero_le_one.trans h.order.le)]

private theorem upper (h : Tail f C r) (p q : V) (x : ℝ) :
    contrast f p x q ≤ |C| + |L f x p| + 1 := by
  unfold contrast
  apply (div_le_iff₀ (by positivity)).mpr
  have hu : L f x q ≤ C - log (q 1) := sub_le_sub (h.bound _) le_rfl
  linarith [le_abs_self C, neg_le_abs (log (q 1)), neg_le_abs (L f x p),
    mul_nonneg (abs_nonneg C) (abs_nonneg (log (q 1))),
    mul_nonneg (abs_nonneg (L f x p)) (abs_nonneg (log (q 1)))]

private def bad (p : V) (f : ℝ → ℝ) (x : ℝ) (z : Box) (b : ℝ) :=
  ∃ W ∈ 𝓝 z, ∀ q ∈ D ∩ embed ⁻¹' W, contrast f p x q ≤ b

private theorem scale_top (h : Tail f C r) (p : V) (x : ℝ) {z : Box} (hz : z.2 = ⊤) :
    bad p f x z (-(1 / 2)) := by
  let T := max 1 (2 * (C - L f x p) + 1)
  refine ⟨Prod.snd ⁻¹' Ioi (exp T : EReal),
    continuous_snd.continuousAt.preimage_mem_nhds (Ioi_mem_nhds ?_), ?_⟩
  · exact hz ▸ EReal.coe_lt_top _
  intro q hq
  have hs : 0 < q 1 := hq.1
  have ht : T < log (q 1) := (lt_log_iff_exp_lt hs).mpr (EReal.coe_lt_coe_iff.mp hq.2)
  obtain ⟨ht1,ht2⟩ := max_lt_iff.mp ht
  unfold contrast L
  rw [abs_of_pos (show 0 < log (q 1) by linarith), div_le_iff₀ (by linarith)]
  unfold L at ht2
  linarith [h.bound ((x - q 0) / q 1)]

private theorem scale_zero (h : Tail f C r) (p : V) (x : ℝ) {z : Box}
    (hz : z.2 ≤ 0) (hn : z.1 ≠ x) : bad p f x z (-((r - 1) / 2)) := by
  obtain ⟨d, hd, U, hU, hu⟩ : ∃ d : ℝ, 0 < d ∧ ∃ U ∈ 𝓝 z,
      ∀ q ∈ embed ⁻¹' U, d ≤ |x - q 0| := by
    rcases lt_or_gt_of_ne hn with hh|hh
    · obtain ⟨y,hy,hy'⟩ := EReal.exists_between_coe_real hh
      refine ⟨x-y, sub_pos.mpr (EReal.coe_lt_coe_iff.mp hy'), Prod.fst ⁻¹' Iio (y : EReal),
        continuous_fst.continuousAt.preimage_mem_nhds (Iio_mem_nhds hy), ?_⟩
      intro q hq
      have : q 0 < y := EReal.coe_lt_coe_iff.mp hq
      linarith [le_abs_self (x - q 0)]
    · obtain ⟨y,hy,hy'⟩ := EReal.exists_between_coe_real hh
      refine ⟨y-x, sub_pos.mpr (EReal.coe_lt_coe_iff.mp hy), Prod.fst ⁻¹' Ioi (y : EReal),
        continuous_fst.continuousAt.preimage_mem_nhds (Ioi_mem_nhds hy'), ?_⟩
      intro q hq
      have : y < q 0 := EReal.coe_lt_coe_iff.mp hq
      linarith [neg_le_abs (x - q 0)]
  have hr : 0 < r-1 := sub_pos.mpr h.order
  let T := min 0 ((2 * (L f x p + r * log d - C) - (r-1)) / (r-1))
  have he : z.2 < (exp T : EReal) :=
    hz.trans_lt (by simpa using (EReal.coe_lt_coe_iff.mpr (exp_pos T)))
  refine ⟨U ∩ Prod.snd ⁻¹' Iio (exp T : EReal),
    inter_mem hU (continuous_snd.continuousAt.preimage_mem_nhds (Iio_mem_nhds he)), ?_⟩
  rintro q ⟨hq, hqU, hqT⟩
  have hs : 0 < q 1 := hq
  have ht : log (q 1) < T := (log_lt_iff_lt_exp hs).mpr (EReal.coe_lt_coe_iff.mp hqT)
  obtain ⟨ht1,ht2⟩ := lt_min_iff.mp ht
  unfold contrast
  rw [abs_of_neg ht1, div_le_iff₀ (by linarith)]
  linarith [h.distance hq hd (hu q hqU), (lt_div_iff₀ hr).mp ht2]

private theorem far (h : Tail f C r) (p : V) (x : ℝ) {z : Box}
    (hz : z.1 = ⊤ ∨ z.1 = ⊥) (hs : 0 < z.2) (hf : z.2 ≠ ⊤) :
    bad p f x z (-1) := by
  let a := z.2.toReal
  have ha : (a : EReal) = z.2 := EReal.coe_toReal hf (ne_bot_of_gt hs)
  have ha0 : 0 < a := EReal.coe_lt_coe_iff.mp (by simpa [ha] using hs)
  let b := log (a / 2)
  let c := log (a + 1)
  let R := exp ((C + (r - 1)*c - L f x p + 1 + |b| + |c|) / r)
  have hr : 0 < r := zero_lt_one.trans h.order
  obtain ⟨U,hU,hu⟩ : ∃ U ∈ 𝓝 z, ∀ q ∈ embed ⁻¹' U, R ≤ |x - q 0| := by
    rcases hz with hz|hz
    · refine ⟨Prod.fst ⁻¹' Ioi ((x+R : ℝ) : EReal),
        continuous_fst.continuousAt.preimage_mem_nhds (Ioi_mem_nhds ?_), ?_⟩
      · simpa [hz] using EReal.coe_lt_top (x+R)
      intro q hq
      have : x+R < q 0 := EReal.coe_lt_coe_iff.mp hq
      linarith [neg_le_abs (x - q 0)]
    · refine ⟨Prod.fst ⁻¹' Iio ((x-R : ℝ) : EReal),
        continuous_fst.continuousAt.preimage_mem_nhds (Iio_mem_nhds ?_), ?_⟩
      · simpa [hz] using EReal.bot_lt_coe (x-R)
      intro q hq
      have : q 0 < x-R := EReal.coe_lt_coe_iff.mp hq
      linarith [le_abs_self (x - q 0)]
  have hll : ((a/2 : ℝ) : EReal) < z.2 := ha ▸ EReal.coe_lt_coe_iff.mpr (by linarith)
  have huu : z.2 < ((a+1 : ℝ) : EReal) := ha ▸ EReal.coe_lt_coe_iff.mpr (by linarith)
  refine ⟨U ∩ Prod.snd ⁻¹' Ioo ((a/2 : ℝ) : EReal) ((a+1 : ℝ) : EReal),
    inter_mem hU (continuous_snd.continuousAt.preimage_mem_nhds (Ioo_mem_nhds hll huu)), ?_⟩
  rintro q ⟨hq,hqU,hl,hu'⟩
  have hl' : b ≤ log (q 1) := log_le_log (by positivity) (EReal.coe_lt_coe_iff.mp hl).le
  have hu'' : log (q 1) ≤ c := log_le_log hq (EReal.coe_lt_coe_iff.mp hu').le
  have hb : |log (q 1)| ≤ |b| + |c| := abs_le.mpr
    ⟨by linarith [neg_le_abs b, abs_nonneg c], by linarith [le_abs_self c, abs_nonneg b]⟩
  have hd := h.distance hq (show 0 < R from exp_pos _) (hu q hqU)
  unfold R at hd
  rw [log_exp, mul_div_cancel₀ _ hr.ne'] at hd
  unfold contrast
  rw [div_le_iff₀ (by positivity)]
  linarith [mul_le_mul_of_nonneg_left hu'' (sub_nonneg.mpr h.order.le)]

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- Sampling conditions in the reported coordinates. The last two equalities
are likelihood-ratio normalization and identifiability in log form. -/
structure Law (f : ℝ → ℝ) (p : V) (ν : Measure ℝ) : Prop where
  atomless : ∀ x, ν {x} = 0
  entropy : Integrable (fun x ↦ L f x p) ν
  normalized : ∀ q ∈ D, (∫ x, exp (L f x q - L f x p) ∂ν) = 1
  unique : ∀ q ∈ D, (∀ᵐ x ∂ν, L f x q = L f x p) → q = p

private theorem strict_floor (h : Tail f C r) (hl : Law f p ν)
    {q : V} (hq : q ∈ D) (hn : q ≠ p) :
    ∃ g : ℝ → ℝ, Measurable g ∧ Integrable g ν ∧
      (∀ x, contrast f p x q ≤ g x) ∧ (∫ x, g x ∂ν) < 0 := by
  let d (x : ℝ) := L f x q - L f x p
  let gap (x : ℝ) := min 1 (exp (d x) - 1 - d x)
  have hd : Measurable d := (h.meas q).sub (h.meas p)
  have hm : Measurable gap := measurable_const.min ((hd.exp.sub_const 1).sub hd)
  have hn0 (x) : 0 ≤ gap x := le_min zero_le_one (by linarith [add_one_le_exp (d x)])
  have hi : Integrable gap ν := by
    refine (integrable_const (μ := ν) (1 : ℝ)).mono' hm.aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hn0 x)]; exact min_le_left _ _
  have hp : 0 < ∫ x, gap x ∂ν := by
    rw [integral_pos_iff_support_of_nonneg hn0 hi]
    by_contra! hzero
    apply hn
    apply hl.unique q hq
    have he : ∀ᵐ x ∂ν, gap x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp hzero)
    filter_upwards [he] with x hx
    by_contra hne
    have hd' := add_one_lt_exp (show d x ≠ 0 from sub_ne_zero.mpr hne)
    exact (lt_min zero_lt_one (show 0 < exp (d x) - 1 - d x by linarith)).ne hx.symm
  let a := 1 + |log (q 1)|
  have ha : 0 < a := by unfold a; positivity
  have he : (∫ x, exp (d x) ∂ν) = 1 := hl.normalized q hq
  have hei : Integrable (fun x ↦ exp (d x)) ν := by
    by_contra hu
    exact zero_ne_one ((integral_undef hu).symm.trans he)
  have hj : Integrable (fun x ↦ exp (d x) - 1) ν := hei.sub (integrable_const (1 : ℝ))
  refine ⟨fun x ↦ (exp (d x) - 1 - gap x) / a, ((hd.exp.sub_const _).sub hm).div_const _,
    (hj.sub hi).div_const _, ?_, ?_⟩
  · intro x
    apply div_le_div_of_nonneg_right _ ha.le
    change d x ≤ exp (d x) - 1 - gap x
    have hg : gap x ≤ exp (d x) - 1 - d x := min_le_right _ _
    linarith
  · rw [integral_div, integral_sub hj hi, integral_sub hei (integrable_const _), he,
      integral_const, probReal_univ, one_smul]
    exact div_neg_of_neg_of_pos (by linarith) ha

private theorem separates (h : Tail f C r) (hl : Law f p ν)
    {z : Box} (hne : z ≠ embed p) :
    ∃ (U : Set Box) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
      (∀ᵐ x ∂ν, ∀ q ∈ D ∩ embed ⁻¹' U, contrast f p x q ≤ g x) ∧
      (∫ x, g x ∂ν) < 0 := by
  have hm (q : V) : Measurable (fun x ↦ contrast f p x q) :=
    ((h.meas q).sub (h.meas p)).div_const _
  have hc (x : ℝ) : ContinuousOn (contrast f p x) D := by
    have hh : ContinuousOn (fun q : V ↦ log (q 1)) D :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn.log
        (fun q hq ↦ (show 0 < q 1 from hq).ne')
    exact ((h.continuous x).sub continuousOn_const).div (continuousOn_const.add hh.abs)
      (fun _ _ ↦ by dsimp; positivity)
  let u (x : ℝ) := |C| + |L f x p| + 1
  have hu : Integrable u ν := ((integrable_const _).add hl.entropy.abs).add (integrable_const _)
  have hb : ∀ᵐ x ∂ν, ∀ q ∈ D, contrast f p x q ≤ u x :=
    ae_of_all _ fun x q _ ↦ upper h p q x
  have boundary {b : ℝ} (hb' : b < 0) (he : ∀ᵐ x ∂ν, bad p f x z b) :
      ∃ (U : Set Box) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧ Measurable g ∧ Integrable g ν ∧
        (∀ᵐ x ∂ν, ∀ q ∈ D ∩ embed ⁻¹' U, contrast f p x q ≤ g x) ∧
        (∫ x, g x ∂ν) < 0 := by
    apply exists_integrable_neighborhood_envelope (floor := fun _ ↦ b)
      (fun q _ ↦ hm q) hc measurable_const (integrable_const _) hu hb
    · filter_upwards [he] with x hx ε hε
      obtain ⟨W,hW,hw⟩ := hx
      exact ⟨W,hW,fun q hq ↦ (hw q hq).trans (le_add_of_nonneg_right hε.le)⟩
    · simpa using hb'
  by_cases hs : z.2 = ⊤
  · exact boundary (by norm_num : -(1/2 : ℝ) < 0) (ae_of_all _ fun x ↦ scale_top h p x hs)
  rcases le_or_gt z.2 0 with hz|hz
  · apply boundary (show -((r-1)/2) < 0 by linarith [h.order])
    have he : ∀ᵐ x ∂ν, x ≠ z.1.toReal := by simpa [ae_iff] using hl.atomless z.1.toReal
    filter_upwards [he] with x hx
    exact scale_zero h p x hz (fun he ↦ hx (by rw [he, EReal.toReal_coe]))
  by_cases hmz : z.1 = ⊤ ∨ z.1 = ⊥
  · exact boundary (by norm_num : (-1 : ℝ) < 0) (ae_of_all _ fun x ↦ far h p x hmz hz hs)
  let q : V := !₂[z.1.toReal,z.2.toReal]
  have hq : q ∈ D := EReal.toReal_pos hz hs
  have he : embed q = z :=
    Prod.ext (EReal.coe_toReal (not_or.mp hmz).1 (not_or.mp hmz).2)
      (EReal.coe_toReal hs (ne_bot_of_gt hz))
  obtain ⟨g,hg,hi,hb',hg'⟩ := strict_floor h hl hq (fun e ↦ hne (he.symm.trans (congrArg _ e)))
  apply exists_integrable_neighborhood_envelope (fun q _ ↦ hm q) hc hg hi hu hb _ hg'
  refine ae_of_all _ fun x ε hε ↦ ?_
  have hw := (hc x q hq).eventually (gt_mem_nhds
    (show contrast f p x q < g x + ε by linarith [hb' x]))
  obtain ⟨W,hW,hw'⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp hw
  refine ⟨embed '' W, he ▸ embedding.image_mem_nhds.mpr hW, ?_⟩
  rintro a ⟨ha,b,hb'',he'⟩
  have : a ∈ W := embedding.injective he' ▸ hb''
  exact le_of_lt (hw' ⟨this,ha⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A competing sequence need only beat the truth with probability
tending to one. The comparison covers lower-dimensional restrictions. -/
theorem consistent_of_competitive (h : Tail f C r) (hl : Law f p ν) (_hp : p ∈ D)
    (s : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
      sampleLogLikelihood s (L f) n ω p ≤ sampleLogLikelihood s (L f) n ω (m.estimate n ω))})
      atTop (𝓝 0)) : Consistent P m.estimate p := by
  classical
  have he : (fun x ↦ contrast f p x p) = fun _ ↦ 0 := by funext x; simp [contrast]
  refine consistent_of_excludes (domain := D) (K := D) (δ := 0)
    (C := meanGap s (contrast f p) p) m id id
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
    have sep (z : (Uᶜ : Set Box)) := separates h hl (z := z) (fun e ↦ z.prop (e ▸ ht))
    choose W g hw hz hm hi hb hg using sep
    obtain ⟨F,hF⟩ := hU.isClosed_compl.isCompact.elim_finite_subcover W hw
      (fun z h ↦ mem_iUnion.mpr ⟨⟨z,h⟩,hz _⟩)
    obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) (C := meanGap s (contrast f p) p)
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
    have hw : sampleLogLikelihood s (L f) n ω p ≤ sampleLogLikelihood s (L f) n ω q :=
      hg.2
    change meanGap s (contrast f p) p n ω q ≤ 0
    rw [meanGap, he]
    simp only [empiricalMean, Finset.sum_const_zero, mul_zero, zero_sub, neg_nonpos,
      smul_eq_mul]
    apply mul_nonneg (by positivity)
    unfold contrast
    simp only [div_eq_mul_inv, ← Finset.sum_mul, Finset.sum_sub_distrib]
    exact mul_nonneg (sub_nonneg.mpr hw) (by positivity)

theorem consistent_on (h : Tail f C r) (hl : Law f p ν) (hp : p ∈ D)
    (s : IIDSample P ν) {S : Set V} (hS : S ⊆ D) (ht : p ∈ S)
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability s (L f) S m) :
    Consistent P m.estimate p := by
  apply consistent_of_competitive h hl hp s m
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  exact fun _ hb hg ↦ hb ⟨hS hg.1, hg.2 ht⟩

/-- Global consistency for maximizing sequences on the entire location-scale
half-plane. No compact parameter range is required. -/
theorem consistent (h : Tail f C r) (hl : Law f p ν) (hp : p ∈ D)
    (s : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability s (L f) D m) : Consistent P m.estimate p :=
  consistent_on h hl hp s (Subset.refl _) hp m hmax

/-- Identifiability follows from scaling at the crossing of two standardized
coordinates and from the impossibility of a nonzero translation period. -/
theorem identifiable (h : Tail f C r) {q : V} (hp : p ∈ D) (hq : q ∈ D)
    (he : ∀ x, L f x q = L f x p) : q = p := by
  have hp' : 0 < p 1 := hp
  have hq' : 0 < q 1 := hq
  have hs : q 1 = p 1 := by
    by_contra hn
    let x := (q 1 * p 0 - p 1 * q 0) / (q 1 - p 1)
    have hx : (x - q 0) / q 1 = (x - p 0) / p 1 := by
      have hd := sub_ne_zero.mpr hn
      unfold x
      field_simp
      ring
    specialize he x
    unfold L at he
    rw [hx] at he
    exact hn (log_injOn_pos hq' hp' (by linarith))
  let d := (p 0 - q 0) / p 1
  have hd (x : ℝ) : f (x + d) = f x := by
    have hh := he (p 0 + x * p 1)
    unfold L at hh
    rw [hs, show (p 0 + x * p 1 - q 0) / p 1 = x + d by unfold d; field_simp; ring,
      show (p 0 + x * p 1 - p 0) / p 1 = x by field_simp; ring] at hh
    linarith
  have hm : p 0 = q 0 := by
    by_contra hn
    have hd0 : 0 < |d| := abs_pos.mpr (div_ne_zero (sub_ne_zero.mpr hn) hp'.ne')
    have hrep (n : ℕ) : f (n*d) = f 0 := by
      induction n with
      | zero => simp
      | succ n ih => rw [Nat.cast_succ, add_mul, one_mul, hd, ih]
    obtain ⟨n, hn⟩ := exists_nat_gt (exp ((C - f 0) / r) / |d|)
    have hn' : exp ((C - f 0) / r) < |n*d| := by
      rw [abs_mul, abs_of_nonneg (Nat.cast_nonneg _)]
      exact (div_lt_iff₀ hd0).mp hn
    have hn0 := (exp_pos _).trans hn'
    have hr := zero_lt_one.trans h.order
    have hb := (div_lt_iff₀ hr).mp ((lt_log_iff_exp_lt hn0).mpr hn')
    linarith [h.decay (n*d) (abs_pos.mp hn0), hrep n]
  ext i
  fin_cases i
  · exact hm.symm
  · exact hs

end
end Asymptotics.GQuantileWald
end
