module

public import Asymptotics.Families.GKSkewRatio
import all Asymptotics.Families.GKTailConsistency
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Upper bounds and scale collapse for g-and-k with free skew

With fixed scale or median the log likelihood has an integrable upper
bound. For fixed tail we divide contrasts by a common positive function
of the scale. At vanishing scale the normalized contrast is uniformly
negative off the limiting median.

## Deviations

At least one of median, scale or tail is held. The completely free
model has unbounded likelihood.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


variable {S : Set Fit}

structure Control (p : Param) (g : ℝ) (S : Set Fit) (b : Fit → ℝ) : Prop where
  pos : ∀ r ∈ S, 1 ≤ b r
  cont : ContinuousOn b S
  upper : ∃ u : ℝ → ℝ, Integrable u (μ g p) ∧
    ∀ᵐ x ∂μ g p, ∀ r ∈ S, contrast p g b x r ≤ u x
  high : ∀ (F : Filter Fit) [NeBot F] (a : EReal), S ∈ F →
    Tendsto (fun r ↦ (r.1.1.1 : EReal)) F (𝓝 a) → Tendsto b F atTop → Floor p g b F

def admissible (p : Param) (S : Set Fit) :=
  (∀ r ∈ S, r.1.1.1 = p.1.1) ∨ (∀ r ∈ S, r.1.1.2 = p.1.2) ∨ (∀ r ∈ S, r.1.2 = p.2)

theorem simple (hp : p ∈ D) (g : ℝ)
    (hu : ∃ u : ℝ → ℝ, Integrable u (μ g p) ∧ ∀ᵐ x ∂μ g p, ∀ r ∈ S, logLike x r ≤ u x) :
    Control p g S (fun _ ↦ 1) := by
  obtain ⟨u,hi,he⟩ := hu
  refine ⟨fun _ _ ↦ le_rfl,continuousOn_const,⟨fun x ↦ u x - L g x p,hi.sub (entropy hp g),?_⟩,?_⟩
  · filter_upwards [he] with x hx r hr
    rw [contrast,div_one]
    exact sub_le_sub (hx r hr) le_rfl
  · intro F hF a _ _ ht
    obtain ⟨_,h⟩ := (ht.eventually (eventually_gt_atTop 1)).exists
    exact (lt_irrefl _ h).elim

theorem median (hp : p ∈ D) (g : ℝ) (hs : S ⊆ domain) (ha : ∀ r ∈ S, r.1.1.1 = p.1.1) :
    Control p g S (fun _ ↦ 1) := by
  let _ := prob hp g
  apply simple hp
  have hi : Integrable (fun x ↦ dip (inv g x p)) (μ g p) := by
    change Integrable (dip ∘ fun x ↦ inv g x p) ((gaussianReal 0 1).map (Q g p))
    rw [integrable_map_measure
      (measurable_dip.comp (continuous_inverse hp g).measurable).aestronglyMeasurable
      (Q_cont hp g).measurable.aemeasurable]
    simpa only [Function.comp_def,inv_eval hp] using integrable_dip
  refine ⟨fun x ↦ log 1000 + 1 - log (p.1.2 / 5) + dip (inv g x p),
    (integrable_const _).add hi,?_⟩
  have hn : ∀ᵐ x ∂μ g p, x ≠ p.1.1 := by simpa [ae_iff] using atomless hp g p.1.1
  filter_upwards [hn] with x hx r hr
  have hd : 0 < |x - p.1.1| := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hq : r.1 ∈ D := hs hr
  have hb := UnivariateML.GKTail.score_separated hq.1 hq.2 (eval_inv hq r.2 x)
    hd (by rw [ha _ hr])
  rw [logLike,L_inv hq]
  linarith [dip_bound hp g hx,abs_nonneg (inv r.2 x r.1)]

theorem scale (hp : p ∈ D) (g : ℝ) (hs : S ⊆ domain) (ha : ∀ r ∈ S, r.1.1.2 = p.1.2) :
    Control p g S (fun _ ↦ 1) := by
  let _ := prob hp g
  refine simple hp g ⟨fun _ ↦ -log (p.1.2 / 500) + 1,integrable_const _,?_⟩
  refine ae_of_all _ fun x r hr ↦ ?_
  have hq : r.1 ∈ D := hs hr
  rw [logLike,L_inv hq]
  exact (UnivariateML.GKTail.score_scale hq.1 hq.2 hp.1 (ha _ hr).ge r.2 _).trans
    (sub_le_self _ (abs_nonneg _))

def divisor (r : Fit) : ℝ := 1 + max 0 (-log r.1.1.2)

theorem divisor_one (r : Fit) : 1 ≤ divisor r := le_add_of_nonneg_right (le_max_left _ _)

theorem tail (hp : p ∈ D) (g : ℝ) (hs : S ⊆ domain) (ha : ∀ r ∈ S, r.1.2 = p.2) :
    Control p g S divisor := by
  let _ := prob hp g
  have had (r : Fit) (hr : r ∈ S) : 0 < r.1.1.2 := (hs hr).1
  refine ⟨fun r _ ↦ divisor_one r,?_,?_,?_⟩
  · have hc : Continuous (fun r : Fit ↦ r.1.1.2) := by fun_prop
    have hl := (hc.continuousOn.log (fun r hr ↦ (had r hr).ne')).neg
    have hm : Continuous (fun x : ℝ ↦ 1 + max 0 x) := by fun_prop
    exact hm.comp_continuousOn hl
  · refine ⟨fun x ↦ 1 + |log 500| + |L g x p|,(integrable_const _).add (entropy hp g).abs,?_⟩
    refine ae_of_all _ fun x r hr ↦ ?_
    have hq : r.1 ∈ D := hs hr
    have hv := UnivariateML.GKTail.score_scale hq.1 hq.2 hq.1 le_rfl r.2 (inv r.2 x r.1)
    rw [log_div hq.1.ne' (by norm_num)] at hv
    rw [contrast,div_le_iff₀ (zero_lt_one.trans_le (divisor_one r)),logLike,L_inv hq]
    have h := le_mul_of_one_le_right
      (show 0 ≤ |log 500| + |L g x p| by positivity) (divisor_one r)
    unfold divisor at *
    linarith [le_max_right (0:ℝ) (-log r.1.1.2),neg_le_abs (L g x p),le_abs_self (log 500),
      abs_nonneg (inv r.2 x r.1)]
  · intro F hF a hd hm hb
    let A := 2*p.2+1
    have hA : 0 < A := by unfold A; linarith [hp.2]
    have hneg : -(1/(2*A)) < 0 := by exact neg_neg_of_pos (by positivity)
    refine ⟨fun _ ↦ -(1/(2*A)),measurable_const,integrable_const _,?_,by simpa using hneg⟩
    have hn : ∀ᵐ x ∂μ g p, x ≠ a.toReal := by simpa [ae_iff] using atomless hp g a.toReal
    filter_upwards [hn] with x hx ε hε
    have hn' : a ≠ (x : EReal) := fun h ↦ hx (by rw [h,EReal.toReal_coe])
    have he : ∃ d > (0:ℝ), ∀ᶠ r in F, d ≤ |x - r.1.1.1| := by
      rcases lt_or_gt_of_ne hn' with hl|hl
      · obtain ⟨u,hu,hu'⟩ := EReal.exists_between_coe_real hl
        refine ⟨x-u,sub_pos.mpr (EReal.coe_lt_coe_iff.mp hu'),?_⟩
        filter_upwards [hm.eventually (gt_mem_nhds hu)] with r hr
        linarith [EReal.coe_lt_coe_iff.mp hr,le_abs_self (x-r.1.1.1)]
      · obtain ⟨u,hu,hu'⟩ := EReal.exists_between_coe_real hl
        refine ⟨u-x,sub_pos.mpr (EReal.coe_lt_coe_iff.mp hu),?_⟩
        filter_upwards [hm.eventually (lt_mem_nhds hu')] with r hr
        linarith [EReal.coe_lt_coe_iff.mp hr,neg_le_abs (x-r.1.1.1)]
    obtain ⟨d,hpos,he'⟩ := he
    let T := 2*(1-log (d/2) + A*(log 1000 - log d + 1 - L g x p))
    filter_upwards [hd,he',hb.eventually (eventually_gt_atTop 1),
      hb.eventually (eventually_ge_atTop T)] with r hr hsep hlarge hlarge'
    have hq : r.1 ∈ D := hs hr
    have hu := UnivariateML.GKTail.score_separated hq.1 hq.2
      (eval_inv hq r.2 x) hpos hsep
    have hi := inverse_scale hq r.2 x hpos hsep
    rw [ha _ hr] at hi
    have hle : 0 ≤ -log r.1.1.2 := by
      by_contra! hn
      simp [divisor,max_eq_left hn.le] at hlarge
    have hv : divisor r = 1 - log r.1.1.2 := by simp [divisor,max_eq_right hle,sub_eq_add_neg]
    apply le_trans _ (le_add_of_nonneg_right hε.le)
    rw [contrast,div_le_iff₀ (zero_lt_one.trans hlarge),logLike,L_inv hq,
      neg_mul,div_mul_eq_mul_div,le_neg,div_le_iff₀ (by positivity : 0 < 2*A)]
    unfold T at hlarge'
    change -log r.1.1.2 ≤ -log (d/2) + A * |inv r.2 x r.1| at hi
    linarith only [hi,hlarge',hv,mul_le_mul_of_nonneg_left hu hA.le]

theorem control (hp : p ∈ D) (g : ℝ) (hs : S ⊆ domain) (ha : admissible p S) :
    ∃ b, Control p g S b := by
  rcases ha with h|h|h
  · exact ⟨_,median hp g hs h⟩
  · exact ⟨_,scale hp g hs h⟩
  · exact ⟨_,tail hp g hs h⟩

end
end Asymptotics.GKSkew
end
