module

public import Asymptotics.Families.GandhTailFit
public import UnivariateML.Family.GandhSkew
import all Asymptotics.Families.GandhTailModel
import all Asymptotics.Families.GandhTailContrast
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Continuity and identification of the complete Tukey family

Use the location, scale and tail bundle of the fixed-skew proofs with
skew as a separate coordinate. The density is continued by zero outside
its range. At the edge of support a locally uniform bound in skew forces
this continuation to be continuous. Opposite quantile displacements
recover the skew. Truncating the log ratio below at −2 still gives
strict population separation.

## Deviations

The normalizing constant is dropped from the likelihood. The model
law itself uses the normalized standard normal distribution.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory UnivariateML GQuantile
open Asymptotics.GandhTail
open scoped ENNReal Matrix

namespace Asymptotics.GandhSkew

noncomputable section

variable {n : ℕ} {x : ℝ}

abbrev P4 := Param × ℝ
def domain : Set P4 := {p | p.1 ∈ D}
def f (x : ℝ) (p : P4) := pdf p.2 x p.1
def ν (p : P4) := μ p.2 p.1
def quantile (p : P4) := Q p.2 p.1
def latent (x : ℝ) (p : P4) := inv p.2 x p.1

variable {p q : P4}

theorem quantile_cont (z : ℝ) : Continuous (fun p : P4 ↦ quantile p z) := by
  have hb : Continuous (fun p : P4 ↦ Gandh.base p.2 z) :=
    UnivariateML.GandhSkew.joint_base continuous_snd continuous_const
  simp only [quantile,Q,forward,Gandh.shape]
  fun_prop

private theorem near {x : ℝ} (hp : p ∈ domain) (hx : x ∈ range (quantile p)) :
    ∀ᶠ r in 𝓝[univ ×ˢ domain] (x,p), r.1 ∈ range (quantile r.2) := by
  obtain ⟨z,rfl⟩ := hx
  have ho : IsOpen {r : ℝ × P4 | quantile r.2 (z-1) < r.1 ∧ r.1 < quantile r.2 (z+1)} :=
    (isOpen_lt ((quantile_cont _).comp continuous_snd) continuous_fst).inter
      (isOpen_lt continuous_fst ((quantile_cont _).comp continuous_snd))
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
    (ho.mem_nhds (x := (quantile p z,p)) ⟨
      mono (p := p.1) hp p.2 (by linarith),mono (p := p.1) hp p.2 (by linarith)⟩)]
    with r hr h
  exact GandhTail.bracket (p := r.2.1) (g := r.2.2) hr.2 h.1.le h.2.le

theorem cont_latent {x : ℝ} (hp : p ∈ domain) (hx : x ∈ range (quantile p)) :
    ContinuousWithinAt (Function.uncurry latent) (univ ×ˢ domain) (x,p) := by
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : quantile p y < x :=
      ((mono (p := p.1) hp p.2) hy).trans_eq (eval_inv (g := p.2) (p := p.1) hx)
    have ho : IsOpen {r : ℝ × P4 | quantile r.2 y < r.1} :=
      isOpen_lt ((quantile_cont y).comp continuous_snd) continuous_fst
    filter_upwards [self_mem_nhdsWithin, near hp hx, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds (x := (x,p)) h)] with r hr hv hu
    exact (mono (p := r.2.1) hr.2 r.2.2).lt_iff_lt.mp
      (lt_of_lt_of_eq hu (eval_inv (g := r.2.2) (p := r.2.1) hv).symm)
  · intro y hy
    have h : x < quantile p y :=
      (eval_inv (g := p.2) (p := p.1) hx).symm.trans_lt ((mono (p := p.1) hp p.2) hy)
    have ho : IsOpen {r : ℝ × P4 | r.1 < quantile r.2 y} :=
      isOpen_lt continuous_fst ((quantile_cont y).comp continuous_snd)
    filter_upwards [self_mem_nhdsWithin, near hp hx, mem_nhdsWithin_of_mem_nhds
      (ho.mem_nhds (x := (x,p)) h)] with r hr hv hu
    exact (mono (p := r.2.1) hr.2 r.2.2).lt_iff_lt.mp
      ((eval_inv (g := r.2.2) (p := r.2.1) hv).trans_lt hu)


theorem joint : ContinuousOn (Function.uncurry f) (univ ×ˢ domain) := by
  rintro ⟨x,p⟩ ⟨_,hp⟩
  change p ∈ domain at hp
  have hp' : p.1 ∈ D := hp
  by_cases hx : x ∈ range (quantile p)
  · have hi := cont_latent hp hx
    have hc : ContinuousWithinAt (fun r : ℝ × P4 ↦ exp (score (Gandh.shape r.2.2)
        r.2.1.1.2 r.2.1.2 (Function.uncurry latent r))) (univ ×ˢ domain) (x,p) := by
      apply ContinuousWithinAt.rexp
      unfold score
      apply ContinuousWithinAt.sub (by fun_prop)
      apply ContinuousWithinAt.log
      · have hb : ContinuousWithinAt (fun r : ℝ × P4 ↦ Gandh.base r.2.2 (Function.uncurry latent r))
            (univ ×ˢ domain) (x,p) :=
          UnivariateML.GandhSkew.base_cont.continuousAt.comp_continuousWithinAt
            (f := fun r : ℝ × P4 ↦ (r.2.2,Function.uncurry latent r))
            (show ContinuousWithinAt (fun r : ℝ × P4 ↦ (r.2.2,Function.uncurry latent r))
              (univ ×ˢ domain) (x,p) from
                ContinuousWithinAt.prodMk (by fun_prop) hi)
        simp only [jac,Gandh.shape]
        fun_prop
      · exact ((Gandh.regular p.2).positive hp'.1 hp'.2 _).ne'
    apply hc.congr_of_eventuallyEq _ (by exact ite_eq_left hx)
    filter_upwards [near hp hx] with r hr
    exact ite_eq_left hr
  change Tendsto _ _ (𝓝 (pdf p.2 x p.1))
  change x ∉ range (Q p.2 p.1) at hx
  rw [GandhTail.pdf, ite_eq_right hx]
  apply tendsto_order.2
  constructor
  · exact fun a ha ↦ Eventually.of_forall fun r ↦ ha.trans_le (nn r.2.2 r.1 r.2.1)
  intro b hb
  let c := p.1.1.2/2
  have hc : 0 < c := half_pos hp'.1
  let M := |p.2|+1
  let R := -log c + (M+1)^2/2 - log b
  have ho : IsOpen {r : ℝ × P4 | |r.2.2| < M ∧ c < r.2.1.1.2 ∧
      (r.1 < quantile r.2 (-R) ∨ quantile r.2 R < r.1)} :=
    (isOpen_lt (show Continuous (fun r : ℝ × P4 ↦ |r.2.2|) by fun_prop) continuous_const).inter
    ((isOpen_lt continuous_const (show Continuous (fun r : ℝ × P4 ↦ r.2.1.1.2) by
      fun_prop)).inter
      ((isOpen_lt continuous_fst ((quantile_cont _).comp continuous_snd)).union
        (isOpen_lt ((quantile_cont _).comp continuous_snd) continuous_fst)))
  have he : x < quantile p (-R) ∨ quantile p R < x := by
    by_contra! h
    exact hx (GandhTail.bracket (g := p.2) hp' h.1 h.2)
  filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
    (ho.mem_nhds (x := (x,p)) ⟨lt_add_one _,half_lt_self hp'.1,he⟩)] with r hr hu
  change pdf r.2.2 r.1 r.2.1 < b
  have hr' : r.2.1 ∈ D := hr.2
  unfold GandhTail.pdf
  split
  · rename_i hv
    have h : R < |inv r.2.2 r.1 r.2.1| := by
      by_contra! h
      have ht := (mono hr' r.2.2).monotone
      have hl := (ht (abs_le.mp h).1).trans_eq (eval_inv hv)
      have hw := (eval_inv hv).symm.trans_le (ht (abs_le.mp h).2)
      exact hu.2.2.elim hl.not_gt hw.not_gt
    have hl : (|r.2.2|+1)^2 ≤ (M+1)^2 := by
      have h' : |r.2.2| ≤ M := hu.1.le
      gcongr
    rw [← lt_log_iff_exp_lt hb]
    exact lt_of_le_of_lt (UnivariateML.GandhTail.score_scale hr'.1 hr'.2 hc hu.2.1.le r.2.2 _)
      (by unfold R at h; linarith)
  · exact hb

/-! ## Recovering skew from opposite displacements -/

theorem asymmetry (g : ℝ) (u : Param) :
    Q g u 1 - u.1.1 = exp g * (u.1.1 - Q g u (-1)) := by
  have hb : Gandh.base g 1 = exp g * -Gandh.base g (-1) := by
    by_cases hg : g = 0
    · simp [hg,Gandh.base]
    simp only [Gandh.base,ite_eq_right hg,mul_one,mul_neg,exp_neg]
    field_simp
    ring
  simp only [Q,forward,Gandh.shape,hb,neg_sq]
  ring

theorem identify_Q (hp : p ∈ domain) (hq : q ∈ domain)
    (he : quantile q = quantile p) : q = p := by
  obtain ⟨p,g⟩ := p
  obtain ⟨q,k⟩ := q
  change Q k q = Q g p at he
  change p ∈ D at hp
  change q ∈ D at hq
  have he₀ : Q g p 0 = p.1.1 := by simp [Q,forward,(Gandh.regular g).center]
  have hm : q.1.1 = p.1.1 := by
    simpa [Q,forward,(Gandh.regular g).center,(Gandh.regular k).center] using congrFun he 0
  have h := asymmetry k q
  rw [he,hm,asymmetry] at h
  have hd : 0 < p.1.1 - Q g p (-1) :=
    sub_pos.mpr (((mono hp g) (neg_lt_zero.mpr zero_lt_one)).trans_eq he₀)
  have hk := exp_injective (mul_right_cancel₀ hd.ne' h)
  subst k
  exact Prod.ext (Q_identifies hp hq he) rfl

theorem identify (hp' : p ∈ domain) (hq' : q ∈ domain)
    (he : ∀ᵐ x ∂ν p, f x q = f x p) : q = p := by
  apply identify_Q hp' hq'
  obtain ⟨p,g⟩ := p
  obtain ⟨q,k⟩ := q
  change p ∈ D at hp'
  change q ∈ D at hq'
  have hp := hp'
  have hq := hq'
  change ∀ᵐ x ∂μ g p, pdf k x q = pdf g x p at he
  change Q k q = Q g p
  have h : ∀ᵐ z ∂gaussianReal 0 1, pdf k (Q g p z) q = pdf g (Q g p z) p :=
    ae_of_ae_map (Q_cont p g).measurable.aemeasurable he
  have hv : (fun z ↦ pdf k (Q g p z) q) =ᵐ[volume] (fun z ↦ pdf g (Q g p z) p) :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hf := Measure.eq_of_ae_eq hv ((cont_x hq k).comp (Q_cont p g))
    ((cont_x hp g).comp (Q_cont p g))
  have hd (x : ℝ) : density g p x ≤ density k q x := by
    by_cases hx : x ∈ range (Q g p)
    · obtain ⟨z, rfl⟩ := hx
      unfold density
      rw [show pdf k (Q g p z) q = pdf g (Q g p z) p from congrFun hf z]
    · have hz : density g p x = 0 := by simp [density,GandhTail.pdf,hx]
      exact hz.trans_le (density_nn _ _ _)
  have hi := integrable_density g hp
  have hj := integrable_density k hq
  have hae : density k q =ᵐ[volume] density g p := by
    have hz : ∫ x, density k q x - density g p x = 0 := by
      rw [integral_sub hj hi,normal g hp,normal k hq,sub_self]
    have hh := (integral_eq_zero_iff_of_nonneg (fun x ↦ sub_nonneg.mpr (hd x)) (hj.sub hi)).mp hz
    exact hh.mono fun _ h' ↦ sub_eq_zero.mp h'
  funext z
  have hr : Q g p z ∈ range (Q k q) := by
    rw [← pos_iff, show pdf k (Q g p z) q = pdf g (Q g p z) p from congrFun hf z,pdf_eq hp]
    exact exp_pos _
  obtain ⟨y, hy⟩ := hr
  have h' := cdf_eq hq k y
  rw [hy,integral_congr_ae (ae_restrict_of_ae hae),cdf_eq hp] at h'
  exact (Φ_strict.injective h' ▸ hy)


/-! ## A strict bound for the expected log likelihood ratio -/

def ratio4 (p : P4) (x : ℝ) (q : P4) :=
  if 0 < f x p then f x q / f x p else 1

theorem measurable_ratio4 (hp : p ∈ domain) (hq : q ∈ domain) :
    Measurable (fun x ↦ ratio4 p x q) :=
  Measurable.ite (measurableSet_lt measurable_const (cont_x (p := p.1) hp p.2).measurable)
    ((cont_x (p := q.1) hq q.2).measurable.div
      (cont_x (p := p.1) hp p.2).measurable) measurable_const

theorem ratio4_nn (p : P4) (x : ℝ) (q : P4) : 0 ≤ ratio4 p x q := by
  unfold ratio4 f
  split
  · exact div_nonneg (nn _ _ _) (nn _ _ _)
  · exact zero_le_one

theorem ratio4_mass (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun x ↦ ratio4 p x q) (ν p) ∧
      (∫ x, ratio4 p x q ∂ν p) ≤ 1 := by
  let r := fun x ↦ ratio4 p x q
  have hr := measurable_ratio4 hp hq
  have hh (x : ℝ) : density p.2 p.1 x * r x ≤ density q.2 q.1 x := by
    by_cases h : 0 < f x p
    · unfold r ratio4
      rw [ite_eq_left h]
      unfold density f
      rw [mul_assoc,mul_div_cancel₀ _ (show 0 < pdf p.2 x p.1 from h).ne']
    · have he : pdf p.2 x p.1 = 0 := le_antisymm (le_of_not_gt h) (nn _ _ _)
      rw [density,he,mul_zero,zero_mul]
      exact density_nn _ _ _
  have hi : Integrable (fun x ↦ density p.2 p.1 x * r x) := by
    have hc : Continuous (density p.2 p.1) := continuous_const.mul (cont_x (p := p.1) hp p.2)
    refine (integrable_density q.2 (p := q.1) hq).mono'
      (hc.measurable.mul hr).aestronglyMeasurable ?_
    refine ae_of_all _ fun x ↦ ?_
    rw [Real.norm_of_nonneg (mul_nonneg (density_nn p.2 p.1 x) (ratio4_nn _ _ _))]
    exact hh x
  refine ⟨integrable_of_weighted (g := p.2) (p := p.1) hp hr
    (fun _ ↦ ratio4_nn _ _ _) hi,?_⟩
  rw [ν, GandhTail.change p.2 (p := p.1) hp _ hr]
  exact (integral_mono hi (integrable_density q.2 (p := q.1) hq) hh).trans_eq
    (normal q.2 (p := q.1) hq)

def trunc (p : P4) (x : ℝ) (q : P4) := log (max (exp (-2)) (ratio4 p x q))

theorem strict (hp : p ∈ domain) (hq : q ∈ domain) (hn : q ≠ p) :
    ∃ u : ℝ → ℝ, Measurable u ∧ Integrable u (ν p) ∧
      (∀ x, trunc p x q ≤ u x) ∧ (∫ x, u x ∂ν p) < 0 := by
  let _ : IsProbabilityMeasure (ν p) := prob (p := p.1) hp p.2
  let r (x : ℝ) := ratio4 p x q
  let b (x : ℝ) := log (max (exp (-2)) (r x))
  let gap (x : ℝ) := min 1 (r x - 1 - b x)
  have hr (x : ℝ) : 0 ≤ r x := ratio4_nn _ _ _
  have hm : Measurable r := measurable_ratio4 hp hq
  have hb : Measurable b := (measurable_const.max hm).log
  have mg : Measurable gap := measurable_const.min ((hm.sub_const 1).sub hb)
  have hn0 (x) : 0 ≤ gap x := le_min zero_le_one (sub_nonneg.mpr (GandhTail.clipped_le (hr x)).1)
  have hi : Integrable gap (ν p) := by
    refine (integrable_const (μ := ν p) (1 : ℝ)).mono' mg.aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hn0 x)]; exact min_le_left _ _
  have hpos : 0 < ∫ x, gap x ∂ν p := by
    rw [integral_pos_iff_support_of_nonneg hn0 hi]
    by_contra! hzero
    apply hn
    apply identify hp hq
    have he : ∀ᵐ x ∂ν p, gap x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp hzero)
    filter_upwards [he,pos_ae (p := p.1) hp p.2] with x hx hxp
    have hu : b x = r x - 1 := by
      refine le_antisymm (GandhTail.clipped_le (hr x)).1 (le_of_not_gt ?_)
      intro hl
      exact (lt_min zero_lt_one (sub_pos.mpr hl)).ne hx.symm
    have hz := (GandhTail.clipped_le (hr x)).2 hu
    simpa [r,ratio4,f,hxp,div_eq_one_iff_eq hxp.ne'] using hz
  obtain ⟨hei,he⟩ := ratio4_mass hp hq
  have hj : Integrable (fun x ↦ r x - 1) (ν p) := hei.sub (integrable_const (1 : ℝ))
  refine ⟨fun x ↦ r x - 1 - gap x, (hm.sub_const _).sub mg,
    hj.sub hi, ?_, ?_⟩
  · intro x
    change b x ≤ r x - 1 - gap x
    have hg : gap x ≤ r x - 1 - b x := min_le_right _ _
    linarith
  · rw [integral_sub hj hi, integral_sub hei (integrable_const _),
      integral_const, probReal_univ, one_smul]
    linarith



end
end Asymptotics.GandhSkew
end
