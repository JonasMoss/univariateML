module

public import Asymptotics.Families.GKSkewIdentify
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict discrimination for g-and-k density ratios

Fatou's lemma bounds the mass of each limiting ratio by one. The
jump at an infinite-skew limit and injectivity at finite skew give
strict separation by the square-root inequality.

## Deviations

The ratio is formed relative to a finite true parameter. Limits may
lose mass without affecting the strict inequality.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}

theorem cross_ratio (hp : p ∈ D) (hq : q ∈ D) (g : ℝ) :
    (∫ x, exp (L a x q - L g x p) ∂μ g p) = 1 := by
  have hc : Continuous (fun x ↦ exp (L a x q - L g x p)) :=
    ((L_cont hq a).sub (L_cont hp g)).rexp
  change (∫ x, exp (L a x q - L g x p) ∂(gaussianReal 0 1).map (Q g p)) = 1
  rw [integral_map (Q_cont hp g).measurable.aemeasurable hc.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num)]
  calc
    _ = ∫ x, dens a q x := by
      rw [change hp g (dens a q)]
      apply integral_congr_ae
      refine ae_of_all _ fun z ↦ ?_
      dsimp only
      rw [← pdf hp g z, smul_eq_mul, exp_sub]
      unfold dens
      field_simp
    _ = 1 := by
      rw [change hq a]
      simp_rw [pdf hq]
      exact integral_gaussianPDFReal_eq_one _ (by norm_num)


def quotient (p : Param) (g : ℝ) (v : ℝ → ℝ) (x : ℝ) := ENNReal.ofReal (exp (v x - L g x p))

theorem mass (hp : p ∈ D) (hq : q ∈ D) (g a : ℝ) :
    (∫⁻ x, quotient p g (fun y ↦ L a y q) x ∂μ g p) = 1 := by
  have h := cross_ratio (a := a) hp hq g
  have hi : Integrable (fun x ↦ exp (L a x q - L g x p)) (μ g p) := by
    by_contra hn
    rw [integral_undef hn] at h
    exact zero_ne_one h
  unfold quotient
  rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ (exp_pos _).le),h,
    ENNReal.ofReal_one]

def Different (p : Param) (g : ℝ) (v : ℝ → ℝ) : Prop :=
  Measurable v ∧ (∫⁻ x, quotient p g v x ∂μ g p) ≤ 1 ∧ ¬ ∀ᵐ x ∂μ g p, v x = L g x p

theorem finite_diff (hp : p ∈ D) (hq : q ∈ D) (hne : (q, a) ≠ (p, g)) :
    Different p g (fun x ↦ L a x q) :=
  ⟨(L_cont hq a).measurable,(mass hp hq g a).le,fun he ↦ hne (identify hp hq he)⟩

theorem infinite_diff (hp : p ∈ D) (hq : q ∈ D) (g : ℝ) (ha : a ≠ 0) :
    Different p g (fun x ↦ endScore a x q) := by
  let V (n : ℕ) (x : ℝ) := L (a * n) x q
  have hm (n : ℕ) : Measurable (V n) := (L_cont hq _).measurable
  have ht (x : ℝ) : Tendsto (fun n ↦ V n x) atTop (𝓝 (endScore a x q)) :=
    (skew_limit hq ha x).comp tendsto_natCast_atTop_atTop
  refine ⟨measurable_of_tendsto_metrizable' atTop hm (tendsto_pi_nhds.mpr ht),?_,jump hp hq ha⟩
  apply Unimodal.ratio_mass (Z := fun n ↦ quotient p g (V n))
    (fun n ↦ ((hm n).sub (L_cont hp g).measurable).exp.ennreal_ofReal)
    (fun n ↦ mass hp hq g (a * n))
  exact ae_of_all _ fun x ↦ ENNReal.tendsto_ofReal ((ht x).sub_const (L g x p)).rexp

def contrast (p : Param) (g : ℝ) (b : Fit → ℝ) (x : ℝ) (r : Fit) :=
  (logLike x r - L g x p) / b r

def Floor (p : Param) (g : ℝ) (b : Fit → ℝ) (F : Filter Fit) :=
  ∃ f : ℝ → ℝ, Measurable f ∧ Integrable f (μ g p) ∧
    (∀ᵐ x ∂μ g p, ∀ ε > (0 : ℝ), ∀ᶠ r in F, contrast p g b x r ≤ f x + ε) ∧
    (∫ x, f x ∂μ g p) < 0

theorem Different.floor {v : ℝ → ℝ} {b : Fit → ℝ} {F : Filter Fit}
    (h : Different p g v) (hp : p ∈ D) {k : ℝ} (hk : 0 < k) (hb : Tendsto b F (𝓝 k))
    (ht : ∀ᵐ x ∂μ g p, Tendsto (logLike x) F (𝓝 (v x))) :
    Floor p g b F := by
  let _ := prob hp g
  have hm : Measurable (quotient p g v) :=
    (h.1.sub (L_cont hp g).measurable).exp.ennreal_ofReal
  have hn : ¬ ∀ᵐ x ∂μ g p, (quotient p g v x).toReal = 1 := by
    intro he
    apply h.2.2
    filter_upwards [he] with x hx
    simpa only [quotient,ENNReal.toReal_ofReal (exp_pos _).le,exp_eq_one_iff,sub_eq_zero] using hx
  obtain ⟨hi,he⟩ := Unimodal.ratio_floor hm h.2.1 hn hk
  refine ⟨_,by fun_prop,hi,?_,he⟩
  filter_upwards [ht] with x hx ε hε
  exact Unimodal.upper_near (d := fun r ↦ logLike x r - L g x p) hb hk
    ENNReal.ofReal_ne_top (ENNReal.tendsto_ofReal (hx.sub_const (L g x p)).rexp) hε

end
end Asymptotics.GKSkew
end
