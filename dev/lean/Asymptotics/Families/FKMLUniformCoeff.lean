module

public import Asymptotics.Families.FKMLUniformShape
import all Asymptotics.Families.TukeyAliasMean
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Continuous second order coefficients for independent shape changes

## Deviations
Fixed support in unit coordinates, including either held shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone
open TukeyLambdaRegular

variable {t v p u h : ℝ}

def e₂ := dslope (dslope Real.exp 0) 0
def l₂ := dslope (dslope Real.log 1) 1

def slope (t v p : ℝ) := -v * log p / (1 + t * v)
def shift (t v p : ℝ) := p * v * log p * dslope Real.exp 0 (cost (t * v) p)
def corr (t v p u h : ℝ) :=
  (v ^ 2 * log u - v * h * dslope Real.log u p) / (1 + t * v) +
  slope t v p ^ 2 * e₂ (cost (t * v) p)

private theorem power (hp : 0 < p) (hc : 0 ≤ t * v) :
    (1 + t * v) * p ^ ((1 + t * v)⁻¹) = (1 + t * v) * p - t * shift t v p := by
  have he := sub_smul_dslope Real.exp 0 (cost (t * v) p)
  rw [smul_eq_mul, sub_zero, exp_zero] at he
  rw [show p ^ ((1 + t * v)⁻¹) = p * exp (cost (t * v) p) by
    rw [rpow_def_of_pos hp, ← exp_log hp] ; simp only [cost, log_exp, ← exp_add];ring_nf]
  unfold shift
  unfold cost at *
  have hd : 0 < 1 + t * v := by linarith
  field_simp at he ⊢
  linear_combination - he

private theorem exp_coeff (hc : 0 ≤ t * v) (hp : p - u = t * h) :
    exp (cost (t * v) p) = 1 - t * v * log u + t ^ 2 * corr t v p u h := by
  have hd : 0 < 1 + t * v := by linarith
  have he : cost (t * v) p = t * slope t v p := by
    unfold cost slope
    field_simp
    ring
  have hh : log p - log u = t * h * dslope log u p := by
    rw [← hp, ← smul_eq_mul, sub_smul_dslope]
  have hm : slope t v p = -v * log u
      + t * ((v ^ 2 * log u - v * h * dslope log u p) / (1 + t * v)) := by
    unfold slope
    rw [div_eq_iff hd.ne', add_mul, mul_assoc t _ (1 + t * v), div_mul_cancel₀ _ hd.ne']
    linear_combination -v * hh
  have hx : exp (cost (t * v) p) - 1 - cost (t * v) p =
      cost (t * v) p ^ 2 * e₂ (cost (t * v) p) := Alias.exp2_eq _
  unfold corr
  rw [he] at hx ⊢
  linear_combination hx + t * hm
variable (k : Box)

def movement (k : Box) (u : ℝ) :=
  (shift (radius k) (a k) (rank k u) - shift (radius k) (b k) (1 - rank k u)) /
    (2 + radius k)

theorem move_eq (hu : u ∈ Ioo (0 : ℝ) 1) :
    rank k u - u = radius k * movement k u := by
  obtain ⟨hp, he⟩ := spec k hu
  have h := eqn k he
  have hl : 0 ≤ radius k * a k := (valid k false).1
  have hr : 0 ≤ radius k * b k := (valid k true).1
  simp only [delta, Pi.smul_apply, smul_eq_mul, dir, Bool.false_eq_true, ite_false, ite_true] at h
  rw [mul_sub (1 + radius k * b k), power hp.1 hl, power (sub_pos.mpr hp.2) hr] at h
  have ht : 0 ≤ radius k := k.1.2.1
  unfold movement
  field_simp
  unfold b at *
  linarith

def second (k : Box) (u : ℝ) :=
  (corr (radius k) (a k) (rank k u) u (movement k u) +
   corr (radius k) (b k) (1 - rank k u) (1 - u) (-movement k u)) / 2

def first (k : Box) (u : ℝ) := (1 / 2 - lin k u) + radius k * second k u

theorem mean_eq (hu : u ∈ Ioo (0 : ℝ) 1) :
    meanExp k (rank k u) = 1 + radius k * first k u := by
  have hl : 0 ≤ radius k * a k := (valid k false).1
  have hr : 0 ≤ radius k * b k := (valid k true).1
  simp only [meanExp, delta, Pi.smul_apply, smul_eq_mul, dir, Bool.false_eq_true,
    ite_false, ite_true]
  rw [exp_coeff hl (move_eq k hu), exp_coeff hr (show 1 - rank k u - (1 - u) =
    radius k * (-movement k u) by linarith [move_eq k hu])]
  unfold first lin second right left b
  ring

def coeff (k : Box) (u : ℝ) :=
  if u ∈ Ioo (0 : ℝ) 1 then
    l₂ (1 + radius k / 2) / 4 - second k u -
      first k u ^ 2 * l₂ (meanExp k (rank k u))
  else 0

private theorem log_exact (x : ℝ) :
    log x = x - 1 + (x - 1) ^ 2 * l₂ x := by
  have h := sub_smul_dslope Real.log 1 x
  have h' := sub_smul_dslope (dslope Real.log 1) 1 x
  simp only [smul_eq_mul, log_one, dslope_same, Real.deriv_log, inv_one] at h h'
  unfold l₂
  linear_combination -h - (x - 1) * h'

theorem exact_gain (hu : u ∈ Ioo (0 : ℝ) 1) :
    log (rel k u) = radius k * lin k u + radius k ^ 2 * coeff k u := by
  have ht : 0 ≤ radius k := k.1.2.1
  rw [decomp k (spec k hu).1 (spec k hu).2, log_div (by positivity)
    (by unfold meanExp; positivity), log_exact, log_exact (meanExp _ _), coeff, ite_eq_left hu,
    mean_eq k hu]
  unfold first
  ring


@[fun_prop] private theorem de : Continuous (dslope Real.exp 0) :=
  continuous_iff_continuousAt.mpr fun _ ↦ (analyticAt_rexp.dslope _).continuousAt

@[fun_prop] private theorem d2 : Continuous e₂ :=
  continuous_iff_continuousAt.mpr fun _ ↦ ((analyticAt_rexp.dslope _).dslope _).continuousAt

private theorem dl {g : Box → ℝ} (hg : Continuous g) (hp : ∀ k, 0 < g k) (v : ℝ) :
    Continuous (fun k ↦ dslope Real.log v (g k)) :=
  continuous_iff_continuousAt.mpr fun k ↦
    ((analyticAt_log (hp k)).dslope v).continuousAt.comp hg.continuousAt

private theorem dl2 {g : Box → ℝ} (hg : Continuous g) (hp : ∀ k, 0 < g k) :
    Continuous (fun k ↦ l₂ (g k)) :=
  continuous_iff_continuousAt.mpr fun k ↦
    (((analyticAt_log (hp k)).dslope 1).dslope 1).continuousAt.comp hg.continuousAt

private theorem cont_cost {g v : Box → ℝ} (hg : Continuous g) (hp : ∀ k, 0 < g k)
    (hv : Continuous v) (hn : ∀ k, 0 ≤ radius k * v k) :
    Continuous (fun k ↦ cost (radius k * v k) (g k)) := by
  unfold cost
  fun_prop (disch := intro k; first | exact (hp k).ne' | linarith [hn k])

private theorem cont_corr {g v h : Box → ℝ} (hg : Continuous g) (hp : ∀ k, 0 < g k)
    (hv : Continuous v) (hn : ∀ k, 0 ≤ radius k * v k) (hh : Continuous h) (u : ℝ) :
    Continuous (fun k ↦ corr (radius k) (v k) (g k) u (h k)) := by
  have hd := dl hg hp u
  have hc := cont_cost hg hp hv hn
  unfold corr slope
  fun_prop (disch := intro k; first | exact (hp k).ne' | linarith [hn k])

theorem continuous_coeff (u : ℝ) : Continuous (fun k ↦ coeff k u) := by
  by_cases hu : u ∈ Ioo (0 : ℝ) 1
  · have hp (k) := (spec k hu).1.1
    have hq (k) := sub_pos.mpr (spec k hu).1.2
    have hl (k) : 0 ≤ radius k * a k := (valid k false).1
    have hr (k) : 0 ≤ radius k * b k := (valid k true).1
    have hg := rank_cont hu
    have hj : Continuous (fun k ↦ 1 - rank k u) := continuous_const.sub hg
    have ha := cont_cost hg hp a_cont hl
    have hb := cont_cost hj hq b_cont hr
    have ht (k) : 0 ≤ radius k := k.1.2.1
    have hm : Continuous (fun k ↦ movement k u) := by
      unfold movement shift
      fun_prop (disch := intro k; first | exact (hp k).ne' | exact (hq k).ne' | linarith [ht k])
    have hs : Continuous (fun k ↦ second k u) :=
      ((cont_corr hg hp a_cont hl hm u).add (cont_corr hj hq b_cont hr hm.neg (1 - u))).div_const _
    have hf : Continuous (fun k ↦ first k u) := by unfold first lin; fun_prop
    have h1 := dl2 (g := fun k ↦ 1 + radius k / 2) (by fun_prop) (fun k ↦ by linarith [ht k])
    have h2 := dl2 (g := fun k ↦ meanExp k (rank k u)) (by
      simp only [meanExp, delta, Pi.smul_apply, smul_eq_mul, dir, Bool.false_eq_true,
        ite_false, ite_true]
      fun_prop) (fun k ↦ by unfold meanExp;positivity)
    simp only [coeff, ite_eq_left hu]
    exact ((h1.div_const 4).sub hs).sub ((hf.pow 2).mul h2)
  simp only [coeff, ite_eq_right hu]; exact continuous_const

def approx (k : Box) (n : ℕ) : Box :=
  (⟨max (radius k) (1 / ((n : ℝ) + 1)), ⟨le_max_of_le_right (by positivity),
    max_le k.1.2.2 ((div_le_one (by positivity)).mpr (by simp))⟩⟩, k.2)

theorem approx_pos (n : ℕ) : 0 < radius (approx k n) := lt_max_of_lt_right (by positivity)

theorem approx_limit : Tendsto (approx k) atTop (𝓝 k) := by
  suffices h : Tendsto (fun n ↦ (approx k n).1) atTop (𝓝 k.1) from
    h.prodMk_nhds (tendsto_const_nhds (x := k.2))
  apply tendsto_subtype_rng.mpr
  have h := (tendsto_const_nhds (x := radius k)).max tendsto_one_div_add_atTop_nhds_zero_nat
  rw [max_eq_left (show 0 ≤ radius k from k.1.2.1)] at h
  exact h

theorem coeff_eq (ht : 0 < radius k) :
    coeff k = (Ioo (0 : ℝ) 1).indicator (fun u ↦
      (log (rel k u) - radius k * lin k u) / radius k ^ 2) := by
  funext u
  by_cases hu : u ∈ Ioo (0 : ℝ) 1
  · rw [indicator_of_mem hu, exact_gain k hu, add_sub_cancel_left,
      mul_div_cancel_left₀ _ (by positivity)]
  simp [coeff, hu]

theorem coeff_meas : Measurable (coeff k) := by
  have hm (n : ℕ) : Measurable (coeff (approx k n)) := by
    rw [coeff_eq _ (approx_pos k n)]
    have hd : Measurable (rel (approx k n)) := density_measurable (dom _)
    apply Measurable.indicator _ measurableSet_Ioo
    unfold lin right left
    fun_prop
  exact measurable_of_tendsto_metrizable' atTop hm
     (tendsto_pi_nhds.mpr fun u ↦ ((continuous_coeff u).tendsto _).comp (approx_limit k))

theorem coeff_bound (u : ℝ) : ‖coeff k u‖ ≤ 2 * Alias.weight u ^ 2 := by
  by_cases hu : u ∈ Ioo (0 : ℝ) 1
  · apply le_of_tendsto (((continuous_coeff u).tendsto _).comp (approx_limit k)).norm
    filter_upwards with n
    change ‖coeff (approx k n) u‖ ≤ _
    rw [coeff_eq _ (approx_pos k n), indicator_of_mem hu, Real.norm_eq_abs, abs_div,
      abs_of_nonneg (sq_nonneg (radius (approx k n))), div_le_iff₀ (sq_pos_of_pos (approx_pos k n))]
    exact (log_bound _ hu).trans_eq (by ring)
  simp only [coeff, ite_eq_right hu, norm_zero]
  positivity

end Asymptotics.FKMLGlobal.Uniform.Cone
