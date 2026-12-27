module

public import Asymptotics.Families.FKMLPivotBasic
public import Asymptotics.Families.FKMLPivotWeak
import all Asymptotics.Families.FKMLFastNear
public import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Differentiating the FKML shape score at a fixed endpoint

## Deviations
Issue #114. The opposite shape stays fixed. The left shape is positive,
and the probability is interior. Clearing the singular powers in the
Jacobian leaves smooth coefficients of the logarithmic term.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.PivotLeft

variable {t a p r : ℝ}

private abbrev E := ℝ × ℝ × ℝ
private def X (a p : ℝ) : E := (a, p, p ^ (1 - a))
private def W (a r p : ℝ) := gap a r p / (a * p ^ a)
private def D (r : ℝ) (x : E) := 1 + x.2.2 * (1 - x.2.1) ^ (r - 1)

private def B (r : ℝ) (x : E) :=
  ((x.1 - 1) - (r - 1) * x.2.1 * x.2.2 * (1 - x.2.1) ^ (r - 2)) / D r x ^ 2

private def U (r : ℝ) (x : E) := -1 / D r x + B r x / x.1

private def V (k : Bool) (r : ℝ) (y : E × ℝ) :=
  -B r y.1 / y.1.1 ^ 2 + if k then (y.2 * B r y.1 - 1) / y.1.1 else 0

private def J (r : ℝ) (y : E × ℝ) := y.2 * B r y.1

private def Y (a r p : ℝ) := (X a p, W a r p)

private theorem smooth (k : Bool) {x : E} (ha : 0 < x.1) (hp : x.2.1 < 1)
    (hx : 0 ≤ x.2.2) (r w : ℝ) :
    ContDiffAt ℝ 1 (U r) x ∧ ContDiffAt ℝ 1 (V k r) (x, w) ∧
    ContDiffAt ℝ 1 (J r) (x, w) := by
  have hq := sub_pos.mpr hp
  have hd : 0 < D r x := by unfold D; positivity
  have hB : ContDiffAt ℝ 1 (B r) x := by
    unfold B D
    fun_prop (disch := first | positivity | exact hq.ne')
  have hb : ContDiffAt ℝ 1 (fun z : E × ℝ ↦ B r z.1) (x, w) :=
    hB.comp (x, w) contDiffAt_fst
  refine ⟨?_, ?_, ?_⟩
  · unfold U
    have hD : ContDiffAt ℝ 1 (D r) x := by
      unfold D
      fun_prop (disch := exact hq.ne')
    fun_prop (disch := positivity)
  · unfold V
    cases k <;> simp only [ Bool.false_eq_true, ↓reduceIte] <;> fun_prop (disch := positivity)
  unfold J
  fun_prop

private theorem gap_form (ha : 0 < a) (r p : ℝ) :
    gap a r p = 1 + a * quantile a r p := by rw [← true_gap ha]; rfl

private theorem normalized (a r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    p ^ a * locationScore a r p = B r (X a p) := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have h2 : p ^ (a - 2) = p ^ a / p ^ 2 := by simpa using rpow_sub_natCast hx.ne' a 2
  unfold locationScore contribution B D X
  dsimp only
  rw [sub_sub_cancel, add_comm ((1 - p) ^ (r - 1)), rpow_sub_one hx.ne',
    rpow_sub hx 1 a, rpow_one, h2]
  field_simp
  ring

/-- Endpoint score after removal of its first-order pole. -/
def scaledLocation (a r p : ℝ) := gap a r p / a * locationScore a r p

private theorem J_eq (ha : 0 < a) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    J r (Y a r p) = gap a r p / a * locationScore a r p := by
  have hx := hp.1
  simp only [J, Y, W, ← normalized a r hp]
  field_simp

private theorem score_eq (k : Bool) (ha : 0 < a) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    pivotScore k a r p = U r (X a p) * log p + V k r (Y a r p) := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have he : p ^ (a - 1) * displacement a r p = -1 / D r (X a p) := by
    simp only [D, X, displacement, rpow_sub_one hx.ne', rpow_sub hx 1 a, rpow_one]
    field_simp
  have hl : leftScore a r p = -1 / D r (X a p) * log p + velocity a p * locationScore a r p := by
    rw [leftScore, ← he]
    ring
  have hd : 0 < D r (X a p) := by simp only [D, X]; positivity
  have hxa : (X a p).1 = a := rfl
  cases k
  · simp only [pivotScore_false, U, V, Y, Bool.false_eq_true, ↓reduceIte,
      hl, fast_velocity ha hp, ← normalized a r hp, hxa]
    field_simp
    ring
  simp only [pivotScore_true ha, U, V, Y, ↓reduceIte, W, gap_form ha,
    hl, fast_velocity ha hp, ← normalized a r hp, scaleScore, hxa]
  field_simp
  ring

private def dpX (a p : ℝ) : E := (0, p, p ^ (1 - a) * (1 - a))
private def dpY (a r p : ℝ) := (dpX a p, D r (X a p) - a * W a r p)
private def dpS (k : Bool) (a r p : ℝ) :=
  fderiv ℝ (U r) (X a p) (log p • dpX a p) + U r (X a p) +
    fderiv ℝ (V k r) (Y a r p) (dpY a r p)

private theorem p_deriv (k : Bool) (ha : 0 < a) (r : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (pivotScore k a r) (dpS k a r p / p) p := by
  have hx := hp.1
  have hX : HasDerivAt (X a) (p⁻¹ • dpX a p) p := by
    have i := hasDerivAt_id' p
    refine (HasDerivAt.prodMk (hasDerivAt_const p a)
      (HasDerivAt.prodMk i (i.rpow_const (p := 1 - a) (.inl hx.ne')))).congr_deriv ?_
    simp only [dpX, Prod.smul_mk, smul_eq_mul, mul_zero, inv_mul_cancel₀ hx.ne',
      rpow_sub_one hx.ne', Prod.mk.injEq, true_and]
    ring
  have hW : HasDerivAt (W a r) (p⁻¹ * (D r (X a p) - a * W a r p)) p := by
    have h := ((hasDerivAt_id' p).rpow_const (p := a) (.inl hx.ne')).const_mul a
    refine ((gap_deriv (r := r) ha hp).div h (by dsimp; positivity)).congr_deriv ?_
    simp only [D, X, W, jac, rpow_sub_one hx.ne', rpow_sub hx 1 a, rpow_one]
    field_simp
  have hY : HasDerivAt (Y a r) (p⁻¹ • dpY a r p) p := hX.prodMk hW
  obtain ⟨hU,hV,_⟩ := smooth k (x := X a p) ha hp.2 (rpow_nonneg hx.le _) r (W a r p)
  have h₁ := (hU.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt p hX
  have h₂ := (hV.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt p hY
  have he : pivotScore k a r =ᶠ[𝓝 p] fun u ↦ U r (X a u) * log u + V k r (Y a r u) := by
    filter_upwards [Ioo_mem_nhds hp.1 hp.2] with u hu
    exact score_eq k ha r hu
  apply HasDerivAt.congr_of_eventuallyEq _ he
  refine ((h₁.mul ((hasDerivAt_id' p).log hx.ne')).add h₂).congr_deriv ?_
  simp only [dpS, Function.comp_apply, map_smul, smul_eq_mul, Y]
  ring

private def daX (k : Bool) (a r p : ℝ) : E :=
  (1, p * pivotSpeed k a r p,
    p ^ (1 - a) * ((1 - a) * pivotSpeed k a r p - log p))

private def daW (k : Bool) (a r p : ℝ) :=
  W a r p * ((if k then -1/a else 0) - (a * pivotSpeed k a r p + log p))

private def daY (k : Bool) (a r p : ℝ) := (daX k a r p, daW k a r p)

private def daS (k : Bool) (a r p : ℝ) :=
  fderiv ℝ (U r) (X a p) (daX k a r p) * log p +
    U r (X a p) * pivotSpeed k a r p + fderiv ℝ (V k r) (Y a r p) (daY k a r p)

private def daJ (k : Bool) (a r p : ℝ) :=
  fderiv ℝ (J r) (Y a r p) (daY k a r p)

private theorem a_deriv (k : Bool) (ha : 0 < a) {r g t : ℝ} (ht : 0 < t) {v : ℝ → ℝ}
    (hp : v a ∈ Ioo (0 : ℝ) 1)
    (hv : HasDerivAt v (v a * pivotSpeed k a r (v a)) a)
    (hg : ∀ᶠ z in 𝓝 a, gap z r (v z) = (if k then 1 else z / t) * g) :
    HasDerivAt (fun z ↦ pivotScore k z r (v z)) (daS k a r (v a)) a ∧
    HasDerivAt (fun z ↦ J r (Y z r (v z))) (daJ k a r (v a)) a := by
  have hx := hp.1
  have i := hasDerivAt_id' a
  have hX : HasDerivAt (fun z ↦ X z (v z)) (daX k a r (v a)) a := by
    refine (HasDerivAt.prodMk i (HasDerivAt.prodMk hv (hv.rpow (i.const_sub 1) hx))).congr_deriv ?_
    simp only [daX, Prod.mk.injEq, true_and, rpow_sub_one hx.ne']
    field_simp
    ring
  have hW : HasDerivAt (fun z ↦ W z r (v z)) (daW k a r (v a)) a := by
    have h : HasDerivAt (fun z : ℝ ↦ (if k then 1 else z / t) * g)
        ((if k then 0 else 1 / t) * g) a := by
      cases k
      · exact (i.div_const t).mul_const g
      simpa using hasDerivAt_const a g
    have hd := i.mul (hv.rpow i hx)
    have hgap := h.congr_of_eventuallyEq (show (fun z ↦ gap z r (v z)) =ᶠ[𝓝 a] _ from hg)
    refine (hgap.div hd (by dsimp; positivity)).congr_deriv ?_
    cases k <;> simp only [daW, W, hg.self_of_nhds, Pi.mul_apply, rpow_sub_one hx.ne',
      Bool.false_eq_true, ↓reduceIte] <;> field_simp <;> ring
  have hY : HasDerivAt (fun z ↦ Y z r (v z)) (daY k a r (v a)) a := hX.prodMk hW
  obtain ⟨hU,hV,hJ⟩ := smooth k (x := X a (v a)) ha hp.2 (rpow_nonneg hx.le _) r (W a r (v a))
  have h₁ := (hU.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt a hX
  have h₂ := (hV.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt a hY
  have h₃ := (hJ.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt a hY
  refine ⟨?_, h₃⟩
  have he : (fun z ↦ pivotScore k z r (v z)) =ᶠ[𝓝 a]
      fun z ↦ U r (X z (v z)) * log (v z) + V k r (Y z r (v z)) := by
    filter_upwards [lt_mem_nhds ha, hv.continuousAt.eventually (Ioo_mem_nhds hp.1 hp.2)]
      with z hz hz'
    exact score_eq k hz r hz'
  apply HasDerivAt.congr_of_eventuallyEq _ he
  refine ((h₁.mul (hv.log hx.ne')).add h₂).congr_deriv ?_
  rw [mul_div_cancel_left₀ _ hx.ne']
  rfl

end Asymptotics.FKMLMixed.PivotLeft
