module

public import UnivariateML.Family.D6Triangular
public import UnivariateML.Generic.AE7Envelope

import Mathlib.Analysis.MeanInequalities
import Mathlib.Data.Fin.Rev
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

import Mathlib.Tactic.FunProp

/-!
# Triangular knot ties are null

On three or more ordered levels with fixed positive counts, two different knots
almost never have equal optimized heights, so the maximizer is almost everywhere
unique. `all_free_knot_comparison` joins this to the pointwise knot comparison and
the count rule for two levels.

## Deviations

The almost-everywhere result needs three levels. On two levels the knots tie
exactly when their counts are equal.
-/

@[expose] public section

open Set Filter Real MeasureTheory

namespace UnivariateML.MC2Triangular

open Triangular LocScaleTriangular

/-- With common physical endpoints, the two own-knot score equalities
for adjacent interior modes are incompatible. -/
theorem interior_knot_scores_incompatible {A B u v L R : ℝ}
    (hAu : A < u) (huv : u < v) (hvB : v < B)
    (hL : 0 < L) (hR : 0 < R)
    (hu : R/(B-u) = L/(u-A)) :
    R/(B-v) ≠ L/(v-A) := by
  have h₁ : R/(B-u) < R/(B-v) :=
    div_lt_div_of_pos_left hR (sub_pos.mpr hvB) (sub_lt_sub_left huv B)
  have h₂ : L/(v-A) < L/(u-A) :=
    div_lt_div_of_pos_left hL (sub_pos.mpr hAu) (sub_lt_sub_right huv A)
  intro hv
  linarith only [h₁,h₂,hu,hv]

/-- At the score equality between an extreme mode and its adjacent
interior mode, the likelihood ratio of interior to extreme is strictly
below one. The reflected case has the same ratio. -/
theorem extreme_knot_score_ratio_lt_one {a b d : ℝ} {I J : ℕ}
    (hI : 0 < I) (hJ : 0 < J) (hd : 0 < d) (hda : d < a) (hb : 0 < b)
    (hscore : (I : ℝ)/a = (J : ℝ)/b) :
    ((b+d)/(a+b))^(I+J) * (1-d/a)^I * (1+d/b)^J < 1 := by
  have ha : 0 < a := hd.trans hda
  let C : ℝ := (I : ℝ) + J
  have hIp : (0 : ℝ) < I := Nat.cast_pos.mpr hI
  have hJp : (0 : ℝ) < J := Nat.cast_pos.mpr hJ
  have hC : 0 < C := add_pos hIp hJp
  let x : ℝ := 1-d/a
  let y : ℝ := 1+d/b
  have hx : 0 < x := sub_pos.mpr ((div_lt_one ha).mpr hda)
  have hy : 0 < y := by dsimp [y]; positivity
  have hw : (I : ℝ)/C + (J : ℝ)/C = 1 := by rw [← add_div, div_self hC.ne']
  have hm : (I : ℝ)/C*x + (J : ℝ)/C*y = 1 := by
    have hzero : (J : ℝ)*(d/b) = I*(d/a) := by
      calc
        (J : ℝ)*(d/b) = d*((J : ℝ)/b) := by ring
        _ = d*((I : ℝ)/a) := by rw [hscore]
        _ = I*(d/a) := by ring
    have H : (I : ℝ)/C*x + (J : ℝ)/C*y =
        (I : ℝ)/C + (J : ℝ)/C + ((J : ℝ)*(d/b)-I*(d/a))/C := by
      dsimp [x,y]
      ring
    rw [H,hzero,sub_self,zero_div,add_zero,hw]
  have hAM := geom_mean_le_arith_mean2_weighted (div_nonneg hIp.le hC.le)
    (div_nonneg hJp.le hC.le) hx.le hy.le hw
  rw [hm] at hAM
  have hp := rpow_le_rpow (by positivity) hAM hC.le
  rw [one_rpow, mul_rpow (rpow_nonneg hx.le _) (rpow_nonneg hy.le _),
    ← rpow_mul hx.le, ← rpow_mul hy.le, div_mul_cancel₀ _ hC.ne',
    div_mul_cancel₀ _ hC.ne', rpow_natCast, rpow_natCast] at hp
  have hh : 0 < (b+d)/(a+b) := by positivity
  have hlt : ((b+d)/(a+b))^(I+J) < 1 :=
    pow_lt_one₀ hh.le ((div_lt_one (add_pos ha hb)).mpr (by linarith)) (by omega)
  rw [mul_assoc]
  exact (mul_le_of_le_one_right (pow_nonneg hh.le _) hp).trans_lt hlt

variable {r : ℕ}

def below (k : Fin r) : Finset (Fin r) := Finset.univ.filter (· < k)
def above (k : Fin r) : Finset (Fin r) := Finset.univ.filter (k < ·)

noncomputable def leftEnd (k : Fin r) (z : (ℝ × ℝ) × (Fin r → ℝ)) : ℝ :=
  if (below k).Nonempty then z.1.1 else z.2 k

noncomputable def rightEnd (k : Fin r) (z : (ℝ × ℝ) × (Fin r → ℝ)) : ℝ :=
  if (above k).Nonempty then z.1.2 else z.2 k

/-- At a fixed knot index, the parameter coordinates are the two physical
endpoints on occupied sides. An empty side has its endpoint at the knot. -/
def knotChart (k : Fin r) : Set ((ℝ × ℝ) × (Fin r → ℝ)) :=
  {z | leftEnd k z < rightEnd k z ∧
    (∀ j ∈ below k, leftEnd k z < z.2 j ∧ leftEnd k z < z.2 k) ∧
    (∀ j ∈ above k, z.2 j < rightEnd k z ∧ z.2 k < rightEnd k z)}

/-- The weighted knot objective on the positive-likelihood chart. -/
noncomputable def knotLogLik (k : Fin r) (w : Fin r → ℕ)
    (p : ℝ × ℝ) (x : Fin r → ℝ) : ℝ :=
  let A := leftEnd k (p,x)
  let B := rightEnd k (p,x)
  (∑ i, (w i : ℝ))*(log 2-log (B-A)) +
    (∑ j ∈ below k, (w j : ℝ)*(log (x j-A)-log (x k-A))) +
    ∑ j ∈ above k, (w j : ℝ)*(log (B-x j)-log (B-x k))

private theorem leftEnd_smooth (k : Fin r) :
    ContDiff ℝ 1 (leftEnd k) := by
  unfold leftEnd
  split <;> fun_prop

private theorem rightEnd_smooth (k : Fin r) :
    ContDiff ℝ 1 (rightEnd k) := by
  unfold rightEnd
  split <;> fun_prop

private theorem knotChart_open (k : Fin r) : IsOpen (knotChart k) := by
  let A := leftEnd k
  let B := rightEnd k
  have hA : Continuous A := (leftEnd_smooth k).continuous
  have hB : Continuous B := (rightEnd_smooth k).continuous
  have hc (i : Fin r) : Continuous (fun z : (ℝ × ℝ) × (Fin r → ℝ) ↦ z.2 i) :=
    (continuous_apply i).comp continuous_snd
  have hL (i : Fin r) : IsOpen {z | A z < z.2 i ∧ A z < z.2 k} :=
    (isOpen_lt hA (hc i)).inter (isOpen_lt hA (hc k))
  have hR (i : Fin r) : IsOpen {z | z.2 i < B z ∧ z.2 k < B z} :=
    (isOpen_lt (hc i) hB).inter (isOpen_lt (hc k) hB)
  have h := (isOpen_lt hA hB).inter ((isOpen_biInter_finset (s := below k) fun j _ ↦ hL j).inter
    (isOpen_biInter_finset (s := above k) fun j _ ↦ hR j))
  convert h using 1
  ext z
  simp [knotChart,A,B]

private theorem knotLogLik_smooth {k : Fin r} (w : Fin r → ℕ)
    {z : (ℝ × ℝ) × (Fin r → ℝ)} (hz : z ∈ knotChart k) :
    ContDiffAt ℝ 1 (fun z : (ℝ × ℝ) × (Fin r → ℝ) ↦ knotLogLik k w z.1 z.2) z := by
  have hA := (leftEnd_smooth k).contDiffAt (x := z)
  have hB := (rightEnd_smooth k).contDiffAt (x := z)
  have hX (j : Fin r) : ContDiffAt ℝ 1
      (fun z : (ℝ × ℝ) × (Fin r → ℝ) ↦ z.2 j) z := by fun_prop
  unfold knotLogLik
  apply ContDiffAt.add
  · apply ContDiffAt.add
    · exact contDiffAt_const.mul (contDiffAt_const.sub
        ((hB.sub hA).log (sub_pos.mpr hz.1).ne'))
    · apply ContDiffAt.sum
      intro i hi
      have H := hz.2.1 i hi
      exact contDiffAt_const.mul (((hX i).sub hA).log (sub_pos.mpr H.1).ne' |>.sub
        (((hX k).sub hA).log (sub_pos.mpr H.2).ne'))
  · apply ContDiffAt.sum
    intro i hi
    have H := hz.2.2 i hi
    exact contDiffAt_const.mul ((hB.sub (hX i)).log (sub_pos.mpr H.1).ne' |>.sub
      ((hB.sub (hX k)).log (sub_pos.mpr H.2).ne'))

/-- For a fixed count stratum, co-winning knot charts have identical
derivatives in the sampled levels almost everywhere. The definition of a
chart includes the moving endpoint at an extreme knot. -/
theorem knot_charts_ae_equal_gradients (w : Fin r → ℕ) :
    ∀ᵐ x : Fin r → ℝ, ∀ k l, ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x = knotLogLik l w q x →
      fderiv ℝ (knotLogLik k w p) x = fderiv ℝ (knotLogLik l w q) x := by
  have hC (k : Fin r) : ContinuousOn (fun z : (ℝ × ℝ) × (Fin r → ℝ) ↦
      knotLogLik k w z.1 z.2) (knotChart k) :=
    fun z hz ↦ (knotLogLik_smooth w hz).continuousAt.continuousWithinAt
  have hD (k : Fin r) : ContinuousOn (fun z : (ℝ × ℝ) × (Fin r → ℝ) ↦
      fderiv ℝ (knotLogLik k w z.1) z.2) (knotChart k) := by
    intro z hz
    let f (z : (ℝ × ℝ) × (Fin r → ℝ)) (y : Fin r → ℝ) := knotLogLik k w z.1 y
    have hProj : ContDiffAt ℝ 1
        (fun u : ((ℝ × ℝ) × (Fin r → ℝ)) × (Fin r → ℝ) ↦ (u.1.1,u.2))
        (z,z.2) := by fun_prop
    have hF : ContDiffAt ℝ 1 (Function.uncurry f) (z,z.2) := by
      have hS := knotLogLik_smooth w hz
      have hC := hS.comp (z,z.2) hProj
      exact hC.congr_of_eventuallyEq (Eventually.of_forall fun _ ↦ rfl)
    have H := hF.fderiv_succ (contDiffAt_snd (n := 0))
    exact H.continuousAt.continuousWithinAt
  have hgrad (k : Fin r) (p : ℝ × ℝ) (x : Fin r → ℝ) (hz : (p,x) ∈ knotChart k) :
      HasFDerivAt (knotLogLik k w p) (fderiv ℝ (knotLogLik k w p) x) x := by
    have H : ContDiffAt ℝ 1 (knotLogLik k w p) x :=
      (knotLogLik_smooth w hz).comp x (contDiffAt_const.prodMk contDiffAt_id)
    exact (H.differentiableAt one_ne_zero).hasFDerivAt
  apply ae_all_iff.mpr
  intro k
  apply ae_all_iff.mpr
  intro l
  exact AE7Envelope.ae_cross_derivative (knotChart_open k) (knotChart_open l)
    (hC k) (hC l) (hD k) (hD l) (hgrad k) (hgrad l) volume

private theorem off_knot_derivative {k j : Fin r} (w : Fin r → ℕ)
    {p : ℝ × ℝ} {x : Fin r → ℝ} (hx : (p,x) ∈ knotChart k) (hne : j ≠ k) :
    fderiv ℝ (knotLogLik k w p) x (Pi.single j 1) =
      if j < k then (w j : ℝ)/(x j-leftEnd k (p,x))
      else -(w j : ℝ)/(rightEnd k (p,x)-x j) := by
  classical
  let e : Fin r → ℝ := Pi.single j 1
  let y (t : ℝ) := x+t • e
  let A := leftEnd k (p,x)
  let B := rightEnd k (p,x)
  have hy : HasDerivAt y e 0 := by
    simpa [y] using (((hasDerivAt_id (0 : ℝ)).smul_const e).const_add x)
  have hy₀ : y 0 = x := by simp [y]
  have hC : ContDiffAt ℝ 1 (knotLogLik k w p) x :=
    (knotLogLik_smooth w hx).comp x (contDiffAt_const.prodMk contDiffAt_id)
  have H := (hC.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt_of_eq 0 hy hy₀.symm
  have hconst (t : ℝ) : y t k = x k := by
    simp [y,e,Pi.single_eq_of_ne hne.symm]
  have hA (t : ℝ) : leftEnd k (p,y t) = A := by simp [leftEnd,A,hconst]
  have hB (t : ℝ) : rightEnd k (p,y t) = B := by simp [rightEnd,B,hconst]
  have hc (i : Fin r) : HasDerivAt (fun t ↦ y t i) (e i) 0 := by
    simpa [y,smul_eq_mul] using (((hasDerivAt_id (0 : ℝ)).mul_const (e i)).const_add (x i))
  have hL (i : Fin r) (hi : i ∈ below k) :
      HasDerivAt (fun t ↦ (w i : ℝ)*(log (y t i-A)-log (x k-A)))
        ((w i : ℝ)*(e i/(x i-A))) 0 := by
    have h := (((hc i).sub_const A).log (by
      rw [hy₀]
      exact (sub_pos.mpr (hx.2.1 i hi).1).ne')).sub_const (log (x k-A))
    simpa only [hy₀] using h.const_mul (w i : ℝ)
  have hR (i : Fin r) (hi : i ∈ above k) :
      HasDerivAt (fun t ↦ (w i : ℝ)*(log (B-y t i)-log (B-x k)))
        ((w i : ℝ)*(-e i/(B-x i))) 0 := by
    have h := (((hc i).const_sub B).log (by
      rw [hy₀]
      exact (sub_pos.mpr (hx.2.2 i hi).1).ne')).sub_const (log (B-x k))
    simpa only [hy₀] using h.const_mul (w i : ℝ)
  have hDer := ((HasDerivAt.fun_sum (u := below k) hL).const_add
    ((∑ i, (w i : ℝ))*(log 2-log (B-A)))).add
    (HasDerivAt.fun_sum (u := above k) hR)
  have hE : (fun t ↦ knotLogLik k w p (y t)) =
      (fun t ↦ (∑ i, (w i : ℝ))*(log 2-log (B-A)) +
        (∑ i ∈ below k, (w i : ℝ)*(log (y t i-A)-log (x k-A))) +
        (∑ i ∈ above k, (w i : ℝ)*(log (B-y t i)-log (B-x k)))) := by
    funext t
    simp only [knotLogLik,hA t,hB t,hconst t]
  have heq : fderiv ℝ (knotLogLik k w p) x e =
      (∑ i ∈ below k, (w i : ℝ)*(e i/(x i-A))) +
        ∑ i ∈ above k, (w i : ℝ)*(-e i/(B-x i)) :=
    H.unique (hDer.congr_of_eventuallyEq (Filter.Eventually.of_forall (congrFun hE)))
  change fderiv ℝ (knotLogLik k w p) x e = _
  rw [heq]
  by_cases h : j < k
  · have hmem : j ∈ below k := by simp [below,h]
    rw [if_pos h, Finset.sum_eq_single_of_mem j hmem (fun i hi hne' ↦ by
      simp [e,Pi.single_eq_of_ne hne'])]
    have hz : (∑ i ∈ above k, (w i : ℝ)*(-e i/(B-x i))) = 0 := by
      apply Finset.sum_eq_zero
      intro i hi
      have hi' : k < i := (Finset.mem_filter.mp hi).2
      have H : i ≠ j := ne_of_gt (h.trans hi')
      simp [e,Pi.single_eq_of_ne H]
    rw [hz]
    simp [e,A,div_eq_mul_inv]
  · have hj : k < j := (lt_of_le_of_ne (le_of_not_gt h) hne.symm)
    have hmem : j ∈ above k := by simp [above,hj]
    rw [if_neg h, Finset.sum_eq_single_of_mem j hmem (fun i hi hne' ↦ by
      simp [e,Pi.single_eq_of_ne hne'])]
    have hz : (∑ i ∈ below k, (w i : ℝ)*(e i/(x i-A))) = 0 := by
      apply Finset.sum_eq_zero
      intro i hi
      have hi' : i < k := (Finset.mem_filter.mp hi).2
      have H : i ≠ j := ne_of_lt (hi'.trans hj)
      simp [e,Pi.single_eq_of_ne H]
    rw [hz]
    simp [e,B,div_eq_mul_inv,neg_mul]

private theorem own_interior_knot_derivative {k : Fin r} (w : Fin r → ℕ)
    {p : ℝ × ℝ} {x : Fin r → ℝ} (hx : (p,x) ∈ knotChart k)
    (hl : (below k).Nonempty) (hr : (above k).Nonempty) :
    fderiv ℝ (knotLogLik k w p) x (Pi.single k 1) =
      -(∑ j ∈ below k, (w j : ℝ))/(x k-p.1) +
        (∑ j ∈ above k, (w j : ℝ))/(p.2-x k) := by
  classical
  let e : Fin r → ℝ := Pi.single k 1
  let y (t : ℝ) := x+t • e
  have hy : HasDerivAt y e 0 := by
    simpa [y] using (((hasDerivAt_id (0 : ℝ)).smul_const e).const_add x)
  have hy₀ : y 0 = x := by simp [y]
  have hC : ContDiffAt ℝ 1 (knotLogLik k w p) x :=
    (knotLogLik_smooth w hx).comp x (contDiffAt_const.prodMk contDiffAt_id)
  have H := (hC.differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt_of_eq 0 hy hy₀.symm
  have hk (t : ℝ) : y t k = x k+t := by simp [y,e]
  have hj (j : Fin r) (hne : j ≠ k) (t : ℝ) : y t j = x j := by
    simp [y,e,Pi.single_eq_of_ne hne]
  have hL (i : Fin r) (hi : i ∈ below k) :
      HasDerivAt (fun t ↦ (w i : ℝ)*(log (x i-p.1)-log (x k+t-p.1)))
        ((w i : ℝ)*(-(1/(x k-p.1)))) 0 := by
    have hkpos : p.1 < x k := by simpa [leftEnd,hl] using (hx.2.1 i hi).2
    have h := (((hasDerivAt_id (0 : ℝ)).const_add (x k)).sub_const p.1).log
      (by simpa using (sub_pos.mpr hkpos).ne')
    simpa using (h.const_sub (log (x i-p.1))).const_mul (w i : ℝ)
  have hR (i : Fin r) (hi : i ∈ above k) :
      HasDerivAt (fun t ↦ (w i : ℝ)*(log (p.2-x i)-log (p.2-(x k+t))))
        ((w i : ℝ)*(1/(p.2-x k))) 0 := by
    have hkpos : x k < p.2 := by simpa [rightEnd,hr] using (hx.2.2 i hi).2
    have h := (((hasDerivAt_id (0 : ℝ)).const_add (x k)).const_sub p.2).log
      (by simpa using (sub_pos.mpr hkpos).ne')
    simpa [neg_div] using (h.const_sub (log (p.2-x i))).const_mul (w i : ℝ)
  have hDer := ((HasDerivAt.fun_sum (u := below k) hL).const_add
    ((∑ i, (w i : ℝ))*(log 2-log (p.2-p.1)))).add
    (HasDerivAt.fun_sum (u := above k) hR)
  have hE : (fun t ↦ knotLogLik k w p (y t)) =
      (fun t ↦ (∑ i, (w i : ℝ))*(log 2-log (p.2-p.1)) +
        (∑ i ∈ below k, (w i : ℝ)*(log (x i-p.1)-log (x k+t-p.1))) +
        ∑ i ∈ above k, (w i : ℝ)*(log (p.2-x i)-log (p.2-(x k+t)))) := by
    funext t
    simp only [knotLogLik,leftEnd,rightEnd,if_pos hl,if_pos hr,hk]
    congr 1
    · congr 1
      apply Finset.sum_congr rfl
      intro j hmem
      rw [hj j (ne_of_lt (Finset.mem_filter.mp hmem).2)]
    · apply Finset.sum_congr rfl
      intro j hmem
      rw [hj j (ne_of_gt (Finset.mem_filter.mp hmem).2)]
  have heq := H.unique (hDer.congr_of_eventuallyEq (Filter.Eventually.of_forall (congrFun hE)))
  change fderiv ℝ (knotLogLik k w p) x e = _
  rw [heq, ← Finset.sum_mul, ← Finset.sum_mul]
  ring

/-- Almost everywhere on a fixed positive-count chart, a pair of
co-winning knot indices has no distinct index strictly between them. -/
theorem ae_no_separated_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin r → ℝ, ∀ k l, ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x = knotLogLik l w q x →
      ¬ ∃ j, k < j ∧ j < l := by
  filter_upwards [knot_charts_ae_equal_gradients w] with x h k l p q hp hq he
  rintro ⟨j,hkj,hjl⟩
  have hE := congrArg (fun d : (Fin r → ℝ) →L[ℝ] ℝ ↦ d (Pi.single j 1))
    (h k l p q hp hq he)
  rw [off_knot_derivative w hp.1 hkj.ne', off_knot_derivative w hq.1 hjl.ne,
    if_neg hkj.not_gt, if_pos hjl] at hE
  have hj₁ : j ∈ above k := by simp [above,hkj]
  have hj₂ : j ∈ below l := by simp [below,hjl]
  have ha := div_pos (Nat.cast_pos.mpr (hw j)) (sub_pos.mpr (hq.1.2.1 j hj₂).1)
  have hb := div_neg_of_neg_of_pos (neg_neg_of_pos (Nat.cast_pos.mpr (hw j)))
    (sub_pos.mpr (hp.1.2.2 j hj₁).1)
  exact ha.not_gt (hE ▸ hb)

/-- On a strictly ordered count stratum, two interior knots cannot tie
at their optimized heights outside a Lebesgue-null set. -/
theorem ae_no_interior_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → ∀ k l, k < l →
      (below k).Nonempty → (above l).Nonempty → ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x ≠ knotLogLik l w q x := by
  classical
  filter_upwards [knot_charts_ae_equal_gradients w, ae_no_separated_knot_ties w hw]
    with x hgrad hsep hx k l hkl hb ha p q hp hq he
  have hi := hsep k l p q hp hq he
  have hl (j : Fin r) : j < l ↔ j = k ∨ j < k := by
    constructor
    · intro hj
      rcases lt_trichotomy j k with H | H | H
      · exact Or.inr H
      · exact Or.inl H
      · exact (hi ⟨j,H,hj⟩).elim
    · rintro (rfl | H)
      · exact hkl
      · exact H.trans hkl
  have hr (j : Fin r) : k < j ↔ j = l ∨ l < j := by
    constructor
    · intro hj
      rcases lt_trichotomy j l with H | H | H
      · exact (hi ⟨j,hj,H⟩).elim
      · exact Or.inl H
      · exact Or.inr H
    · rintro (rfl | H)
      · exact hkl
      · exact hkl.trans H
  have hbl : below l = insert k (below k) := by
    ext j
    simp only [below, Finset.mem_insert, Finset.mem_filter, Finset.mem_univ, true_and]
    exact hl j
  have hak : above k = insert l (above l) := by
    ext j
    simp only [above, Finset.mem_insert, Finset.mem_filter, Finset.mem_univ, true_and]
    exact hr j
  have hb' : (below l).Nonempty := by rw [hbl]; exact Finset.insert_nonempty _ _
  have ha' : (above k).Nonempty := by rw [hak]; exact Finset.insert_nonempty _ _
  obtain ⟨i,hik⟩ := hb
  obtain ⟨j,hjl⟩ := ha
  have hik' : i < k := (Finset.mem_filter.mp hik).2
  have hjl' : l < j := (Finset.mem_filter.mp hjl).2
  have hil : i < l := hik'.trans hkl
  have hkj : k < j := hkl.trans hjl'
  have he₁ (a : Fin r) := congrArg (fun d : (Fin r → ℝ) →L[ℝ] ℝ ↦ d (Pi.single a 1))
    (hgrad k l p q hp hq he)
  have hA : p.1 = q.1 := by
    have H := he₁ i
    rw [off_knot_derivative w hp.1 hik'.ne, off_knot_derivative w hq.1 hil.ne,
      if_pos hik', if_pos hil] at H
    simp only [leftEnd, if_pos (show (below k).Nonempty from ⟨i,hik⟩), if_pos hb'] at H
    have hp' : p.1 < x i := by simpa [leftEnd,show (below k).Nonempty from ⟨i,hik⟩]
      using (hp.1.2.1 i hik).1
    have hq' : q.1 < x i := by simpa [leftEnd,hb'] using
      (hq.1.2.1 i (by simp [below,hil])).1
    have hpos : 0 < (w i : ℝ) := Nat.cast_pos.mpr (hw i)
    field_simp [(sub_pos.mpr hp').ne',(sub_pos.mpr hq').ne'] at H
    linarith only [H]
  have hB : p.2 = q.2 := by
    have H := he₁ j
    rw [off_knot_derivative w hp.1 hkj.ne', off_knot_derivative w hq.1 hjl'.ne',
      if_neg hkj.not_gt, if_neg hjl'.not_gt] at H
    simp only [rightEnd, if_pos ha', if_pos (show (above l).Nonempty from ⟨j,hjl⟩)] at H
    have hp' : x j < p.2 := by simpa [rightEnd,ha'] using
      (hp.1.2.2 j (by simp [above,hkj])).1
    have hq' : x j < q.2 := by simpa [rightEnd,show (above l).Nonempty from ⟨j,hjl⟩]
      using (hq.1.2.2 j hjl).1
    have hpos : 0 < (w j : ℝ) := Nat.cast_pos.mpr (hw j)
    field_simp [(sub_pos.mpr hp').ne',(sub_pos.mpr hq').ne'] at H
    linarith only [H]
  have hAu : p.1 < x k := by
    simpa [leftEnd,show (below k).Nonempty from ⟨i,hik⟩] using (hp.1.2.1 i hik).2
  have hvB : x l < p.2 := by
    rw [hB]
    simpa [rightEnd,show (above l).Nonempty from ⟨j,hjl⟩] using (hq.1.2.2 j hjl).2
  let L := (w k : ℝ) + ∑ j ∈ below k, (w j : ℝ)
  let R := (w l : ℝ) + ∑ j ∈ above l, (w j : ℝ)
  have hL : 0 < L := add_pos_of_pos_of_nonneg (Nat.cast_pos.mpr (hw k))
    (Finset.sum_nonneg fun j _ ↦ Nat.cast_nonneg _)
  have hR : 0 < R := add_pos_of_pos_of_nonneg (Nat.cast_pos.mpr (hw l))
    (Finset.sum_nonneg fun j _ ↦ Nat.cast_nonneg _)
  have hsumL : (∑ j ∈ below l, (w j : ℝ)) = L := by
    rw [hbl, Finset.sum_insert (by simp [below])]
  have hsumR : (∑ j ∈ above k, (w j : ℝ)) = R := by
    rw [hak, Finset.sum_insert (by simp [above])]
  have h₁ := he₁ k
  rw [own_interior_knot_derivative w hp.1 ⟨i,hik⟩ ha',
    off_knot_derivative w hq.1 hkl.ne, if_pos hkl, hsumR] at h₁
  simp only [leftEnd, if_pos hb', ← hA] at h₁
  have h₂ := he₁ l
  rw [off_knot_derivative w hp.1 hkl.ne', if_neg hkl.not_gt,
    own_interior_knot_derivative w hq.1 hb' ⟨j,hjl⟩, hsumL] at h₂
  simp only [rightEnd, if_pos ha', ← hA, ← hB] at h₂
  apply interior_knot_scores_incompatible hAu (hx hkl) hvB hL hR
  · change R/(p.2-x k) = ((w k : ℝ)+∑ j ∈ below k, (w j : ℝ))/(x k-p.1)
    dsimp [R] at h₁ ⊢
    simp only [add_div, neg_div] at h₁ ⊢
    linarith only [h₁]
  · unfold R
    rw [add_div]
    simp only [neg_div] at h₂
    linarith only [h₂]

private theorem extreme_log_gap {a b d : ℝ} {I J : ℕ}
    (hI : 0 < I) (hJ : 0 < J) (hd : 0 < d) (hda : d < a) (hb : 0 < b)
    (hs : (I : ℝ)/a = (J : ℝ)/b) :
    ((I : ℝ)+J)*(log (b+d)-log (a+b)) +
      I*(log (a-d)-log a) + J*(log (b+d)-log b) < 0 := by
  have ha := hd.trans hda
  have hbd := add_pos hb hd
  have hab := add_pos ha hb
  have had := sub_pos.mpr hda
  have H := extreme_knot_score_ratio_lt_one hI hJ hd hda hb hs
  rw [show 1-d/a = (a-d)/a by field_simp, show 1+d/b = (b+d)/b by field_simp] at H
  have hp : 0 < ((b+d)/(a+b))^(I+J) * ((a-d)/a)^I * ((b+d)/b)^J := by positivity
  have H' := log_neg hp H
  rw [log_mul (by positivity) (by positivity), log_mul (by positivity) (by positivity),
    log_pow, log_pow, log_pow, log_div hbd.ne' hab.ne', log_div had.ne' ha.ne',
    log_div hbd.ne' hb.ne', Nat.cast_add] at H'
  exact H'

private theorem minimum_tie_impossible {k l : Fin r} {x : Fin r → ℝ}
    (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) (hx : StrictMono x)
    {p q : ℝ × ℝ} (hp : (p,x) ∈ knotChart k) (hq : (q,x) ∈ knotChart l)
    (hkl : k < l) (hb : below k = ∅) (ha : (above l).Nonempty)
    (hi : ¬ ∃ j, k < j ∧ j < l)
    (hgrad : fderiv ℝ (knotLogLik k w p) x = fderiv ℝ (knotLogLik l w q) x) :
    knotLogLik k w p x ≠ knotLogLik l w q x := by
  classical
  have hbl : below l = {k} := by
    ext j
    simp only [below,Finset.mem_filter,Finset.mem_singleton,Finset.mem_univ,true_and]
    constructor
    · intro hj
      rcases lt_trichotomy j k with H | H | H
      · have hmem : j ∈ below k := by simp [below,H]
        simpa [hb] using hmem
      · exact H
      · exact (hi ⟨j,H,hj⟩).elim
    · rintro rfl
      exact hkl
  have hak : above k = insert l (above l) := by
    ext j
    simp only [above,Finset.mem_filter,Finset.mem_insert,Finset.mem_univ,true_and]
    constructor
    · intro hj
      rcases lt_trichotomy j l with H | H | H
      · exact (hi ⟨j,hj,H⟩).elim
      · exact Or.inl H
      · exact Or.inr H
    · rintro (rfl | H)
      · exact hkl
      · exact hkl.trans H
  have hbl' : (below l).Nonempty := by simp [hbl]
  have hak' : (above k).Nonempty := by simp [hak]
  have hbk' : ¬ (below k).Nonempty := by simp [hb]
  obtain ⟨j,hjl⟩ := ha
  have hjl' : l < j := (Finset.mem_filter.mp hjl).2
  have hkj := hkl.trans hjl'
  have hjk : j ∈ above k := by simp [above,hkj]
  have hlk : l ∈ above k := by simp [above,hkl]
  have hkl' : k ∈ below l := by simp [hbl]
  have hxp : x j < p.2 := by simpa [rightEnd,hak'] using (hp.2.2 j hjk).1
  have hxq : x j < q.2 := by
    simpa [rightEnd,show (above l).Nonempty from ⟨j,hjl⟩] using (hq.2.2 j hjl).1
  have he₁ (a : Fin r) := congrArg (fun d : (Fin r → ℝ) →L[ℝ] ℝ ↦ d (Pi.single a 1)) hgrad
  have hB : p.2 = q.2 := by
    have H := he₁ j
    rw [off_knot_derivative w hp hkj.ne',off_knot_derivative w hq hjl'.ne',
      if_neg hkj.not_gt,if_neg hjl'.not_gt] at H
    simp only [rightEnd,if_pos hak',if_pos (show (above l).Nonempty from ⟨j,hjl⟩)] at H
    have hpos : 0 < (w j : ℝ) := Nat.cast_pos.mpr (hw j)
    field_simp [(sub_pos.mpr hxp).ne',(sub_pos.mpr hxq).ne'] at H
    linarith only [H]
  let a := x l-q.1
  let b := q.2-x l
  let d := x l-x k
  let I := w k
  let J := w l + ∑ i ∈ above l, w i
  have hI : 0 < I := hw k
  have hJ : 0 < J := (hw l).trans_le (Nat.le_add_right _ _)
  have hd : 0 < d := sub_pos.mpr (hx hkl)
  have hA : q.1 < x k := by simpa [leftEnd,hbl'] using (hq.2.1 k hkl').1
  have hda : d < a := by dsimp [d,a]; linarith
  have hb' : 0 < b := sub_pos.mpr (by
    simpa [rightEnd,show (above l).Nonempty from ⟨j,hjl⟩] using (hq.2.2 j hjl).2)
  have hs : (I : ℝ)/a = (J : ℝ)/b := by
    have H := he₁ l
    rw [off_knot_derivative w hp hkl.ne',if_neg hkl.not_gt,
      own_interior_knot_derivative w hq hbl' ⟨j,hjl⟩] at H
    simp only [rightEnd,if_pos hak',hB,hbl,Finset.sum_singleton] at H
    dsimp [I,J,a,b]
    push_cast
    simp only [div_eq_mul_inv, add_mul, neg_mul] at H ⊢
    linarith only [H]
  have hall : (Finset.univ : Finset (Fin r)) = insert k (above k) := by
    ext i
    simp only [Finset.mem_univ,Finset.mem_insert,above,Finset.mem_filter,true_and,true_iff]
    rcases lt_trichotomy i k with H | H | H
    · have hmem : i ∈ below k := by simp [below,H]
      simpa [hb] using hmem
    · exact Or.inl H
    · exact Or.inr H
  have hsum : (∑ i, (w i : ℝ)) = (I : ℝ)+J := by
    rw [hall, Finset.sum_insert (by simp [above]), hak, Finset.sum_insert (by simp [above])]
    push_cast [I,J]
    rfl
  have hE : knotLogLik l w q x-knotLogLik k w p x =
      ((I : ℝ)+J)*(log (b+d)-log (a+b)) +
        I*(log (a-d)-log a) + J*(log (b+d)-log b) := by
    have hab : a+b = q.2-q.1 := by dsimp [a,b]; ring
    have hbd : b+d = q.2-x k := by dsimp [b,d]; ring
    have had : a-d = x k-q.1 := by dsimp [a,d]; ring
    simp only [knotLogLik,leftEnd,rightEnd,if_neg hbk',if_pos hbl',if_pos hak',
      if_pos (show (above l).Nonempty from ⟨j,hjl⟩),hb,Finset.sum_empty,hbl,Finset.sum_singleton,
      hsum,hB,hab,hbd,had,hak]
    rw [Finset.sum_insert (by simp [above] : l ∉ above l)]
    simp only [if_pos (Finset.insert_nonempty l (above l))]
    dsimp [I,J,a,b]
    push_cast
    simp only [mul_sub,Finset.sum_sub_distrib,← Finset.sum_mul]
    ring
  intro H
  have Hg := extreme_log_gap hI hJ hd hda hb' hs
  rw [← hE, H, sub_self] at Hg
  exact (lt_irrefl _ Hg)

private noncomputable def reflectLevels : (Fin r → ℝ) →L[ℝ] (Fin r → ℝ) :=
  ContinuousLinearMap.pi fun i ↦ -ContinuousLinearMap.proj i.rev

private theorem reflect_apply (x : Fin r → ℝ) (i : Fin r) :
    reflectLevels x i = -x i.rev := rfl

private theorem reflect_involution (x : Fin r → ℝ) : reflectLevels (reflectLevels x) = x := by
  funext i
  simp [reflect_apply]

private def reflectEnds (p : ℝ × ℝ) : ℝ × ℝ := (-p.2,-p.1)

private theorem below_rev {k j : Fin r} : j ∈ below k.rev ↔ j.rev ∈ above k := by
  simp [below,above,Fin.lt_rev_iff]

private theorem above_rev {k j : Fin r} : j ∈ above k.rev ↔ j.rev ∈ below k := by
  simp [below,above,Fin.rev_lt_iff]

private theorem reflect_left_right (k : Fin r) (p : ℝ × ℝ) (x : Fin r → ℝ) :
    leftEnd k.rev (reflectEnds p,reflectLevels x) = -rightEnd k (p,x) ∧
    rightEnd k.rev (reflectEnds p,reflectLevels x) = -leftEnd k (p,x) := by
  have hL : (below k.rev).Nonempty ↔ (above k).Nonempty := by
    constructor
    · rintro ⟨j,hj⟩
      exact ⟨j.rev,below_rev.mp hj⟩
    · rintro ⟨j,hj⟩
      exact ⟨j.rev,below_rev.mpr (by simpa using hj)⟩
  have hR : (above k.rev).Nonempty ↔ (below k).Nonempty := by
    constructor
    · rintro ⟨j,hj⟩
      exact ⟨j.rev,above_rev.mp hj⟩
    · rintro ⟨j,hj⟩
      exact ⟨j.rev,above_rev.mpr (by simpa using hj)⟩
  constructor
  · by_cases H : (above k).Nonempty <;> simp [leftEnd,rightEnd,hL,H,reflectEnds,reflect_apply]
  · by_cases H : (below k).Nonempty <;> simp [leftEnd,rightEnd,hR,H,reflectEnds,reflect_apply]

private theorem reflect_chart {k : Fin r} {p : ℝ × ℝ} {x : Fin r → ℝ}
    (hp : (p,x) ∈ knotChart k) :
    (reflectEnds p,reflectLevels x) ∈ knotChart k.rev := by
  obtain ⟨hA,hB⟩ := reflect_left_right k p x
  refine ⟨by rw [hA,hB]; exact neg_lt_neg hp.1, ?_, ?_⟩
  · intro j hj
    change leftEnd k.rev (reflectEnds p,reflectLevels x) < reflectLevels x j ∧
      leftEnd k.rev (reflectEnds p,reflectLevels x) < reflectLevels x k.rev
    rw [hA,reflect_apply,reflect_apply,Fin.rev_rev]
    exact ⟨neg_lt_neg (hp.2.2 _ (below_rev.mp hj)).1,
      neg_lt_neg (hp.2.2 _ (below_rev.mp hj)).2⟩
  · intro j hj
    change reflectLevels x j < rightEnd k.rev (reflectEnds p,reflectLevels x) ∧
      reflectLevels x k.rev < rightEnd k.rev (reflectEnds p,reflectLevels x)
    rw [hB,reflect_apply,reflect_apply,Fin.rev_rev]
    exact ⟨neg_lt_neg (hp.2.1 _ (above_rev.mp hj)).1,
      neg_lt_neg (hp.2.1 _ (above_rev.mp hj)).2⟩

private theorem reflect_logLik (w : Fin r → ℕ) (k : Fin r) (p : ℝ × ℝ) (x : Fin r → ℝ) :
    knotLogLik k.rev (fun j ↦ w j.rev) (reflectEnds p) (reflectLevels x) =
      knotLogLik k w p x := by
  classical
  obtain ⟨hA,hB⟩ := reflect_left_right k p x
  let A := leftEnd k (p,x)
  let B := rightEnd k (p,x)
  have hL (f : Fin r → ℝ) : (∑ j ∈ below k.rev, f j.rev) = ∑ j ∈ above k, f j := by
    apply Finset.sum_nbij' Fin.rev Fin.rev
    · exact fun _ h ↦ below_rev.mp h
    · exact fun j h ↦ below_rev.mpr (by simpa using h)
    · exact fun _ _ ↦ Fin.rev_rev _
    · exact fun _ _ ↦ Fin.rev_rev _
    · exact fun _ _ ↦ rfl
  have hR (f : Fin r → ℝ) : (∑ j ∈ above k.rev, f j.rev) = ∑ j ∈ below k, f j := by
    apply Finset.sum_nbij' Fin.rev Fin.rev
    · exact fun _ h ↦ above_rev.mp h
    · exact fun j h ↦ above_rev.mpr (by simpa using h)
    · exact fun _ _ ↦ Fin.rev_rev _
    · exact fun _ _ ↦ Fin.rev_rev _
    · exact fun _ _ ↦ rfl
  have hW : (∑ i : Fin r, (w i.rev : ℝ)) = ∑ i, (w i : ℝ) :=
    Equiv.sum_comp Fin.revPerm (fun i ↦ (w i : ℝ))
  simp only [knotLogLik,hA,hB,reflect_apply,Fin.rev_rev,neg_sub_neg,hW]
  rw [hL (fun j ↦ (w j : ℝ)*(log (B-x j)-log (B-x k))),
    hR (fun j ↦ (w j : ℝ)*(log (x j-A)-log (x k-A)))]
  ring

private theorem reflect_fderiv (w : Fin r → ℕ) {k : Fin r} {p : ℝ × ℝ}
    {x : Fin r → ℝ} (hx : (p,x) ∈ knotChart k) :
    fderiv ℝ (knotLogLik k.rev (fun j ↦ w j.rev) (reflectEnds p)) (reflectLevels x) =
      (fderiv ℝ (knotLogLik k w p) x).comp reflectLevels := by
  let g := knotLogLik k.rev (fun j ↦ w j.rev) (reflectEnds p)
  have hC : ContDiffAt ℝ 1 (knotLogLik k w p) x :=
    (knotLogLik_smooth w hx).comp x (contDiffAt_const.prodMk contDiffAt_id)
  have hEq : g = (knotLogLik k w p) ∘ reflectLevels := by
    funext y
    have H := reflect_logLik w k p (reflectLevels y)
    rwa [reflect_involution] at H
  change fderiv ℝ g (reflectLevels x) = _
  rw [hEq]
  have hD : HasFDerivAt (knotLogLik k w p) (fderiv ℝ (knotLogLik k w p) x)
      (reflectLevels (reflectLevels x)) := by
    rw [reflect_involution]
    exact (hC.differentiableAt one_ne_zero).hasFDerivAt
  exact (hD.comp (reflectLevels x) reflectLevels.hasFDerivAt).fderiv

/-- On at least three strictly ordered levels with positive fixed counts,
distinct optimized knot charts have unequal heights almost everywhere. -/
theorem ae_no_knot_ties (w : Fin r → ℕ) (hw : ∀ j, 0 < w j) (hr : 3 ≤ r) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x → ∀ k l, k < l → ∀ p q,
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x p →
      UniqueAE.Winner (knotChart l) (knotLogLik l w) x q →
      knotLogLik k w p x ≠ knotLogLik l w q x := by
  filter_upwards [knot_charts_ae_equal_gradients w,ae_no_separated_knot_ties w hw,
    ae_no_interior_knot_ties w hw] with x hgrad hsep hinter hx k l hkl p q hp hq he
  have hi := hsep k l p q hp hq he
  have hg := hgrad k l p q hp hq he
  by_cases hb : (below k).Nonempty
  · by_cases ha : (above l).Nonempty
    · exact hinter hx k l hkl hb ha p q hp hq he
    · have hbl : below l.rev = ∅ := by
        apply Finset.eq_empty_iff_forall_notMem.mpr
        exact fun j hj ↦ ha ⟨j.rev,below_rev.mp hj⟩
      have hak : (above k.rev).Nonempty := by
        obtain ⟨j,hj⟩ := hb
        exact ⟨j.rev,above_rev.mpr (by simpa using hj)⟩
      have hs : StrictMono (reflectLevels x) := by
        intro i j hij
        simp only [reflect_apply, neg_lt_neg_iff]
        exact hx (Fin.rev_lt_rev.mpr hij)
      have hi' : ¬ ∃ j, l.rev < j ∧ j < k.rev := by
        rintro ⟨j,hj₁,hj₂⟩
        exact hi ⟨j.rev,Fin.lt_rev_iff.mp hj₂,Fin.rev_lt_iff.mp hj₁⟩
      apply minimum_tie_impossible (fun j ↦ w j.rev) (fun j ↦ hw j.rev)
        hs (reflect_chart hq.1) (reflect_chart hp.1) (Fin.rev_lt_rev.mpr hkl) hbl hak hi'
      · rw [reflect_fderiv w hq.1, reflect_fderiv w hp.1, hg]
      · rw [reflect_logLik,reflect_logLik,he]
  · by_cases ha : (above l).Nonempty
    · exact minimum_tie_impossible w hw hx hp.1 hq.1 hkl
        (Finset.not_nonempty_iff_eq_empty.mp hb) ha hi hg he
    · let j : Fin r := ⟨1, by omega⟩
      have hk' : k.val = 0 := by
        by_contra H
        let z : Fin r := ⟨0, by omega⟩
        have hj : z < k := by
          change 0 < k.val
          omega
        exact hb ⟨z,by simp [below,hj]⟩
      have hl' : l.val + 1 = r := by
        have hlt := l.isLt
        by_contra H
        have hz : l.val + 1 < r := by omega
        let z : Fin r := ⟨l.val+1,hz⟩
        have hlz : l < z := Nat.lt_succ_self _
        exact ha ⟨z,by simp [above,hlz]⟩
      exact hi ⟨j,by change k.val < 1; omega,by change 1 < l.val; omega⟩

private theorem chart_joint_domain {n : ℕ} (g : Fin n → Fin r) {k : Fin r}
    {x : Fin r → ℝ} (hx : StrictMono x) {p : ℝ × ℝ}
    (hp : (p,x) ∈ knotChart k) :
    (leftEnd k (p,x),rightEnd k (p,x),x k) ∈ jointDomain (x ∘ g) := by
  have hA : leftEnd k (p,x) ≤ x k := by
    by_cases h : (below k).Nonempty
    · obtain ⟨i,hi⟩ := h
      exact (hp.2.1 i hi).2.le
    · simp [leftEnd,h]
  have hB : x k ≤ rightEnd k (p,x) := by
    by_cases h : (above k).Nonempty
    · obtain ⟨i,hi⟩ := h
      exact (hp.2.2 i hi).2.le
    · simp [rightEnd,h]
  refine ⟨hp.1,⟨hA,hB⟩,fun i ↦ ?_⟩
  rcases lt_trichotomy (g i) k with h | h | h
  · exact ⟨(hp.2.1 (g i) (by simp [below,h])).1.le,(hx h).le.trans hB⟩
  · exact ⟨h ▸ hA,h ▸ hB⟩
  · exact ⟨hA.trans (hx h).le,(hp.2.2 (g i) (by simp [above,h])).1.le⟩

private theorem chart_log_eq {n : ℕ} (g : Fin n → Fin r) {w : Fin r → ℕ}
    (hw : ∀ i, w i = (Finset.univ.filter (fun j ↦ g j = i)).card)
    {x : Fin r → ℝ} (hx : StrictMono x) {k : Fin r} {p : ℝ × ℝ}
    (hp : (p,x) ∈ knotChart k) :
    jointLikelihood (x ∘ g) (leftEnd k (p,x),rightEnd k (p,x),x k) =
      exp (knotLogLik k w p x) := by
  classical
  let A := leftEnd k (p,x)
  let B := rightEnd k (p,x)
  let f (j : Fin r) := factor A B (x k) (x j)
  have hb : 0 < B-A := sub_pos.mpr hp.1
  have hF (j : Fin r) : 0 < f j := by
    rcases lt_trichotomy j k with h | rfl | h
    · have H := hp.2.1 j (by simp [below,h])
      simpa [f,factor,hx h] using div_pos (sub_pos.mpr H.1) (sub_pos.mpr H.2)
    · simp [f,factor]
    · have H := hp.2.2 j (by simp [above,h])
      simpa [f,factor,(hx h).not_gt,hx h] using
        div_pos (sub_pos.mpr H.1) (sub_pos.mpr H.2)
  have hg (u : Fin r → ℝ) : (∑ j, u (g j)) = ∑ i, (w i : ℝ)*u i := by
    rw [← Finset.sum_fiberwise' Finset.univ g u]
    apply Finset.sum_congr rfl
    intro i hi
    simp [hw i,nsmul_eq_mul]
  have hW : (∑ j, (w j : ℝ)) = n := by
    simpa using (hg (fun _ ↦ 1)).symm
  have hsplit : (∑ j, (w j : ℝ)*log (f j)) =
    (∑ j ∈ below k, (w j : ℝ)*(log (x j-A)-log (x k-A))) +
    ∑ j ∈ above k, (w j : ℝ)*(log (B-x j)-log (B-x k)) := by
    rw [below,above,Finset.sum_filter,Finset.sum_filter, ← Finset.sum_add_distrib]
    refine Finset.sum_congr rfl (fun j _ ↦ ?_)
    rcases lt_trichotomy j k with h | rfl | h
    · have H := hp.2.1 j (by simp [below,h])
      change A < x j ∧ A < x k at H
      simp [f,factor,h,h.not_gt,hx h,
        log_div (sub_pos.mpr H.1).ne' (sub_pos.mpr H.2).ne']
    · simp [f,factor,below,above]
    · have H := hp.2.2 j (by simp [above,h])
      change x j < B ∧ x k < B at H
      simp [f,factor,h,h.not_gt,(hx h).not_gt,hx h,
        log_div (sub_pos.mpr H.1).ne' (sub_pos.mpr H.2).ne']
  have hpos : 0 < (2/(B-A))^n * ∏ j, f (g j) :=
    mul_pos (pow_pos (div_pos (by norm_num) hb) _) (Finset.prod_pos fun j _ ↦ hF (g j))
  change (2/(B-A))^n * ∏ j, f (g j) = exp (knotLogLik k w p x)
  conv_lhs => rw [← exp_log hpos]
  congr 1
  rw [log_mul (pow_pos (div_pos (by norm_num) hb) _).ne'
    (Finset.prod_pos fun j _ ↦ hF (g j)).ne',log_pow,log_prod (fun j _ ↦ (hF (g j)).ne'),
    hg (fun j ↦ log (f j)),hsplit,log_div (by norm_num) hb.ne',knotLogLik,hW]
  ring

private theorem optimal_chart {n : ℕ} (hn : 0 < n) {g : Fin n → Fin r}
    (hs : Function.Surjective g) {x : Fin r → ℝ} (hx : StrictMono x)
    (hnc : ∃ i j, (x ∘ g) i ≠ (x ∘ g) j)
    {k : Fin r} {a b : ℝ}
    (hq : (a,b,x k) ∈ jointDomain (x ∘ g))
    (hm : IsMaxOn (jointLikelihood (x ∘ g)) (jointDomain (x ∘ g)) (a,b,x k))
    (hpos : 0 < jointLikelihood (x ∘ g) (a,b,x k)) :
    ((a,b),x) ∈ knotChart k ∧ leftEnd k ((a,b),x) = a ∧ rightEnd k ((a,b),x) = b := by
  have hmode : x k ∈ Icc a b := hq.2.1
  have hsupp := hq.2.2
  have hwidth : a < b := hq.1
  have hcontact := (likelihood_pos_iff hwidth hsupp hmode).mp hpos
  have hL (i : Fin r) (hi : i < k) : a < x i := by
    obtain ⟨j,rfl⟩ := hs i
    apply lt_of_le_of_ne (hsupp j).1
    intro H
    exact (hx hi).ne (H.symm.trans (hcontact.1 j H.symm).symm)
  have hR (i : Fin r) (hi : k < i) : x i < b := by
    obtain ⟨j,rfl⟩ := hs i
    apply lt_of_le_of_ne (hsupp j).2
    intro H
    exact (hx hi).ne ((hcontact.2 j H).trans H.symm)
  have hA : leftEnd k ((a,b),x) = a := by
    by_cases h : (below k).Nonempty
    · simp [leftEnd,h]
    have hnone (i : Fin n) : ¬ x (g i) < x k := by
      intro H
      have hg := hx.lt_iff_lt.mp H
      exact h ⟨g i,by simp [below,hg]⟩
    have ha : x k = a := by
      by_contra hne
      have hlt := hmode.1.lt_of_ne (Ne.symm hne)
      have hb : x k < b := by
        apply hmode.2.lt_of_ne
        intro he
        have Hall (i : Fin n) : (x ∘ g) i = x k :=
          le_antisymm ((hsupp i).2.trans_eq he.symm) (le_of_not_gt (hnone i))
        obtain ⟨i,j,hij⟩ := hnc
        exact hij ((Hall i).trans (Hall j).symm)
      have hd : (x k,b,x k) ∈ jointDomain (x ∘ g) :=
        ⟨hb,⟨le_rfl,hb.le⟩,fun i ↦ ⟨le_of_not_gt (hnone i),(hsupp i).2⟩⟩
      have he : (∏ i, factor (x k) b (x k) ((x ∘ g) i)) =
          ∏ i, factor a b (x k) ((x ∘ g) i) := by
        refine Finset.prod_congr rfl fun i _ ↦ ?_
        simp [factor,Function.comp_def,hnone i]
      have hpeak := pow_lt_pow_left₀
        (div_lt_div_of_pos_left (by norm_num : (0 : ℝ) < 2)
          (sub_pos.mpr hb) (sub_lt_sub_left hlt b))
        (by positivity : 0 ≤ 2/(b-a)) hn.ne'
      have hf : 0 < ∏ i, factor a b (x k) ((x ∘ g) i) := by
        change 0 < (2/(b-a))^n * _ at hpos
        exact (mul_pos_iff.mp hpos).resolve_right
          (fun H ↦ not_lt_of_ge (by positivity : 0 ≤ (2/(b-a))^n) H.1) |>.2
      have H := hm hd
      change (2/(b-x k))^n * (∏ i, factor (x k) b (x k) ((x ∘ g) i)) ≤
        (2/(b-a))^n * (∏ i, factor a b (x k) ((x ∘ g) i)) at H
      rw [he] at H
      exact (mul_lt_mul_of_pos_right hpeak hf).not_ge H
    simp [leftEnd,h,ha]
  have hB : rightEnd k ((a,b),x) = b := by
    by_cases h : (above k).Nonempty
    · simp [rightEnd,h]
    have hnone (i : Fin n) : ¬ x k < x (g i) := by
      intro H
      have hg := hx.lt_iff_lt.mp H
      exact h ⟨g i,by simp [above,hg]⟩
    have hb : x k = b := by
      by_contra hne
      have hlt := hmode.2.lt_of_ne hne
      have ha : a < x k := by
        apply hmode.1.lt_of_ne
        intro he
        have hxall (i : Fin n) : (x ∘ g) i = a :=
          le_antisymm ((le_of_not_gt (hnone i)).trans_eq he.symm) (hsupp i).1
        obtain ⟨i,j,hij⟩ := hnc
        exact hij ((hxall i).trans (hxall j).symm)
      have hd : (a,x k,x k) ∈ jointDomain (x ∘ g) :=
        ⟨ha,⟨ha.le,le_rfl⟩,fun i ↦ ⟨(hsupp i).1,le_of_not_gt (hnone i)⟩⟩
      have he : (∏ i, factor a (x k) (x k) ((x ∘ g) i)) =
          ∏ i, factor a b (x k) ((x ∘ g) i) := by
        refine Finset.prod_congr rfl fun i _ ↦ ?_
        simp [factor,Function.comp_def,hnone i]
      have hpeak := pow_lt_pow_left₀
        (div_lt_div_of_pos_left (by norm_num : (0 : ℝ) < 2)
          (sub_pos.mpr ha) (sub_lt_sub_right hlt a))
        (by positivity : 0 ≤ 2/(b-a)) hn.ne'
      have hf : 0 < ∏ i, factor a b (x k) ((x ∘ g) i) := by
        change 0 < (2/(b-a))^n * _ at hpos
        exact (mul_pos_iff.mp hpos).resolve_right
          (fun H ↦ not_lt_of_ge (by positivity : 0 ≤ (2/(b-a))^n) H.1) |>.2
      have H := hm hd
      change (2/(x k-a))^n * (∏ i, factor a (x k) (x k) ((x ∘ g) i)) ≤
        (2/(b-a))^n * (∏ i, factor a b (x k) ((x ∘ g) i)) at H
      rw [he] at H
      exact (mul_lt_mul_of_pos_right hpeak hf).not_ge H
    simp [rightEnd,h,hb]
  refine ⟨⟨by rw [hA,hB]; exact hwidth, ?_, ?_⟩,hA,hB⟩
  · intro j hj
    have hj' := (Finset.mem_filter.mp hj).2
    change leftEnd k ((a,b),x) < x j ∧ leftEnd k ((a,b),x) < x k
    rw [hA]
    exact ⟨hL j hj',(hL j hj').trans (hx hj')⟩
  · intro j hj
    have hj' := (Finset.mem_filter.mp hj).2
    change x j < rightEnd k ((a,b),x) ∧ x k < rightEnd k ((a,b),x)
    rw [hB]
    exact ⟨hR j hj',(hx hj').trans (hR j hj')⟩

/-- The maximizing joint parameter on an expanded sample of a fixed
higher-level count stratum is almost everywhere unique. -/
theorem ae_unique_expanded_sample {n : ℕ} (hn : 0 < n) (g : Fin n → Fin r)
    (hg : Function.Surjective g) (hr : 3 ≤ r) :
    ∀ᵐ x : Fin r → ℝ, StrictMono x →
      ∃! p, p ∈ jointDomain (x ∘ g) ∧
        IsMaxOn (jointLikelihood (x ∘ g)) (jointDomain (x ∘ g)) p := by
  classical
  let w (k : Fin r) := (Finset.univ.filter (fun j ↦ g j = k)).card
  have hw (k : Fin r) : 0 < w k := by
    obtain ⟨j,hj⟩ := hg k
    exact Finset.card_pos.mpr ⟨j,by simp [hj]⟩
  filter_upwards [ae_no_knot_ties w hw hr] with x hae hx
  have hnc : ∃ i j, (x ∘ g) i ≠ (x ∘ g) j := by
    let k : Fin r := ⟨0,by omega⟩
    let l : Fin r := ⟨1,by omega⟩
    obtain ⟨i,hi⟩ := hg k
    obtain ⟨j,hj⟩ := hg l
    exact ⟨i,j,by simp only [Function.comp_apply,hi,hj]; exact (hx (show k < l from Nat.zero_lt_succ 0)).ne⟩
  let D := jointDomain (x ∘ g)
  let L := jointLikelihood (x ∘ g)
  obtain ⟨p,hp,hpp,hm⟩ := (all_free_criterion hn (x ∘ g)).mpr hnc
  obtain ⟨z,hz,hW,_⟩ := (D6Triangular.all_free_knots hn (x ∘ g)).2.1 hnc
  have charts (k : Fin r) (a b : ℝ) (hD : (a,b,x k) ∈ D)
      (hM : IsMaxOn L D (a,b,x k)) :
      UniqueAE.Winner (knotChart k) (knotLogLik k w) x (a,b) ∧
      L (a,b,x k) = exp (knotLogLik k w (a,b) x) := by
    have hpos : 0 < L (a,b,x k) := hpp.trans_le (hM hp)
    obtain ⟨hc,hA,hB⟩ := optimal_chart hn hg hx hnc hD hM hpos
    have hval := chart_log_eq g (fun _ ↦ rfl) hx hc
    rw [hA,hB] at hval
    change L (a,b,x k) = exp (knotLogLik k w (a,b) x) at hval
    refine ⟨⟨hc,?_⟩,hval⟩
    intro u hu
    have H := hM (chart_joint_domain g hx hu)
    change jointLikelihood (x ∘ g) (leftEnd k (u,x),rightEnd k (u,x),x k) ≤ L (a,b,x k) at H
    rw [chart_log_eq g (fun _ ↦ rfl) hx hu,hval] at H
    exact Real.exp_le_exp.mp H
  refine ⟨p,⟨hp,hm⟩,?_⟩
  intro q hq
  have hpW : p ∈ {p ∈ D | IsMaxOn L D p} := ⟨hp,hm⟩
  have hqW : q ∈ {p ∈ D | IsMaxOn L D p} := hq
  change {p ∈ D | IsMaxOn L D p} = _ at hW
  rw [hW] at hpW hqW
  obtain ⟨i,hi,_⟩ := hpW
  obtain ⟨j,hj,_⟩ := hqW
  have hsame : g i = g j := by
    by_contra H
    obtain ⟨hc₁,hv₁⟩ := charts (g i) ((x ∘ g) i-(z i).1) ((x ∘ g) i+(z i).2)
      (hi ▸ hp) (hi ▸ hm)
    obtain ⟨hc₂,hv₂⟩ := charts (g j) ((x ∘ g) j-(z j).1) ((x ∘ g) j+(z j).2)
      (hj ▸ hq.1) (hj ▸ hq.2)
    have hval : L p = L q := le_antisymm (hq.2 hp) (hm hq.1)
    rw [hi,hj] at hval
    simp only [Function.comp_apply] at hv₁ hv₂ hval
    rw [hv₁,hv₂] at hval
    have hval := Real.exp_injective hval
    rcases lt_or_gt_of_ne H with hlt | hgt
    · exact hae hx _ _ hlt _ _ hc₁ hc₂ hval
    · exact hae hx _ _ hgt _ _ hc₂ hc₁ hval.symm
  have hlevel : (x ∘ g) i = (x ∘ g) j := congrArg x hsame
  have hzj : z j = z i :=
    (hz i).2.2 (z j) (hlevel.symm ▸ (hz j).1) (hlevel.symm ▸ (hz j).2.1)
  rw [hi,hj,hzj,hlevel]

/-- Complete pointwise knot comparison and the nullity of ties on
fixed higher-level count strata. -/
theorem all_free_knot_comparison {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (let D := jointDomain x
    let L := jointLikelihood x
    let W := {p ∈ D | IsMaxOn L D p}
    ((∀ i j, x i = x j) → W = ∅) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ w : Fin n → ℝ × ℝ,
        (∀ i, w i ∈ widthDomain x (x i) ∧
          IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) (w i) ∧
          ∀ v ∈ widthDomain x (x i),
            IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) v → v = w i) ∧
        W = {p | ∃ i, p = (x i - (w i).1, x i + (w i).2, x i) ∧
          ∀ j, widthLikelihood x (x j) (w j) ≤ widthLikelihood x (x i) (w i)} ∧
        ∀ a b : ℝ, a < b → (∀ i, x i = a ∨ x i = b) →
          (∃ i, x i = a) → (∃ i, x i = b) →
          ∀ i j, x i = a → x j = b →
            let A := (Finset.univ.filter fun k ↦ x k = a).card
            let B := (Finset.univ.filter fun k ↦ x k = b).card
            let U := widthLikelihood x (x i) (w i)
            let V := widthLikelihood x (x j) (w j)
            (U ≤ V ↔ A ≤ B) ∧ (V ≤ U ↔ B ≤ A)) ∧
    (let p : ℝ × (ℝ × ℝ) := (0,3/2,0)
     let q : ℝ × (ℝ × ℝ) := (-1/2,1,1)
     p ≠ q ∧ p ∈ jointDomain twoObservations ∧ q ∈ jointDomain twoObservations ∧
       jointLikelihood twoObservations p = 16/27 ∧ jointLikelihood twoObservations q = 16/27 ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) p ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) q)) ∧
    (∀ {m : ℕ}, 0 < m → ∀ g : Fin m → Fin r, Function.Surjective g → 3 ≤ r →
      ∀ᵐ y : Fin r → ℝ, StrictMono y →
        ∃! p, p ∈ jointDomain (y ∘ g) ∧
          IsMaxOn (jointLikelihood (y ∘ g)) (jointDomain (y ∘ g)) p) := by
  exact ⟨D6Triangular.all_free_knots hn x, fun hm g hg hr ↦ ae_unique_expanded_sample hm g hg hr⟩

end UnivariateML.MC2Triangular
end
