module

public import UnivariateML.Generic.AE4Analytic
public import UnivariateML.Generic.AE5Weighted
public import UnivariateML.Generic.AE7Envelope

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! Compare an attained analytic envelope with a power trace at one
moving sample level. Only the noncontact spatial scores enter incidence. -/

@[expose] public section

open Set Filter MeasureTheory Real ContinuousLinearMap
open scoped Topology

namespace UnivariateML.AE11MovingPower

noncomputable section

/-- Every coordinate other than the specified contact differs from it. -/
def separated {n : ℕ} (j : Fin n) : Set (Fin n → ℝ) :=
  {x | ∀ i, i ≠ j → x i ≠ x j}

/-- A critical trace depends on the noncontact distances from the moving atom. -/
def height {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (k c : ℝ) (x : Fin n → ℝ) :=
  c + ∑ i ∈ Finset.univ.erase j, (w i : ℝ) * (-k/2 * log ((x i-x j)^2))

private theorem separated_open {n : ℕ} (j : Fin n) : IsOpen (separated j) := by
  classical
  have he : separated j = ⋂ i ∈ Finset.univ.erase j, {x : Fin n → ℝ | x i ≠ x j} := by
    ext x
    simp [separated]
  rw [he]
  exact (Finset.univ.erase j).finite_toSet.isOpen_biInter fun i _ ↦
    (isClosed_eq (continuous_apply i) (continuous_apply j)).isOpen_compl

private def D {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (k : ℝ) (x : Fin n → ℝ) :
    (Fin n → ℝ) →L[ℝ] ℝ :=
  ∑ i ∈ Finset.univ.erase j, ((w i : ℝ) * (-k/(x i-x j))) •
    ((proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j)

private theorem has_D {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (k c : ℝ) {x : Fin n → ℝ}
    (hx : x ∈ separated j) : HasFDerivAt (height w j k c) (D w j k x) x := by
  unfold height D
  apply HasFDerivAt.const_add
  apply HasFDerivAt.fun_sum
  intro i hi
  have hne := sub_ne_zero.mpr (hx i (Finset.ne_of_mem_erase hi))
  have h := (((hasDerivAt_id (x i-x j)).pow 2).log (pow_ne_zero 2 hne)).const_mul (-k/2)
  have hscalar : HasDerivAt (fun t : ℝ ↦ -k/2 * log (t^2)) (-k/(x i-x j)) (x i-x j) := by
    convert h using 1
    · rfl
    · simp only [Nat.reduceSub, pow_one, id_eq, mul_one, Pi.pow_apply, Nat.cast_ofNat]
      field_simp [hne]
  exact (hscalar.const_mul (w i : ℝ)).comp_hasFDerivAt x
    (f := fun y : Fin n → ℝ ↦ y i - y j)
    ((proj i : (Fin n → ℝ) →L[ℝ] ℝ) - proj j).hasFDerivAt

private theorem continuous_D {n : ℕ} (w : Fin n → ℕ) (j : Fin n) (k : ℝ) :
    ContinuousOn (D w j k) (separated j) := by
  unfold D
  apply continuousOn_finsetSum
  intro i hi
  have h : ContinuousOn (fun x : Fin n → ℝ ↦ -k / (x i - x j)) (separated j) :=
    continuousOn_const.div ((continuous_apply i).sub (continuous_apply j)).continuousOn
      (fun x hx ↦ sub_ne_zero.mpr (hx i (Finset.ne_of_mem_erase hi)))
  exact (h.const_mul (w i : ℝ)).smul continuousOn_const

private theorem D_other {n : ℕ} (w : Fin n → ℕ) {j i : Fin n} (hij : i ≠ j) (k : ℝ)
    (x : Fin n → ℝ) : D w j k x (Pi.single i 1) = (w i : ℝ) * (-k/(x i-x j)) := by
  classical
  simp only [D, sum_apply, smul_apply, sub_apply, proj_apply, smul_eq_mul,
    Pi.single_eq_of_ne hij.symm, sub_zero]
  rw [Finset.sum_eq_single i]
  · simp
  · intro l _ hli
    simp [Pi.single_eq_of_ne hli]
  · simp [hij]

/-- On a stratum with sufficiently many noncontacts, a moving power
trace has a different height from any attained finite fit whenever
the finite spatial germs cannot match its pole. -/
theorem ae_height_ne {d n : ℕ} (hn : d + 1 < n) (w : Fin (n+1) → ℕ)
    (hw : ∀ i, 0 < w i) (j : Fin (n+1)) (k c : ℝ)
    {A : Set (Fin d → ℝ)} (hA : IsOpen A) {f : (Fin d → ℝ) × ℝ → ℝ}
    (hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set ℝ)))
    (hsep : ∀ p ∈ A, ∀ b t : ℝ, t ≠ b →
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = -k/(y-b)) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, x ∈ separated j → ∀ p,
      UniqueAE.Winner (AE3WeightedChart.domain (A ×ˢ (univ : Set ℝ)))
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x p →
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w p x ≠ height w j k c x := by
  let P := Fin d → ℝ
  let K := Fin (d+1) → ℝ
  let L : K →L[ℝ] P := pi fun i ↦ proj (Fin.castAdd 1 i)
  let B : K →L[ℝ] ℝ := proj (Fin.natAdd d (0 : Fin 1))
  let df (z : P × ℝ) := AE5Weighted.score f z.1 z.2
  let F (z : K × ℝ) := df (L z.1,z.2) - (-k / (z.2 - B z.1))
  let S : Set (K × (Fin n → ℝ)) := {z | L z.1 ∈ A ∧ ∀ i, z.2 i ≠ B z.1}
  have hU := hA.prod (isOpen_univ (X := ℝ))
  have hd : AnalyticOnNhd ℝ df (A ×ˢ (univ : Set ℝ)) := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : P × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen hU z hz)
  have hder (p t) (h : (p,t) ∈ A ×ˢ (univ : Set ℝ)) :
      HasDerivAt (fun y ↦ f (p,y)) (df (p,t)) t :=
    (hf (p,t) h).differentiableAt.hasFDerivAt.comp_hasDerivAt t
      ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))
  have hInc := AE4Analytic.ae_no_analytic_incidence hn S F (by
      intro z hz i
      have hL := (L.prodMap (ContinuousLinearMap.id ℝ ℝ)).analyticAt (z.1,z.2 i)
      have hB : AnalyticAt ℝ (fun y : K × ℝ ↦ B y.1) (z.1,z.2 i) :=
        (B.analyticAt z.1).comp (x := (z.1,z.2 i)) analyticAt_fst
      have hδ : AnalyticAt ℝ (fun y : K × ℝ ↦ y.2 - B y.1) (z.1,z.2 i) :=
        analyticAt_snd.sub hB
      exact ((hd _ ⟨hz.1,mem_univ _⟩).comp (x := (z.1,z.2 i)) hL).sub
        (analyticAt_const.div (g := fun y : K × ℝ ↦ y.2 - B y.1) hδ
          (sub_ne_zero.mpr (hz.2 i))))
    (by
      intro z hz i he
      exact hsep _ hz.1 _ _ (hz.2 i) (he.mono fun y hy ↦ sub_eq_zero.mp hy))
  have hforget := (MeasureTheory.Measure.quasiMeasurePreserving_snd.comp
    (volume_preserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j).quasiMeasurePreserving)
  have hEq := AE7Envelope.ae_cross_height hU hf.continuousOn hd.continuousOn
    (c := fun _ ↦ 0) continuousOn_const hder w (separated_open j)
    (fun x hx ↦ (has_D w j k c hx).continuousAt.continuousWithinAt)
    (continuous_D w j k) (fun _ hx ↦ has_D w j k c hx)
  filter_upwards [hforget.ae hInc,hEq] with x hInc hEq hx p hp he
  let z := Fin.append p (fun _ : Fin 1 ↦ x j)
  have hL : L z = p := funext (Fin.append_left p (fun _ : Fin 1 ↦ x j))
  have hB : B z = x j := Fin.append_right p (fun _ : Fin 1 ↦ x j) 0
  have hP : p ∈ A := (hp.1 j).1
  have hS : (z, fun i ↦ x (j.succAbove i)) ∈ S :=
    ⟨hL.symm ▸ hP, fun i ↦ hB.symm ▸ hx _ (j.succAbove_ne i)⟩
  have hi : ∃ i, F (z, x (j.succAbove i)) ≠ 0 := hInc z hS
  obtain ⟨i,hi⟩ := hi
  let t := j.succAbove i
  have heq := hEq hx p hp he t
  rw [D_other w (j.succAbove_ne i) k x] at heq
  apply hi
  change df (L z,x t) - (-k/(x t-B z)) = 0
  rw [hL,hB,sub_eq_zero]
  exact mul_left_cancel₀ (by exact_mod_cast (hw t).ne') heq

end

end UnivariateML.AE11MovingPower

end
