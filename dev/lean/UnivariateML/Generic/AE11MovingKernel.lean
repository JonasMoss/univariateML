module

public import UnivariateML.Generic.AE11Cross
public import Mathlib.Analysis.Normed.Operator.Bilinear

set_option linter.style.header false

/-! At a tie with a sample-indexed contact, differentiate the moving
chart before projecting away the contact coordinate. -/

@[expose] public section

open Set Filter MeasureTheory ContinuousLinearMap
open scoped Topology

namespace UnivariateML.AE11MovingKernel

noncomputable section

/-- The spatial score at a given anchor and observation. -/
def score {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    (g : P × (ℝ × ℝ) → ℝ) (p : P) (b t : ℝ) : ℝ :=
  fderiv ℝ g (p,(b,t)) (0,(0,1))

private theorem regular {P E W : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [NormedAddCommGroup W] [NormedSpace ℝ W]
    {A : Set P} (hA : IsOpen A) {f : P × W → ℝ}
    (hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set W)))
    {m : ℕ} (w : Fin m → ℕ) (T : Fin m → E →L[ℝ] W) :
    let L := fun p x ↦ ∑ i, (w i : ℝ) * f (p,T i x)
    let D := fun p x ↦ ∑ i, (w i : ℝ) •
      (fderiv ℝ f (p,T i x)).comp ((0 : E →L[ℝ] P).prod (T i))
    ContinuousOn (fun z : P × E ↦ L z.1 z.2) (A ×ˢ (univ : Set E)) ∧
      ContinuousOn (fun z : P × E ↦ D z.1 z.2) (A ×ˢ (univ : Set E)) ∧
      ∀ p x, (p,x) ∈ A ×ˢ (univ : Set E) → HasFDerivAt (L p) (D p x) x := by
  dsimp only
  let ev (i : Fin m) (z : P × E) := (z.1,T i z.2)
  have he (i : Fin m) : Continuous (ev i) :=
    continuous_fst.prodMk ((T i).continuous.comp continuous_snd)
  have hem (i : Fin m) : MapsTo (ev i) (A ×ˢ (univ : Set E)) (A ×ˢ (univ : Set W)) :=
    fun z hz ↦ ⟨hz.1,mem_univ _⟩
  refine ⟨?_,?_,?_⟩
  · apply continuousOn_finsetSum
    intro i _
    exact (hf.continuousOn.comp (he i).continuousOn (hem i)).const_mul _
  · apply continuousOn_finsetSum
    intro i _
    have hc := (hf.fderiv_of_isOpen (hA.prod isOpen_univ)).continuousOn.comp
      (he i).continuousOn (hem i)
    exact (continuousOn_const (c := (w i : ℝ))).smul
      (((compL ℝ E (P × W) ℝ).flip ((0 : E →L[ℝ] P).prod (T i))).continuous.comp_continuousOn hc)
  · intro p x hx
    apply HasFDerivAt.fun_sum
    intro i _
    have hlin : HasFDerivAt (fun y ↦ (p,T i y)) ((0 : E →L[ℝ] P).prod (T i)) x :=
      (hasFDerivAt_const p x).prodMk (T i).hasFDerivAt
    have hD := (hf (p,T i x) ⟨hx.1,mem_univ _⟩).differentiableAt.hasFDerivAt.comp x hlin
    exact hD.const_mul (w i : ℝ)

/-- If equal-height winners use a sample-indexed anchor, some noncontact
score germs coincide almost everywhere. The parameter pair and the anchor
are the incidence coordinates. -/
theorem ae_tie_has_germ {d e n : ℕ} (hn : d + (e+1) < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) (j : Fin (n+1))
    {A : Set (Fin d → ℝ)} {B : Set (Fin e → ℝ)} (hA : IsOpen A) (hB : IsOpen B)
    {f : (Fin d → ℝ) × ℝ → ℝ} {g : (Fin e → ℝ) × (ℝ × ℝ) → ℝ}
    (hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set ℝ)))
    (hg : AnalyticOnNhd ℝ g (B ×ˢ (univ : Set (ℝ × ℝ)))) :
    let L := fun p (x : Fin (n+1) → ℝ) ↦ ∑ i, (w i : ℝ) * f (p,x i)
    let G := fun r (x : Fin (n+1) → ℝ) ↦ ∑ i, (w i : ℝ) * g (r,(x j,x i))
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, ∀ p r,
      UniqueAE.Winner (A ×ˢ univ) L x p → UniqueAE.Winner (B ×ˢ univ) G x r →
      L p x = G r x →
      ∃ i, i ≠ j ∧ ∀ᶠ y in 𝓝 (x i), AE5Weighted.score f p y = score g r (x j) y := by
  dsimp only
  classical
  let X := Fin (n+1) → ℝ
  let P := Fin d → ℝ
  let Q := Fin e → ℝ
  let L := fun (p : P) (x : X) ↦ ∑ i, (w i : ℝ) * f (p,x i)
  let G := fun (r : Q) (x : X) ↦ ∑ i, (w i : ℝ) * g (r,(x j,x i))
  let T (i : Fin (n+1)) : X →L[ℝ] ℝ := proj i
  let U (i : Fin (n+1)) : X →L[ℝ] (ℝ × ℝ) := (proj j).prod (proj i)
  have ⟨hLC,hLD,hLF⟩ := regular hA hf w T
  have ⟨hGC,hGD,hGF⟩ := regular hB hg w U
  have hEq := AE7Envelope.ae_cross_derivative (hA.prod isOpen_univ) (hB.prod isOpen_univ)
    hLC hGC hLD hGD hLF hGF (volume : Measure X)
  have hScore (x : X) (p : P) (r : Q) (i : Fin (n+1)) (hi : i ≠ j)
      (h : (∑ l, (w l : ℝ) • (fderiv ℝ f (p,T l x)).comp ((0 : X →L[ℝ] P).prod (T l))) =
        (∑ l, (w l : ℝ) • (fderiv ℝ g (r,U l x)).comp ((0 : X →L[ℝ] Q).prod (U l)))) :
      AE5Weighted.score f p (x i) = score g r (x j) (x i) := by
    have hproj (i : Fin (n+1)) (y : X) : (proj i : X →L[ℝ] ℝ) y = y i := rfl
    have he := congrArg (fun D : X →L[ℝ] ℝ ↦ D (Pi.single i 1)) h
    simp only [sum_apply, smul_apply, comp_apply, ContinuousLinearMap.prod_apply, zero_apply, T, U, hproj,
      Pi.single_eq_of_ne hi.symm, smul_eq_mul] at he
    rw [Finset.sum_eq_single i, Finset.sum_eq_single i] at he
    · simp only [Pi.single_eq_same] at he
      have hwi : (w i : ℝ) ≠ 0 := by exact_mod_cast (hw i).ne'
      exact mul_left_cancel₀ hwi he
    · intro l _ hl
      simp only [Pi.single_eq_of_ne hl, show (0,0,0) = (0 : Q × (ℝ × ℝ)) from rfl,
        map_zero, mul_zero]
    · simp
    · intro l _ hl
      simp only [Pi.single_eq_of_ne hl, show (0,0) = (0 : P × ℝ) from rfl,
        map_zero, mul_zero]
    · simp
  let K := Fin (d+(e+1)) → ℝ
  let P0 : K →L[ℝ] P := ContinuousLinearMap.pi fun i ↦ proj (Fin.castAdd (e+1) i)
  let Rest : K →L[ℝ] (Fin (e+1) → ℝ) := ContinuousLinearMap.pi fun i ↦ proj (Fin.natAdd d i)
  let Q0 : K →L[ℝ] Q := ((ContinuousLinearMap.pi fun i ↦ proj (Fin.castAdd 1 i)) : (Fin (e+1) → ℝ) →L[ℝ] Q).comp Rest
  let B0 : K →L[ℝ] ℝ := (proj (Fin.natAdd e (0 : Fin 1))).comp Rest
  let fs (z : P × ℝ) := AE5Weighted.score f z.1 z.2
  let gs (z : Q × (ℝ × ℝ)) := score g z.1 z.2.1 z.2.2
  let F (z : K × ℝ) := fs (P0 z.1,z.2) - gs (Q0 z.1,(B0 z.1,z.2))
  let S : Set (K × (Fin n → ℝ)) :=
    {z | P0 z.1 ∈ A ∧ Q0 z.1 ∈ B ∧ ∀ i,
      ¬ ∀ᶠ y in 𝓝 (z.2 i), fs (P0 z.1,y) = gs (Q0 z.1,(B0 z.1,y))}
  have hfs : AnalyticOnNhd ℝ fs (A ×ˢ (univ : Set ℝ)) := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,1) : P × ℝ)).analyticAt _).comp
      (hf.fderiv_of_isOpen (hA.prod isOpen_univ) z hz)
  have hgs : AnalyticOnNhd ℝ gs (B ×ˢ (univ : Set (ℝ × ℝ))) := fun z hz ↦
    ((ContinuousLinearMap.apply ℝ ℝ ((0,(0,1)) : Q × (ℝ × ℝ))).analyticAt _).comp
      (hg.fderiv_of_isOpen (hB.prod isOpen_univ) z hz)
  have hInc := AE4Analytic.ae_no_analytic_incidence hn S F (by
      intro z hz i
      let l := P0.prodMap (ContinuousLinearMap.id ℝ ℝ)
      let r : K × ℝ →L[ℝ] Q × (ℝ × ℝ) :=
        (Q0.comp (fst ℝ K ℝ)).prod ((B0.comp (fst ℝ K ℝ)).prod (snd ℝ K ℝ))
      exact ((hfs _ ⟨hz.1,mem_univ _⟩).comp (x := (z.1,z.2 i)) (l.analyticAt _)).sub
        ((hgs _ ⟨hz.2.1,mem_univ _⟩).comp (x := (z.1,z.2 i)) (r.analyticAt _)))
    (by intro z hz i he; exact hz.2.2 i (he.mono fun y hy ↦ sub_eq_zero.mp hy))
  have hforget := (MeasureTheory.Measure.quasiMeasurePreserving_snd.comp
    (volume_preserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ ℝ) j).quasiMeasurePreserving)
  filter_upwards [hforget.ae hInc,hEq] with x hInc hEq p r hp hr he
  let tail := Fin.append r (fun _ : Fin 1 ↦ x j)
  let z := Fin.append p tail
  have hp0 : P0 z = p := funext (Fin.append_left p tail)
  have ht0 : Rest z = tail := funext (Fin.append_right p tail)
  have hq0 : Q0 z = r := by
    funext i
    change Rest z (Fin.castAdd 1 i) = r i
    rw [ht0]
    exact Fin.append_left r (fun _ : Fin 1 ↦ x j) i
  have hb0 : B0 z = x j := by
    change Rest z (Fin.natAdd e (0 : Fin 1)) = x j
    rw [ht0]
    exact Fin.append_right r (fun _ : Fin 1 ↦ x j) 0
  by_contra! hn
  have hz : (z, fun i ↦ x (j.succAbove i)) ∈ S := by
    change P0 z ∈ A ∧ Q0 z ∈ B ∧ _
    rw [hp0,hq0]
    refine ⟨hp.1.1,hr.1.1,fun i ↦ ?_⟩
    change ¬ ∀ᶠ y in 𝓝 (x (j.succAbove i)), fs (p,y) = gs (r,(B0 z,y))
    rw [hb0]
    exact not_eventually.mpr (hn (j.succAbove i) (j.succAbove_ne i))
  obtain ⟨i,hi⟩ := hInc z hz
  apply hi
  change fs (P0 z,x (j.succAbove i)) - gs (Q0 z,(B0 z,x (j.succAbove i))) = 0
  rw [hp0,hq0,hb0,sub_eq_zero]
  exact hScore x p r _ (j.succAbove_ne i) (hEq p r hp hr he)

end

end UnivariateML.AE11MovingKernel

end
