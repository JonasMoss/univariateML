module

public import UnivariateML.Family.SG3FixedMoments
public import UnivariateML.Family.SG4Chart
public import Mathlib.Analysis.Calculus.LocalExtr.Basic
public import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Candidate comparison at fixed SGED moments and shape

## Deviations
The maximizing-set comparison does not establish finiteness of the
score-root set. The prior exact reciprocal pair remains in SG3FixedMoments.
-/

@[expose] public section

open Set Real

namespace UnivariateML.SG4FixedMomentsShape

open SG3FixedMoments

noncomputable section

/-- Join positions in the open skew chart. -/
def join (μ p σ z : ℝ) : ℝ :=
  let k := TwoPieceSGED.halfMoment p
  let v := Gamma (3/p) / Gamma (1/p)
  μ - 2*σ*k*z / sqrt (v+(3*v-4*k^2)*z^2)

private theorem join_eq_centerJoin {μ p σ z : ℝ} (hp : 0 < p) :
    join μ p σ z = SG4Chart.centerJoin μ σ (1/p) z := by
  let t := 1/p
  have ht : 0 < t := one_div_pos.mpr hp
  have h (j : ℝ) (hj : 0 < j) :
      SG4Chart.moment j t = Gamma (j*t)/Gamma t := by
    unfold SG4Chart.moment SG4Chart.normalizer
    rw [add_comm 1 (j*t),add_comm 1 t,Gamma_add_one (mul_pos hj ht).ne',Gamma_add_one ht.ne']
    have hpΓ := Gamma_pos_of_pos ht
    field_simp [hj.ne',ht.ne',hpΓ.ne']
  unfold join SG4Chart.centerJoin SG4Chart.sdWidth SG4Chart.dispersion
  dsimp only
  change μ - 2*σ*TwoPieceSGED.halfMoment p*z /
      sqrt (Gamma (3/p)/Gamma (1/p)+(3*(Gamma (3/p)/Gamma (1/p))-
        4*(TwoPieceSGED.halfMoment p)^2)*z^2) = _
  rw [h 2 two_pos,h 3 (by norm_num)]
  unfold TwoPieceSGED.halfMoment
  rw [show 2*t=2/p by dsimp [t]; ring,show 3*t=3/p by dsimp [t]; ring]
  change μ - 2*σ*(Gamma (2/p)/Gamma (1/p))*z / _ =
    μ - (Gamma (2/p)/Gamma (1/p))*z*(2*σ / _)
  ring

private theorem centerJoin_anti {μ σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) :
    StrictAntiOn (fun z ↦ SG4Chart.centerJoin μ σ t z) (Ioo (-1 : ℝ) 1) := by
  let k := SG4Chart.moment 2 t
  let v := SG4Chart.moment 3 t
  let d := 3*v-4*k^2
  let W (z : ℝ) := SG4Chart.dispersion t z
  have hk : 0 < k := div_pos (Gamma_pos_of_pos (by positivity))
    (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  have hv : 0 < v := div_pos (Gamma_pos_of_pos (by positivity))
    (mul_pos (by norm_num) (Gamma_pos_of_pos (by positivity)))
  have hW (z : ℝ) : 0 < W z := SG4Chart.dispersion_pos ht z
  have hrad (z : ℝ) : 0 < v+d*z^2 := by
    by_contra! h
    exact (hW z).ne' (sqrt_eq_zero_of_nonpos h)
  have hd (z : ℝ) : HasDerivAt (fun z ↦ z/W z) (v/W z ^ 3) z := by
    have H : HasDerivAt (fun z : ℝ ↦ v+d*z^2) (d*(2*z)) z := by
      convert (((hasDerivAt_id z).pow 2).const_mul d).const_add v using 1 <;> norm_num [id_eq]
    have hWs : W z ^ 2 = v+d*z^2 := sq_sqrt (hrad z).le
    have hW' : HasDerivAt W (d*(2*z)/(2*W z)) z := H.sqrt (hrad z).ne'
    convert (hasDerivAt_id z).div hW' (hW z).ne' using 1
    · funext u
      rfl
    · simp only [id_eq,one_mul]
      field_simp [(hW z).ne']
      nlinarith only [hWs]
  have hder (z : ℝ) : HasDerivAt (fun z ↦ SG4Chart.centerJoin μ σ t z)
      (-(2*σ*k)*(v/W z^3)) z := by
    convert ((hd z).const_mul (2*σ*k)).const_sub μ using 1
    · funext u
      unfold SG4Chart.centerJoin SG4Chart.sdWidth
      change μ-k*u*(2*σ/W u) = _
      ring
    · ring
  apply strictAntiOn_of_deriv_neg (convex_Ioo _ _)
    (fun z _ ↦ (hder z).continuousAt.continuousWithinAt)
  intro z _
  rw [(hder z).deriv]
  exact mul_neg_of_neg_of_pos (neg_neg_of_pos (by positivity)) (div_pos hv (pow_pos (hW z) _))

/-- The feasible join knots form a finite set. A distinct sample level
has at most one feasible skew at which it is the join. -/
theorem join_knots_finite {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    {z ∈ Ioo (-1 : ℝ) 1 | ∃ i, join μ p σ z = x i}.Finite := by
  have hi : StrictAntiOn (join μ p σ) (Ioo (-1 : ℝ) 1) := by
    intro a ha b hb hab
    rw [join_eq_centerJoin hp,join_eq_centerJoin hp]
    exact centerJoin_anti hσ (one_div_pos.mpr hp).le ha hb hab
  apply Set.Finite.of_injOn (t := Set.range x) (f := join μ p σ)
  · rintro z ⟨_,i,hi⟩
    exact ⟨i,hi.symm⟩
  · exact hi.injOn.mono fun _ h ↦ h.1
  · exact Set.finite_range x

/-- A finite skew candidate is an observation join or a stationary point
of the likelihood on an open cell between joins. -/
def candidates {n : ℕ} (x : Fin n → ℝ) (μ p σ : ℝ) : Set ℝ :=
  {z ∈ Ioo (-1 : ℝ) 1 | (∃ i, join μ p σ z = x i) ∨ deriv (height x μ p σ) z = 0}

/-- The global finite maximizers are precisely the candidates whose
likelihood reaches both half traces and dominates every candidate.
Equality with a half trace is allowed. -/
theorem maximizing_candidates {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (z : ℝ) :
    let I := Ioo (-1 : ℝ) 1
    let H := height x μ p σ
    let C := candidates x μ p σ
    let R := rightHalfHeight x μ p σ
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    (z ∈ I ∧ IsMaxOn H I z) ↔
      z ∈ C ∧ R ≤ H z ∧ L ≤ H z ∧ IsMaxOn H C z := by
  intro I H C R L
  have hC {y : ℝ} (hy : y ∈ I) (hm : IsMaxOn H I y) : y ∈ C :=
    ⟨hy,Or.inr ((hm.isLocalMax (isOpen_Ioo.mem_nhds hy)).deriv_eq_zero)⟩
  constructor
  · rintro ⟨hz,hm⟩
    obtain ⟨y,hy,hR,hL⟩ := (attained_iff x μ hp hσ).mp ⟨z,hz,hm⟩
    exact ⟨hC hz hm,hR.trans (hm hy),hL.trans (hm hy),fun _ hy' ↦ hm hy'.1⟩
  · rintro ⟨hz,hR,hL,hm⟩
    obtain ⟨y,hy,hymax⟩ := (attained_iff x μ hp hσ).mpr ⟨z,hz.1,hR,hL⟩
    exact ⟨hz.1,fun a ha ↦ (hymax ha).trans (hm (hC hy hymax))⟩

end
end UnivariateML.SG4FixedMomentsShape
end
