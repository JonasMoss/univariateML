module

public import Asymptotics.Families.NIGSideScore
public import Asymptotics.Families.NIGSideBessel
import all UnivariateML.Family.NIGCollapse
import Mathlib.Tactic

/-!
# One-sided bounds for the skew-Cauchy score and Hessian

The heavy tail is on the right. The radius `Q` in the tilt score cancels
against the decay of the Bessel ratio, including after differentiation.
The remaining difference `Y - Q` grows only on the left.

## Deviations

These are bounds for derivatives tangent to the side on compact subsets
of its open three-dimensional chart.
-/

set_option linter.style.header false

@[expose] public section

open Set Real UnivariateML.NIGExponent UnivariateML.NIGCollapse
namespace Asymptotics.NIGSide

open NIGDistinctEscape (besselRatio besselRatio_bounds besselRatio_hasDerivAt
  besselRatioDerivative_quadratic)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

private theorem pr_norm (i : Fin 3) : ‖pr i‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by norm_num)
  intro v
  simpa using PiLp.norm_apply_le v i

/-- A bound on both a scalar function and its first derivative at a point. -/
private def Jet (p : V) (f : V → ℝ) (M : ℝ) : Prop :=
  ∃ d : V →L[ℝ] ℝ, HasFDerivAt f d p ∧ ‖f p‖ ≤ M ∧ ‖d‖ ≤ M

private theorem Jet.nonneg {p : V} {f : V → ℝ} {M : ℝ} (h : Jet p f M) :
    0 ≤ M := by obtain ⟨d,hd,hf,hn⟩ := h; exact (norm_nonneg _).trans hf

private theorem Jet.mono {p : V} {f : V → ℝ} {M N : ℝ}
    (h : Jet p f M) (hm : M ≤ N) : Jet p f N := by
  obtain ⟨d,hd,hf,hn⟩ := h
  exact ⟨d,hd,hf.trans hm,hn.trans hm⟩

private theorem Jet.const (p : V) (c : ℝ) : Jet p (fun _ ↦ c) ‖c‖ :=
  ⟨0,hasFDerivAt_const c p,le_rfl,by simp⟩

private theorem Jet.coord (p : V) (i : Fin 3) {A : ℝ} (hA : 1 ≤ A)
    (h : |p i| ≤ A) : Jet p (fun q ↦ q i) A :=
  ⟨pr i,(pr i).hasFDerivAt,h,(pr_norm i).trans hA⟩

private theorem Jet.add {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q+g q) (A+B) := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  exact ⟨d+e,hd.add he,(norm_add_le _ _).trans (add_le_add hf hg),
    (norm_add_le _ _).trans (add_le_add hn he')⟩

private theorem Jet.neg {p : V} {f : V → ℝ} {A : ℝ}
    (hf : Jet p f A) : Jet p (fun q ↦ -f q) A := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  exact ⟨-d,hd.neg,by simpa using hf,by simpa using hn⟩

private theorem Jet.sub {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q-g q) (A+B) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem Jet.mul {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q*g q) (2*A*B) := by
  have hA := hf.nonneg
  have hB := hg.nonneg
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  refine ⟨f p • e + g p • d, hd.mul he, ?_, ?_⟩
  · rw [norm_mul]
    have h := mul_le_mul hf hg (norm_nonneg _) hA
    nlinarith [mul_nonneg hA hB]
  · refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul]
    have h₁ := mul_le_mul hf he' (norm_nonneg _) hA
    have h₂ := mul_le_mul hg hn (norm_nonneg _) hB
    linarith

/-- The same argument controls inversion and the Bessel ratio. -/
private theorem Jet.decay {p : V} {f : V → ℝ} {g : ℝ → ℝ}
    {A z : ℝ} (hf : Jet p f (A * f p)) (hA : 1 ≤ A) (hp : 0 < f p)
    (hg : HasDerivAt g z (f p)) (hv : ‖g (f p)‖ ≤ 1 / f p)
    (hd : ‖z‖ ≤ 1 / (f p) ^ 2) : Jet p (fun q ↦ g (f q)) (A / f p) := by
  obtain ⟨d, hd', _, hn⟩ := hf
  refine ⟨z • d, hg.comp_hasFDerivAt p hd', hv.trans (by gcongr), ?_⟩
  rw [norm_smul]
  exact (mul_le_mul hd hn (norm_nonneg _) (by positivity)).trans_eq (by field_simp)

private theorem Jet.inverse {p : V} {f : V → ℝ} {A : ℝ}
    (hf : Jet p f (A * f p)) (hA : 1 ≤ A) (hp : 0 < f p) :
    Jet p (fun q ↦ (f q)⁻¹) (A / f p) :=
  hf.decay hA hp (hasDerivAt_inv hp.ne')
    (by rw [Real.norm_of_nonneg (by positivity), one_div])
    (by rw [norm_neg, Real.norm_of_nonneg (by positivity), one_div])

private theorem Q_derivative {p : V} (hp : p ∈ domain) (x : ℝ) :
    HasFDerivAt (Q x) ((p 1 / Q x p) • pr 1 - (Y x p / Q x p) • pr 2) p := by
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have h2 := (pr 1).hasFDerivAt (x:=p)
  have hy := ((pr 2).hasFDerivAt (x:=p)).const_sub x
  have h := ((h2.pow 2).add (hy.pow 2)).sqrt (show (p 1)^2+(x-p 2)^2≠0 by positivity)
  apply h.congr_fderiv
  ext v
  simp [Q,q,Y]
  field_simp [show √((p 1)^2+(x-p 2)^2)≠0 from hQ.ne']; ring

theorem Q_bounds {p : V} (hp : p ∈ domain) (x : ℝ) :
    p 1 ≤ Q x p ∧ |Y x p| ≤ Q x p ∧ Q x p ≤ p 1 + |Y x p| := by
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have hsq : (Q x p)^2=(p 1)^2+(Y x p)^2 := sq_sqrt (by positivity)
  refine ⟨?_,?_,?_⟩
  · exact (sq_le_sq₀ hd.le hQ.le).mp (by nlinarith [sq_nonneg (Y x p)])
  · exact (sq_le_sq₀ (abs_nonneg _) hQ.le).mp (by nlinarith [sq_abs (Y x p),sq_nonneg (p 1)])
  · exact (sq_le_sq₀ hQ.le (by positivity)).mp
      (by nlinarith [sq_abs (Y x p),mul_nonneg hd.le (abs_nonneg (Y x p))])

private theorem Q_deriv_norm {p : V} (hp : p ∈ domain) (x : ℝ) :
    ‖(p 1 / Q x p) • pr 1 - (Y x p / Q x p) • pr 2‖ ≤ 2 := by
  have hb := Q_bounds hp x
  have hQ := Q_pos hp x
  refine (norm_sub_le _ _).trans ?_
  rw [norm_smul, norm_smul, Real.norm_eq_abs, Real.norm_eq_abs, abs_div, abs_div,
    abs_of_pos (delta_pos hp), abs_of_pos hQ]
  have h1 := mul_le_mul ((div_le_one hQ).mpr hb.1) (pr_norm 1) (norm_nonneg _) zero_le_one
  have h2 := mul_le_mul ((div_le_one hQ).mpr hb.2.1) (pr_norm 2) (norm_nonneg _) zero_le_one
  linarith

private theorem difference_bound {p : V} (hp : p ∈ domain) {A : ℝ} (hA : 1 ≤ A)
    (hd : p 1 ≤ A) (hm : |p 2| ≤ A) (x : ℝ) :
    Jet p (fun p ↦ Y x p - Q x p) (3*A*(1+neg x)) := by
  have hy := ((pr 2).hasFDerivAt (x:=p)).const_sub x
  refine ⟨_, hy.sub (Q_derivative hp x), ?_, ?_⟩
  · have hb := Q_bounds hp x
    rw [Real.norm_eq_abs, abs_of_nonpos (sub_nonpos.mpr ((le_abs_self _).trans hb.2.1))]
    have hh : |Y x p| ≤ Y x p + 2*neg x + 2*A := by
      apply abs_le.mpr
      unfold Y
      constructor <;> linarith [le_max_left (-x) 0, le_max_right (-x) 0,
        le_abs_self (p 2), show neg x = max (-x) 0 from rfl]
    nlinarith [show 0 ≤ neg x from le_max_right _ _]
  · refine (norm_sub_le _ _).trans ?_
    rw [norm_neg]
    nlinarith [pr_norm 2, Q_deriv_norm hp x, show 0 ≤ neg x from le_max_right _ _]

private theorem ratio_bound {p : V} (hp : p ∈ domain) {A : ℝ} (hA : 1 ≤ A)
    (ha : p 0 ≤ A) (hai : (p 0)⁻¹ ≤ A) (x : ℝ)
    (hq : Jet p (Q x) (2 * A * Q x p)) :
    Jet p (fun p ↦ besselRatio (p 0 * Q x p)) (4 * A ^ 4 / Q x p) := by
  have ha' := alpha_pos hp
  have hQ := Q_pos hp x
  have hA' := zero_lt_one.trans_le hA
  have h1 : 1 ≤ A * p 0 := (div_le_iff₀ ha').mp (by rwa [one_div])
  have hz := mul_pos ha' hQ
  have hj := (Jet.coord p 0 hA (by rwa [abs_of_pos ha'])).mul hq
  have hj' : Jet p (fun p ↦ p 0 * Q x p) (4*A^3*(p 0*Q x p)) := by
    refine hj.mono ?_
    calc
      _ ≤ 2*A*(2*A*Q x p)*(A*p 0) := le_mul_of_one_le_right (by positivity) h1
      _ = _ := by ring
  have hB : 1 ≤ 4*A^3 := by nlinarith [one_le_pow₀ hA (n:=3)]
  have hv : ‖besselRatio (p 0 * Q x p)‖ ≤ 1 / (p 0 * Q x p) := by
    rw [Real.norm_of_nonneg (besselRatio_bounds hz).1.le]
    exact (besselRatio_bounds hz).2.trans
      (div_le_div_of_nonneg_left zero_le_one hz (by linarith))
  refine (hj'.decay hB hz (besselRatio_hasDerivAt hz) hv
    (by rw [Real.norm_eq_abs]; exact besselRatioDerivative_quadratic hz)).mono ?_
  apply (div_le_div_iff₀ hz hQ).mpr
  calc
    _ ≤ 4*A^3*Q x p*(A*p 0) := le_mul_of_one_le_right (by positivity) h1
    _ = _ := by ring

private theorem box_bound {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ A ≥ 1, ∀ p ∈ S, (∀ i, |p i| ≤ A) ∧ (p 0)⁻¹ ≤ A ∧ (p 1)⁻¹ ≤ A := by
  obtain ⟨m, hm, hmax⟩ := hS.exists_isMaxOn hn continuous_norm.continuousOn
  obtain ⟨a, ha, ham⟩ := hS.exists_isMinOn hn (pr 0).continuous.continuousOn
  obtain ⟨d, hd, hdm⟩ := hS.exists_isMinOn hn (pr 1).continuous.continuousOn
  refine ⟨max (max 1 ‖m‖) (max (a 0)⁻¹ (d 1)⁻¹), (le_max_left _ _).trans
    (le_max_left _ _), fun p hp ↦ ⟨fun i ↦ ?_, ?_, ?_⟩⟩
  · rw [← Real.norm_eq_abs]
    exact (PiLp.norm_apply_le p i).trans ((hmax hp).trans
      ((le_max_right _ _).trans (le_max_left _ _)))
  · exact (inv_anti₀ (alpha_pos (hSD ha)) (ham hp)).trans
      ((le_max_left _ _).trans (le_max_right _ _))
  · exact (inv_anti₀ (delta_pos (hSD hd)) (hdm hp)).trans
      ((le_max_right _ _).trans (le_max_right _ _))

private theorem score_coordinate_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S ⊆ domain) (i : Fin 3) :
    ∃ C ≥ 0, ∀ x p, p ∈ S → Jet p (fun p ↦ reportedScore x p i) (C * (1 + neg x)) := by
  obtain ⟨A, hA, hbox⟩ := box_bound hS hn hSD
  have hA' := zero_lt_one.trans_le hA
  let L := 2*A*(4*A^5 + 1) + 2*‖(2:ℝ)‖*(2*A^2)
  have hL : 0 ≤ L := by dsimp [L]; positivity
  let C : Fin 3 → ℝ := ![3*A + 16*A^5, A^3 + 2*(2*A*(2*A^2))*L, 2*(8*A^2)*L + A]
  refine ⟨C i, by fin_cases i <;> dsimp [C] <;> positivity, fun x p hp ↦ ?_⟩
  obtain ⟨hcoord, hai, hdi⟩ := hbox p hp
  have hd := delta_pos (hSD hp)
  have hQ := Q_pos (hSD hp) x
  have hb := Q_bounds (hSD hp) x
  have hqi : (Q x p)⁻¹ ≤ A := (inv_anti₀ hd hb.1).trans hdi
  have h1 : 1 ≤ A*Q x p := (div_le_iff₀ hQ).mp (by rwa [one_div])
  have hh : 2 ≤ 2*A*Q x p := by linarith
  have hq : Jet p (Q x) (2*A*Q x p) :=
    ⟨_, Q_derivative (hSD hp) x, by
      rw [Real.norm_of_nonneg hQ.le]
      exact le_mul_of_one_le_left hQ.le (by linarith),
      (Q_deriv_norm (hSD hp) x).trans hh⟩
  have hy : Jet p (Y x) (2*A*Q x p) :=
    ⟨_, ((pr 2).hasFDerivAt (x:=p)).const_sub x, hb.2.1.trans
      (le_mul_of_one_le_left hQ.le (by linarith)), by rw [norm_neg]; linarith [pr_norm 2]⟩
  have hj (i : Fin 3) := Jet.coord p i hA (hcoord i)
  have hi := hq.inverse (by linarith) hQ
  have hi' := hi.mono (show 2*A/Q x p ≤ 2*A^2 by
    rw [div_eq_mul_inv]
    exact (mul_le_mul_of_nonneg_left hqi (by positivity : 0 ≤ 2*A)).trans_eq (by ring))
  have hr := ratio_bound (hSD hp) hA ((le_abs_self _).trans (hcoord 0)) hai x hq
  have hr' := hr.mono (show 4*A^4/Q x p ≤ 4*A^5 by
    rw [div_eq_mul_inv]
    exact (mul_le_mul_of_nonneg_left hqi (by positivity : 0 ≤ 4*A^4)).trans_eq (by ring))
  have hk : Jet p (coreSlope x) L := by
    change Jet p (fun p ↦ p 0*(besselRatio (p 0*Q x p)-1)-2/Q x p) L
    simpa only [L, div_eq_mul_inv, norm_one] using
      ((hj 0).mul (hr'.sub (Jet.const p 1))).sub ((Jet.const p 2).mul hi')
  have hw : 1 ≤ 1+neg x := le_add_of_nonneg_right (le_max_right _ _)
  fin_cases i
  · change Jet p (fun p ↦ Y x p-Q x p+Q x p*besselRatio (p 0*Q x p))
      ((3*A + 16*A^5)*(1+neg x))
    have hqr := (hq.mul hr).mono (show 2*(2*A*Q x p)*(4*A^4/Q x p) ≤ 16*A^5 by
      field_simp; exact le_of_eq (by ring))
    refine ((difference_bound (hSD hp) hA ((le_abs_self _).trans (hcoord 1))
      (hcoord 2) x).add hqr).mono ?_
    rw [add_mul]
    exact add_le_add le_rfl (le_mul_of_one_le_right (by positivity) hw)
  · change Jet p (fun p ↦ 1/p 1+p 1/Q x p*coreSlope x p)
      ((A^3 + 2*(2*A*(2*A^2))*L)*(1+neg x))
    have h2 : 1 ≤ A*p 1 := (div_le_iff₀ hd).mp (by rwa [one_div])
    have hd' := (hj 1).mono (show A ≤ A^2*p 1 by nlinarith [mul_le_mul_of_nonneg_left h2 hA'.le])
    have hdi' := (hd'.inverse (one_le_pow₀ hA) hd).mono (show A^2/p 1 ≤ A^3 by
      rw [div_eq_mul_inv]
      exact (mul_le_mul_of_nonneg_left hdi (by positivity : 0 ≤ A^2)).trans_eq (by ring))
    simp only [div_eq_mul_inv, one_mul]
    exact (hdi'.add (((hj 1).mul hi').mul hk)).mono (le_mul_of_one_le_right (by positivity) hw)
  · change Jet p (fun p ↦ -(Y x p/Q x p)*coreSlope x p-p 0)
      ((2*(8*A^2)*L + A)*(1+neg x))
    have hyq := (hy.mul hi).mono (show 2*(2*A*Q x p)*(2*A/Q x p) ≤ 8*A^2 by
      field_simp; exact le_of_eq (by ring))
    simp only [div_eq_mul_inv]
    exact ((hyq.neg.mul hk).sub (hj 0)).mono (le_mul_of_one_le_right (by positivity) hw)

private theorem norm_vector_bound (v : V) {B : ℝ} (hB : 0 ≤ B)
    (h : ∀ i, ‖v i‖ ≤ B) : ‖v‖ ≤ 3*B := by
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_three]
  nlinarith only [pow_le_pow_left₀ (norm_nonneg _) (h 0) 2,
    pow_le_pow_left₀ (norm_nonneg _) (h 1) 2, pow_le_pow_left₀ (norm_nonneg _) (h 2) 2,
    sq_nonneg B]

/-- A common one-sided linear envelope for the gradient and its derivative. -/
theorem score_hessian_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ C > 0, ∀ x p, p ∈ S →
      ‖score x p‖ ≤ C * (1 + neg x) ∧ ‖hessian x p‖ ≤ C * (1 + neg x) := by
  classical
  have hg (i : Fin 3) := score_coordinate_growth hS hn hSD i
  choose C hC hN using hg
  let K := 1 + ∑ i, C i
  have hK : 0 < K := add_pos_of_pos_of_nonneg one_pos (Finset.sum_nonneg fun i _ ↦ hC i)
  refine ⟨3*K, by positivity, fun x p hp ↦ ?_⟩
  let B := K*(1 + neg x)
  have hx : 0 ≤ neg x := le_max_right _ _
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have hb (i : Fin 3) : Jet p (fun p ↦ reportedScore x p i) B := by
    have hci : C i ≤ K := by
      have h := Finset.single_le_sum (fun i (_ : i ∈ Finset.univ) ↦ hC i) (Finset.mem_univ i)
      dsimp [K]; linarith
    exact (hN i x p hp).mono (mul_le_mul_of_nonneg_right hci (by positivity))
  have hb' (i : Fin 3) : ‖reportedScore x p i‖ ≤ B ∧ ‖(pr i).comp (jointHessian (p,x))‖ ≤ B := by
    obtain ⟨d, hd, hv, hn⟩ := hb i
    have he := hd.unique ((pr i).hasFDerivAt.comp p (reportedScore_deriv (hSD hp) x))
    exact ⟨hv, he ▸ hn⟩
  rw [score, ite_eq_left (hSD hp), hessian, ite_eq_left (hSD hp), mul_assoc]
  refine ⟨norm_vector_bound _ hB (fun i ↦ (hb' i).1), ?_⟩
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖jointHessian (p,x) v i‖ ≤ B*‖v‖ :=
    (((pr i).comp (jointHessian (p,x))).le_opNorm v).trans
      (mul_le_mul_of_nonneg_right (hb' i).2 (norm_nonneg _))
  exact (norm_vector_bound _ (by positivity) hrow).trans_eq (mul_assoc _ _ _).symm

end Asymptotics.NIGSide
