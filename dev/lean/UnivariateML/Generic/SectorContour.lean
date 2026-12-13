module

public import UnivariateML.Generic.ContourRootCount
public import UnivariateML.Generic.SectorInverse
import Mathlib.Analysis.Complex.Liouville
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sector estimates for contour moments and Hankel determinants

Cauchy's estimate on discs about points of the contour controls differentiation
of the error. A uniform lower bound permits division on the contour. Analyticity
of the moments in the sector follows from the argument principle on regular
slices and does not require choosing individual roots.
-/

@[expose] public section

namespace UnivariateML.SectorSeries

open Real Complex Set Finset Filter Topology Metric
open FlatExpansion HankelRootCount ContourRootCount
open scoped Nat
noncomputable section

variable {r : ℕ} {S Y : Set ℂ} {c : ℂ} {R C A ρ : ℝ}
    {f : ℂ × ℂ → ℂ} {b : ℕ → ℂ → ℂ}

/-- Transverse derivatives retain the same order on every smaller circle. -/
theorem derivative (h : Bound r S (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (S ×ˢ ball c ρ))
    (hb : ∀ i, AnalyticOnNhd ℂ (b i) (ball c ρ)) (hR : R < ρ) :
    Has r S (sphere c R) (fun x y ↦ deriv (fun z ↦ f (x, z)) y) := by
  let d := (ρ - R) / 2
  have hd : 0 < d := by unfold d; linarith
  have hs : sphere c R ⊆ ball c ρ := fun y hy ↦ (mem_sphere.mp hy).trans_lt hR
  have ha (x) (hx : x ∈ S) (z) (hz : z ∈ ball c ρ) :
      AnalyticAt ℂ (fun w ↦ f (x, w)) z := (hf (x, z) ⟨hx,hz⟩).curry_right
  refine ⟨fun x hx y hy ↦ (ha x hx y (hs hy)).deriv.continuousAt.continuousWithinAt,
    fun i ↦ deriv (b i), C / d, A,
    fun i y hy ↦ (hb i y (hs hy)).deriv.continuousAt.continuousWithinAt,
    div_nonneg h.nonneg hd.le, h.pos, ?_⟩
  intro x hx y hy k
  have hdisk : closedBall y d ⊆ ball c ρ := by
    intro z hz
    rw [mem_ball]
    have h₁ := mem_closedBall.mp hz
    have h₂ := mem_sphere.mp hy
    unfold d at h₁
    linarith [dist_triangle z y c]
  let e := fun z ↦ err (f (x, z)) (fun j ↦ b j z) x k
  have he (z) (hz : z ∈ ball c ρ) :
      HasDerivAt e (err (deriv (fun w ↦ f (x, w)) z) (fun j ↦ deriv (b j) z) x k) z :=
    (ha x hx z hz).differentiableAt.hasDerivAt.sub (HasDerivAt.fun_sum
      (u := range k) fun j _ ↦ (hb j z hz).differentiableAt.hasDerivAt.mul_const _)
  have he' : DifferentiableOn ℂ e (ball c ρ) :=
    fun z hz ↦ (he z hz).differentiableAt.differentiableWithinAt
  rw [← (he y (hs hy)).deriv]
  refine (Complex.norm_deriv_le_of_forall_mem_sphere_norm_le hd
    (he'.diffContOnCl_ball hdisk) (fun z hz ↦ h.estimate _ hx _ (hdisk
      (sphere_subset_closedBall hz)) k)).trans_eq ?_
  ring

def integrate (c : ℂ) (R : ℝ) (v : ℂ → ℂ) : ℂ :=
  (2 * π * I)⁻¹ * ∮ z in C(c, R), v z

lemma integral {v : ℂ → ℂ → ℂ} (hR : 0 ≤ R) (h : Has r S (sphere c R) v) :
    Has r S {0} (fun x _ ↦ integrate c R (v x)) := by
  obtain ⟨hv,b,C,A,hb,h⟩ := h
  refine ⟨fun _ _ ↦ continuousOn_const, fun i _ ↦ integrate c R (b i), R * C, A,
    fun _ ↦ continuousOn_const, mul_nonneg hR h.nonneg, h.pos, ?_⟩
  intro x hx _ _ k
  let e := fun z ↦ err (v x z) (fun i ↦ b i z) x k
  have he : err (integrate c R (v x)) (fun i ↦ integrate c R (b i)) x k =
      (2 * π * I)⁻¹ • ∮ z in C(c, R), e z := by
    have hi (i) (_ : i ∈ range k) := ((hb i).mul_const (x ^ i)).circleIntegrable hR
    have hu : CircleIntegrable (fun z ↦ ∑ i ∈ range k, b i z * x ^ i) c R :=
      (continuousOn_finsetSum _ fun i _ ↦ (hb i).mul_const _).circleIntegrable hR
    unfold e err integrate
    rw [circleIntegral.integral_sub ((hv x hx).circleIntegrable hR) hu,
      circleIntegral.integral_fun_sum hi, smul_eq_mul, mul_sub, Finset.mul_sum]
    congr 1
    apply sum_congr rfl
    intro i _
    simp only [mul_comm (b i _) (x ^ i), circleIntegral.integral_const_mul]
    ring
  rw [he]
  refine (circleIntegral.norm_two_pi_i_inv_smul_integral_le_of_norm_le_const hR
    (fun z hz ↦ h.estimate x hx z hz k)).trans_eq ?_
  ring

/-- Analytic scalar function with a factorial expansion on the given sector. -/
def Scalar (r : ℕ) (S : Set ℂ) (v : ℂ → ℂ) : Prop :=
  AnalyticOnNhd ℂ v S ∧ Has r S {0} (fun x _ ↦ v x)

theorem moment (hs : Radial S) (h : Bound r S (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (S ×ˢ ball c ρ))
    (hb : ∀ i, AnalyticOnNhd ℂ (b i) (ball c ρ)) (hR : 0 < R) (hρ : R < ρ)
    {δ : ℝ} (hδ : 0 < δ) (hl : ∀ x ∈ S, ∀ y ∈ sphere c R, δ ≤ ‖f (x, y)‖) (k : ℕ) :
    Scalar r S (fun x ↦ contour f c R x k) := by
  have hsph : sphere c R ⊆ ball c ρ :=
    fun _ hy ↦ closedBall_subset_ball hρ (sphere_subset_closedBall hy)
  have reg (x) (hx : x ∈ S) : Regular f c R x :=
    ⟨fun y hy ↦ hf _ ⟨hx,closedBall_subset_ball hρ hy⟩,
      fun y hy ↦ norm_pos_iff.mp (hδ.trans_le (hl _ hx y hy))⟩
  constructor
  · intro x hx
    exact ((reg x hx).stable.2 k).congr ((reg x hx).eventually.mono
      fun z hz ↦ congrFun (hz.moments_eq_contour hR.le) k)
  have ht : Has r S (sphere c R) (fun x y ↦ f (x, y)) :=
    ⟨fun x hx y hy ↦ (hf (x, y) ⟨hx,hsph hy⟩).curry_right.continuousAt.continuousWithinAt,
      b,C,A,fun i y hy ↦ (hb i y (hsph hy)).continuousAt.continuousWithinAt,
      h.nonneg,h.pos,fun x hx y hy ↦ h.estimate x hx y (hsph hy)⟩
  have hw : Has r S (sphere c R) (fun _ y ↦ y ^ k) := by
    apply Has.const r S (continuousOn_id.pow k) (show 0 ≤ (‖c‖ + R) ^ k by positivity)
    intro z hz
    rw [Pi.pow_apply, id_eq, norm_pow]
    exact pow_le_pow_left₀ (norm_nonneg _) (norm_le_of_mem_closedBall
      (sphere_subset_closedBall hz)) k
  have hlog := (derivative h hf hb hρ).mul hs (ht.inv hs hδ hl)
  apply integral hR.le
  apply (hw.mul hs hlog).congr
  intro x hx y hy
  have hxy : HasDerivAt (fun z ↦ (x, z)) ((0 : ℂ), (1 : ℂ)) y :=
    (hasDerivAt_const y x).prodMk (hasDerivAt_id y)
  have hd := (hf (x, y) ⟨hx,hsph hy⟩).differentiableAt.hasFDerivAt
  have hd' : HasDerivAt (fun z ↦ f (x, z)) (fderiv ℂ f (x, y) (0, 1)) y :=
    hd.comp_hasDerivAt y hxy
  simp only [hd'.deriv, div_eq_mul_inv]


namespace Scalar

variable {u v : ℂ → ℂ} {ι : Type*}

lemma const (r : ℕ) (S : Set ℂ) (a : ℂ) : Scalar r S (fun _ ↦ a) :=
  ⟨fun _ _ ↦ analyticAt_const, Has.const r S continuousOn_const (norm_nonneg a)
    (fun _ _ ↦ le_rfl)⟩

lemma add (hu : Scalar r S u) (hv : Scalar r S v) : Scalar r S (fun x ↦ u x + v x) :=
  ⟨fun x hx ↦ (hu.1 x hx).add (hv.1 x hx), hu.2.add hv.2⟩

lemma mul (hs : Radial S) (hu : Scalar r S u) (hv : Scalar r S v) :
    Scalar r S (fun x ↦ u x * v x) :=
  ⟨fun x hx ↦ (hu.1 x hx).mul (hv.1 x hx), hu.2.mul hs hv.2⟩

lemma sum (s : Finset ι) (w : ι → ℂ → ℂ) (h : ∀ i, Scalar r S (w i)) :
    Scalar r S (fun x ↦ ∑ i ∈ s, w i x) := by
  classical
  induction s using Finset.induction_on with
  | empty => simpa using const r S 0
  | @insert i s hi ih =>
    simp only [Finset.sum_insert hi]
    exact (h i).add ih

lemma prod (hs : Radial S) (s : Finset ι) (w : ι → ℂ → ℂ) (h : ∀ i, Scalar r S (w i)) :
    Scalar r S (fun x ↦ ∏ i ∈ s, w i x) := by
  classical
  induction s using Finset.induction_on with
  | empty => simpa using const r S 1
  | @insert i s hi ih =>
    simp only [Finset.prod_insert hi]
    exact (h i).mul hs ih

lemma determinant (hs : Radial S) {l : ℕ} (H : ℂ → Matrix (Fin l) (Fin l) ℂ)
    (hH : ∀ i j, Scalar r S (fun x ↦ H x i j)) : Scalar r S (fun x ↦ (H x).det) := by
  simp only [Matrix.det_apply']
  apply sum
  intro σ
  exact mul hs (const _ _ _) (prod hs _ _ fun i ↦ hH _ _)

lemma expansion {a ε : ℝ} (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2)
    (har : 1 < a * r) (hε : 0 < ε) (hu : Scalar r (sector a ε) u) :
    Expansion u := by
  obtain ⟨hf, _, b, C, A, _, h⟩ := hu
  have hA := h.pos
  have hC := h.nonneg
  refine of_sector (f := u) (coeff := fun i ↦ b i 0) (C := C ^ r) (A := A ^ r)
    hr ha ha' har hε (by positivity) (by positivity)
    (fun x hx ↦ (hf x hx).differentiableAt) ?_
  intro x hx k
  have ht := pow_le_pow_left₀ (norm_nonneg _) (h.estimate x hx 0 (mem_singleton _) k) r
  rw [mul_pow, mul_pow, mul_pow, pow_right_comm A, pow_right_comm ‖x‖, M,
    Real.rpow_inv_natCast_pow (by positivity) hr.ne'] at ht
  exact ht

end Scalar

/-- Singular-disc root counting with only the expansion of the defining
function and nonvanishing of its leading coefficient on the circle as inputs.
Uniformity allows one smaller sector for all moments and determinants. -/
theorem counts {a ε : ℝ} (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (har : 1 < a * r)
    (hε : 0 < ε) (h : Bound r (sector a ε) (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (sector a ε ×ˢ ball c ρ))
    (hb : ∀ i, AnalyticOnNhd ℂ (b i) (ball c ρ)) (hR : 0 < R) (hρ : R < ρ)
    (h₀ : ∀ y ∈ sphere c R, b 0 y ≠ 0) :
    ∃ D d : ℕ, d ≤ D ∧ ∀ᶠ t : ℝ in 𝓝[>] 0,
      Regular f c R t ∧ (roots f c R t).card = D ∧ {z | z ∈ ball c R ∧ f (t, z) = 0}.ncard = d := by
  have hsph : sphere c R ⊆ ball c ρ :=
    fun _ hy ↦ closedBall_subset_ball hρ (sphere_subset_closedBall hy)
  obtain ⟨y, hy, hmin⟩ := (isCompact_sphere c R).exists_isMinOn
    (NormedSpace.sphere_nonempty.mpr hR.le) (((hb 0).continuousOn.mono hsph).norm)
  have hy' := norm_pos_iff.mpr (h₀ y hy)
  let δ := ‖b 0 y‖ / 2
  have hδ : 0 < δ := by unfold δ; positivity
  let L := C * A * M r 1
  have hL : 0 ≤ L := mul_nonneg (mul_nonneg h.nonneg h.pos.le) (M_pos _ _).le
  let η := min ε (δ / (1 + L))
  have hη : 0 < η := by unfold η; positivity
  have hsub : sector a η ⊆ sector a ε := fun x hx ↦
    ⟨hx.1, hx.2.1.trans_le (min_le_left _ _), hx.2.2⟩
  have hl (x) (hx : x ∈ sector a η) (z) (hz : z ∈ sphere c R) : δ ≤ ‖f (x, z)‖ := by
    have h₁ : ‖f (x, z) - b 0 z‖ ≤ L * ‖x‖ := by
      simpa only [err, sum_range_one, pow_zero, mul_one, pow_one] using
        h.estimate _ (hsub hx) _ (hsph hz) 1
    have h₂ := (lt_div_iff₀ (by positivity : 0 < 1 + L)).mp (lt_min_iff.mp hx.2.1).2
    have h₃ : ‖b 0 y‖ ≤ ‖b 0 z‖ := hmin hz
    have h₄ := norm_le_norm_sub_add (b 0 z) (f (x, z))
    rw [norm_sub_rev] at h₄
    unfold δ at *
    linarith [norm_nonneg x]
  have hrad := radial_sector ha hη
  have hreg (x) (hx : x ∈ sector a η) : Regular f c R x :=
    ⟨fun z hz ↦ hf _ ⟨hsub hx, closedBall_subset_ball hρ hz⟩,
      fun z hz ↦ norm_pos_iff.mp (hδ.trans_le (hl _ hx z hz))⟩
  have hsmall : Bound r (sector a η) (ball c ρ) (fun x y ↦ f (x, y)) b C A :=
    ⟨h.nonneg, h.pos, fun x hx ↦ h.estimate x (hsub hx)⟩
  have hm := moment hrad hsmall (fun z hz ↦ hf z ⟨hsub hz.1, hz.2⟩) hb hR hρ hδ hl
  have hreg' := hrad.mono (fun t ht ↦ hreg _ ht)
  suffices he : ∀ k, 1 ≤ k → Expansion (fun t ↦ (hankel (contour f c R t) k).det) by
    obtain ⟨D, d, hd, hp⟩ := eventually_counts hR.le hreg' he
    exact ⟨D, d, hd, hreg'.and hp⟩
  intro k _
  apply Scalar.expansion hr ha ha' har hη
  apply Scalar.determinant hrad
  exact fun i j ↦ hm (i.val + j.val)

end
end UnivariateML.SectorSeries
