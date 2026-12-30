module

public import Asymptotics.Families.FKMLContactRegularShiftTail
public import Asymptotics.Families.FKMLContactLocOppositeRegularCore
public import Asymptotics.Families.FKMLContactGapShiftZero
public import Asymptotics.Families.FKMLContactShiftFit
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample expansion after profiling an FKML contact

Issue #142. The central Hessian stays on the original sample. Beyond
the core the shifted probability either stays above half its original
value or lies within one location step of zero. A single integrable
envelope controls the sum in both cases, including ties at the contact.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Regular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem summed {n : ℕ} {x : ℝ} {B F : ℕ → ℝ} {ρ : ℝ} (hρ : 0 ≤ ρ) (hn : 0 < (n:ℝ))
    (hb : ∑ i ∈ Finset.range n, B i ≤ n * ε)
    (h : ∀ i < n, F i ≤ ε*x^2 + (x^2+(n:ℝ)⁻¹*ρ)*B i) :
    ∑ i ∈ Finset.range n, F i ≤ ε*ρ + 2*ε*(n*x^2) := by
  apply (Finset.sum_le_sum (s:=Finset.range n) (fun i hi ↦ h i (Finset.mem_range.mp hi))).trans
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  apply (add_le_add le_rfl (mul_le_mul_of_nonneg_left hb (by positivity :
    0 ≤ x^2+(n:ℝ)⁻¹*ρ))).trans
  exact le_of_eq (by field_simp;ring)

private theorem centered {n : ℕ} (hn : 0 < n) (w : Ω) {d x : ℝ}
    (hc : |centralError s (trueParam 1 t) (core d) n w (x • slowAxis)| ≤ ε*x^2)
    (hi : |⟪centerMean (trueParam 1 t) (core d) slowAxis, slowAxis⟫ + info t| < ε) :
    |(∑ i ∈ Finset.range n, (core d).indicator
        (residual (trueParam 1 t) (x • slowAxis)) (s.obs i w)) + n*info t*x^2/2| ≤
      2*ε*(n*x^2) := by
  let f := residual (trueParam 1 t) (x • slowAxis)
  have he (p : ℝ) : (core d).indicator f p = f p - outside d f p := by
    by_cases hp : p ∈ core d <;> simp [outside,hp]
  change |(∑ i ∈ Finset.range n,(core d).indicator f (s.obs i w)) + _| ≤ _
  simp_rw [he]
  unfold f
  rw [Finset.sum_sub_distrib,split_sum s hn w _ d,add_sub_cancel_left,
    map_smul,real_inner_smul_left,real_inner_smul_right]
  have hn' := Nat.cast_nonneg (α:=ℝ) n
  have hu := mul_le_mul_of_nonneg_left (abs_le.mp hc).2 hn'
  have hl := mul_le_mul_of_nonneg_left (abs_le.mp hc).1 hn'
  have hi' := mul_le_mul_of_nonneg_right (abs_lt.mp hi).2.le
    (mul_nonneg hn' (sq_nonneg x))
  have hi'' := mul_le_mul_of_nonneg_right (abs_lt.mp hi).1.le
    (mul_nonneg hn' (sq_nonneg x))
  rw [abs_le]
  constructor <;> linarith only [hu,hl,hi',hi'']

theorem shifted_expansion_weighted {K : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε)
    (hK : 0 < K) {ρ : ℝ → ℝ} (hρ : ∀ x, 0 ≤ ρ x)
    (hupper : ∃ C > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ u ∈ Ico (0 : ℝ) δ, ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 t) (x • slowAxis) ∈ domain →
      residual (trueParam 1 t) (x • slowAxis) u ≤ C*u*ρ x) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)),
      ∀ u : ℕ → ℝ, (∀ i < n, s.obs i w ∈ Ioo (0:ℝ) 1 ∧ u i ∈ Ico (0:ℝ) 1 ∧
        u i ≤ (1+s.obs i w)/2 ∧ |s.obs i w-u i| ≤ K*m) →
      ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 t) (x • slowAxis) ∈ domain →
      let E := (∑ i ∈ Finset.range n, residual (trueParam 1 t) (x • slowAxis) (u i)) +
        n * info t * x ^ 2 / 2
      ((∀ i < n, 0 < density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (x • slowAxis))) →
        E ≤ ε*(ρ x+n*x^2)) ∧
      (|x| ≤ R/√(n:ℝ) → -E ≤ ε*(1+n*x^2)) := by
  have he' : 0 < ε/4 := by positivity
  let q := trueParam 1 t
  have hs : 0 < q.1.2 := one_pos
  obtain ⟨W,B,hw,hw',hm,hi,hn,a,ha,H⟩ := shifted_slow_bounds_two_sided ht
  obtain ⟨C₀,hC₀,b₀,hb₀,hzero⟩ := shift_zero ht
  obtain ⟨C₁,hC₁,b₁,hb₁,hup₁⟩ := hupper
  let C := max C₀ C₁
  let b := min b₀ b₁
  have hC : 0 < C := lt_max_of_lt_left hC₀
  have hb : 0 < b := lt_min hb₀ hb₁
  let D := fun p ↦ B p + C*(K*R)
  have hD (p) : 0 ≤ D p := add_nonneg (hn _) (by positivity)
  obtain ⟨d₀,hd₀,_,htail⟩ := tail_mean s (B:=D) (hm.add measurable_const)
    (hi.add (integrable_const _)) hD he'
  obtain ⟨d,hd,hd',hj⟩ := slow_choose_core_closed hs
    (show (1 : ℝ) ∈ Icc (-1 : ℝ) 1 by norm_num) ht
    (lt_min hd₀ (half_pos ha)) he'
  have hsub : core d ⊆ Ioo (0:ℝ) 1 :=
    fun _ h ↦ ⟨hd.trans_le h.1,h.2.trans_lt (sub_lt_self _ hd)⟩
  obtain ⟨r,hr,hcent⟩ := central_uniform s hs isCompact_Icc hsub he'
  obtain ⟨z,hz,hshift⟩ := regular_core_shift t hd he'
  have hsmall := (tendsto_const_nhds (x:=K*R)).div_atTop
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  refine ⟨min (min r z) (min b 1),by positivity,?_⟩
  filter_upwards [htail,maximum_small s hw hw' (inv_pos.mpr hR),hcent]
    with w htail' hmax hc
  filter_upwards [htail',hmax,hc,eventually_gt_atTop 0,
    hsmall.eventually_lt_const (lt_min hd (lt_min hb hz))]
    with n hB hmax' hcore hn' hsmall' m hm' u hu x hx hq
  have hn0 : 0 < (n:ℝ) := by positivity
  have hbs := hB d (le_min_iff.mp hd').1
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn0] at hbs
  obtain ⟨⟨hxr,hxz⟩,hxb,hx1⟩ := show (|x| ≤ r ∧ |x| ≤ z) ∧ |x| ≤ b ∧ |x| ≤ 1 by
    simpa only [le_min_iff] using hx
  have hnorm : ‖x • slowAxis‖ = |x| := by rw [norm_smul,norm_slowAxis,mul_one,norm_eq_abs]
  have h₁ := hcore (x • slowAxis) (hnorm.le.trans hxr)
  rw [hnorm,sq_abs] at h₁
  have hcen := abs_le.mp (centered s (t:=t) hn' w h₁ hj)
  let F := residual q (x • slowAxis)
  let G := fun i ↦ F (u i) - (core d).indicator F (s.obs i w)
  let A := fun i ↦ outside d D (s.obs i w)
  let bound := fun (ρ : ℝ) i ↦ ε/4*x^2+(x^2+(n:ℝ)⁻¹*ρ)*A i
  have hlocal (i) (hil : i < n) :
      (0 < density (physical q (u i)) (move q (x • slowAxis)) → G i ≤ bound (ρ x) i) ∧
      (|x| ≤ R/√(n:ℝ) → -G i ≤ bound 1 i) := by
    let p := s.obs i w
    obtain ⟨hp,hui,hup,hmv⟩ := hu i hil
    have hmK : K*m ≤ (K*R)/n := by
      rw [mul_div_assoc]
      exact mul_le_mul_of_nonneg_left hm'.2 hK.le
    obtain ⟨hmd,hmb,hmz⟩ := show K*m < d ∧ K*m < b ∧ K*m < z by
      simpa only [lt_min_iff] using hmK.trans_lt hsmall'
    have hpm := abs_le.mp hmv
    by_cases hpi : p ∈ core d
    · have hclose : |p-u i| ≤ z := hmv.trans hmz.le
      have hh := abs_le.mp (hshift p hpi _ hclose x hxz)
      simp only [G,bound,A,p,outside,indicator_of_mem hpi,indicator_of_notMem
        (notMem_compl_iff.mpr hpi),mul_zero,add_zero]
      exact ⟨fun _ ↦ hh.2,fun _ ↦ neg_le.mpr hh.1⟩
    have heq : G i = F (u i) := by unfold G;rw [indicator_of_notMem hpi,sub_zero]
    have heq' : A i = D p := indicator_of_mem (mem_compl hpi) _
    have hdom (y : ℝ) (hy : 0 ≤ y) : x^2*B p + (n:ℝ)⁻¹*(C*(K*R))*y ≤ bound y i := by
      unfold bound
      rw [heq']
      unfold D
      have hb₁ := mul_nonneg (sq_nonneg x) (mul_pos hC (mul_pos hK hR)).le
      have hb₂ := mul_nonneg (mul_nonneg (inv_nonneg.mpr hn0.le) hy) (hn p)
      linarith only [hb₁,hb₂,mul_nonneg he'.le (sq_nonneg x)]
    rw [heq]
    rcases lt_or_ge (u i) (p/2) with hnear|hfar
    · have hu' : u i ≤ K*m := by unfold p at *;linarith
      have hbound (y : ℝ) (hy : 0 ≤ y) {A : ℝ} (hA : A ≤ C) :
          A*u i*y ≤ bound y i := by
        refine le_trans ?_ ((le_add_of_nonneg_left (mul_nonneg (sq_nonneg x) (hn p))).trans
          (hdom y hy))
        apply mul_le_mul_of_nonneg_right _ hy
        rw [mul_left_comm _ C,inv_mul_eq_div]
        exact (mul_le_mul_of_nonneg_right hA hui.1).trans
          (mul_le_mul_of_nonneg_left (hu'.trans hmK) hC.le)
      have hh := (hzero _ ⟨hui.1,(hu'.trans_lt hmb).trans_le (min_le_left _ _)⟩ x
        (hxb.trans (min_le_left _ _)) hq).2
      have hl := hup₁ _ ⟨hui.1,(hu'.trans_lt hmb).trans_le (min_le_right _ _)⟩ x
        (hxb.trans (min_le_right _ _)) hq
      refine ⟨fun _ ↦ hl.trans (hbound _ (hρ x) (le_max_right _ _)),fun _ ↦ ?_⟩
      have h₀ := hbound _ zero_le_one (le_max_left C₀ C₁)
      rw [mul_one] at h₀
      exact (neg_le_abs _).trans (hh.trans h₀)
    have hnot : u i ∉ core a := by
      intro hmem
      have hd₂ := (le_min_iff.mp hd').2
      apply hpi
      unfold p
      exact ⟨by linarith [hmem.1],by linarith [hmem.2]⟩
    have hh := H p hp _ ⟨(half_pos hp.1).trans_le hfar,hui.2⟩ hfar hup hnot x
    have hb' (y : ℝ) (hy : 0 ≤ y) : x^2*B p ≤ bound y i :=
      (le_add_of_nonneg_right (by positivity)).trans (hdom y hy)
    refine ⟨fun hf ↦ (hh.2 hx1 hq hf).trans (hb' _ (hρ x)),fun hxr' ↦ ?_⟩
    have hw₁ : ‖x • slowAxis‖ * |W p| < 1 :=
      product_small hR hn' (hnorm.le.trans hxr') (by rw [abs_abs]; exact hmax' i hil)
    rw [hnorm] at hw₁
    exact (neg_le_abs _).trans ((hh.1 hw₁).trans (hb' _ zero_le_one))
  have hsum : ∑ i ∈ Finset.range n, G i = (∑ i ∈ Finset.range n, F (u i)) -
      ∑ i ∈ Finset.range n, (core d).indicator F (s.obs i w) := by unfold G;rw [Finset.sum_sub_distrib]
  dsimp only
  change (_ → (∑ i ∈ Finset.range n,F (u i)) + _ ≤ _) ∧
    (_ → -((∑ i ∈ Finset.range n,F (u i)) + _) ≤ _)
  change -_ ≤ (∑ i ∈ Finset.range n,(core d).indicator F (s.obs i w)) + _ ∧
    (∑ i ∈ Finset.range n,(core d).indicator F (s.obs i w)) + _ ≤ _ at hcen
  constructor
  · intro hf
    have h₄ := summed (x:=x) (F:=G) (hρ x) hn0 hbs.le (fun i hil ↦ (hlocal i hil).1 (hf i hil))
    rw [hsum] at h₄
    linarith only [h₄,hcen.2,mul_nonneg he.le (hρ x)]
  intro hx'
  have h₄ := summed (x:=x) (F:=fun i ↦ -G i) zero_le_one hn0 hbs.le (fun i hil ↦ (hlocal i hil).2 hx')
  rw [Finset.sum_neg_distrib,hsum] at h₄
  linarith only [h₄,hcen.1,he]

theorem shifted_expansion_two_sided {K : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε)
    (hK : 0 < K) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)),
      ∀ u : ℕ → ℝ, (∀ i < n, s.obs i w ∈ Ioo (0:ℝ) 1 ∧ u i ∈ Ico (0:ℝ) 1 ∧
        u i ≤ (1+s.obs i w)/2 ∧ |s.obs i w-u i| ≤ K*m) →
      ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 t) (x • slowAxis) ∈ domain →
      let E := (∑ i ∈ Finset.range n, residual (trueParam 1 t) (x • slowAxis) (u i)) +
        n * info t * x ^ 2 / 2
      ((∀ i < n, 0 < density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (x • slowAxis))) →
        E ≤ ε*(1+n*x^2)) ∧
      (|x| ≤ R/√(n:ℝ) → -E ≤ ε*(1+n*x^2)) := by
  apply shifted_expansion_weighted s ht hR he hK (ρ := fun _ ↦ 1) (fun _ ↦ zero_le_one)
  obtain ⟨C,hC,b,hb,hzero⟩ := shift_zero ht
  refine ⟨C,hC,b,hb,?_⟩
  intro u hu x hx hq
  rw [mul_one]
  exact (le_abs_self _).trans (hzero u hu x hx hq).2

theorem shifted_expansion (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)),
      ∀ u : ℕ → ℝ, ShiftSample (fun j ↦ s.obs j w) u t m n → ∀ x : ℝ, |x| ≤ δ →
      move (trueParam 1 t) (x • slowAxis) ∈ domain →
      let E := (∑ i ∈ Finset.range n, residual (trueParam 1 t) (x • slowAxis) (u i)) +
        n * info t * x ^ 2 / 2
      ((∀ i < n, 0 < density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (x • slowAxis))) →
        E ≤ ε*(1+n*x^2)) ∧
      (|x| ≤ R/√(n:ℝ) → -E ≤ ε*(1+n*x^2)) := by
  obtain ⟨δ,hδ,h⟩ := shifted_expansion_two_sided s ht hR he one_pos
  refine ⟨δ,hδ,?_⟩
  filter_upwards [h] with w hw
  filter_upwards [hw] with n hn m hm u hu
  apply hn m hm u
  intro i hi
  obtain ⟨hp,hui,_,hup,hpm⟩ := hu i hi
  rw [one_mul,abs_of_nonneg (sub_nonneg.mpr hup)]
  exact ⟨hp,hui,by linarith [hp.2],hpm⟩

end Asymptotics.FKMLContact.Regular
