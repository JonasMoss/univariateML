module

public import Asymptotics.Families.FKMLContactPerturbed
public import Asymptotics.Families.FKMLContactVectorTail
public import Asymptotics.Families.FKMLContactRegularVectorCore
import all Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular expansion with scale and shape free at a pinned contact

Issue #142. A common quadratic controls the profile at the maximizer
and at feasible trials on any fixed root-n window.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

private theorem centered {n : ℕ} (hn : 0 < n) (w : Ω) {d : ℝ} {x : V}
    (hx : ‖x‖ ≤ 1/4)
    (hs : 30*‖centerMean (trueParam 1 t) (core d)‖*‖x‖ ≤ ε)
    (hc : |centralError s (trueParam 1 t) (core d) n w (step x)| ≤ ε*‖x‖^2)
    (hi : |⟪centerMean (trueParam 1 t) (core d) (axis x),axis x⟫ + form t x x| ≤ ε*‖x‖^2) :
    |(∑ i ∈ Finset.range n, (core d).indicator
        (FKMLRegular.residual (trueParam 1 t) (step x)) (s.obs i w)) + n*form t x x/2| ≤
      2*ε*(n*‖x‖^2) := by
  let f := FKMLRegular.residual (trueParam 1 t) (step x)
  have he (p : ℝ) : (core d).indicator f p = f p - outside d f p := by
    by_cases hp : p ∈ core d <;> simp [outside,hp]
  change |(∑ i ∈ Finset.range n,(core d).indicator f (s.obs i w)) + _| ≤ _
  simp_rw [he]
  unfold f
  rw [Finset.sum_sub_distrib,split_sum s hn w _ d,add_sub_cancel_left]
  have h := (curvature_step _ hx).trans (mul_le_mul_of_nonneg_right hs (sq_nonneg _))
  have hn' := Nat.cast_nonneg (α:=ℝ) n
  have aux {a b : ℝ} (h : |a| ≤ b) := abs_le.mp (show |(n:ℝ)*a| ≤ n*b by
    rw [abs_mul,abs_of_nonneg hn']; exact mul_le_mul_of_nonneg_left h hn')
  rw [abs_le]
  constructor <;> linarith only [aux hc,aux hi,aux h]

theorem expansion_perturbed (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)),
      ∀ u, Regular.Perturbed (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ x : V, ‖x‖ ≤ R*logWindow n → shifted t x ∈ domain →
      let E := (∑ i ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step x) (u i)) +
        n * form t x x / 2
      ((∀ i < n, 0 < density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (step x))) →
        E ≤ ε*(1+n*‖x‖^2)) ∧
      (‖x‖ ≤ R/√(n:ℝ) → -E ≤ ε*(1+n*‖x‖^2)) := by
  let η := ε/4
  have hη : 0 < η := by unfold η; positivity
  have hη' : 0 < η/16 := by positivity
  let q := trueParam 1 t
  have hs : 0 < q.1.2 := one_pos
  obtain ⟨W,B,hw,hw',hm,hi,hn,a,ha,ha',H⟩ := shift_tail hR ht
  obtain ⟨d₀,hd₀,_,htail⟩ := tail_mean s hm hi hn hη
  obtain ⟨d,hd,hd',hj⟩ := choose_core ht (lt_min hd₀ (half_pos ha)) hη
  have hsub : core d ⊆ Ioo (0:ℝ) 1 :=
    fun _ h ↦ ⟨hd.trans_le h.1,h.2.trans_lt (sub_lt_self _ hd)⟩
  obtain ⟨r,hr,hcent⟩ := central_uniform s hs isCompact_Icc hsub hη'
  obtain ⟨z,hz,hshift⟩ := core_shift t hd hη'
  have hsmall := (tendsto_const_nhds (x:=R)).div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))
  let C := 30*‖centerMean q (core d)‖
  have hC : 0 ≤ C := by unfold C; positivity
  have hR' : 0 < 4*R := by positivity
  have hw₀ := logWindow_tendsto.const_mul R
  have hw₁ := window_log.const_mul R
  rw [mul_zero] at hw₀ hw₁
  have hδ : 0 < min (min (r/4) (z/4)) (min a (η/(C+1))) := by positivity
  filter_upwards [htail,maximum_small s hw hw' (inv_pos.mpr hR'),hcent]
    with w htail' hmax hc
  filter_upwards [htail',hmax,hc,eventually_gt_atTop 0,
    hsmall.eventually_lt_const (lt_min hd hz),hw₀.eventually (ge_mem_nhds hδ),
    hw₁.eventually (ge_mem_nhds ha)]
    with n hB hmax' hcore hn' hsmall' hw₂ hw₃ m hm' u hu hmin x hwindow hq
  have hx := hwindow.trans hw₂
  have hn0 : 0 < (n:ℝ) := by positivity
  have hbs := hB d (le_min_iff.mp hd').1
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn0] at hbs
  obtain ⟨⟨hxr,hxz⟩,hxa,hxC⟩ := show (‖x‖ ≤ r/4 ∧ ‖x‖ ≤ z/4) ∧ ‖x‖ ≤ a ∧ ‖x‖ ≤ η/(C+1) by
    simpa only [le_min_iff] using hx
  have hnorm := (step_bounds (hxa.trans ha')).2.2
  have hb : η/16*‖step x‖^2 ≤ η*‖x‖^2 := by
    linarith only [mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) hη.le]
  have h₁ := (hcore (step x) (by linarith)).trans hb
  have hsC : C*‖x‖ ≤ η := by
    linarith only [(le_div_iff₀ (by positivity : 0 < C+1)).mp hxC,norm_nonneg x]
  have hcen := abs_le.mp (centered s (t:=t) hn' w (hxa.trans ha') hsC h₁ (hj x))
  let F := FKMLRegular.residual q (step x)
  let G := fun i ↦ F (u i) - (core d).indicator F (s.obs i w)
  let A := fun i ↦ outside d B (s.obs i w)
  let bound := fun i ↦ η*‖x‖^2+‖x‖^2*A i
  have hlocal (i) (hil : i < n) :
      (0 < density (physical q (u i)) (move q (step x)) → G i ≤ bound i) ∧
      (‖x‖ ≤ R/√(n:ℝ) → -G i ≤ bound i) := by
    let p := s.obs i w
    obtain ⟨hp,hui,_,hup,hmv⟩ := hu i hil
    have hpm := lt_min_iff.mp ((hmv.trans hm'.2).trans_lt hsmall')
    by_cases hpi : p ∈ core d
    · have hclose : |p-u i| ≤ z := by rw [abs_of_nonneg (sub_nonneg.mpr hup)];exact hpm.2.le
      have hh := abs_le.mp ((hshift p hpi _ hclose (step x) (by linarith)).trans hb)
      simp only [G,bound,A,p,outside,indicator_of_mem hpi,indicator_of_notMem
        (notMem_compl_iff.mpr hpi),mul_zero,add_zero]
      exact ⟨fun _ ↦ hh.2,fun _ ↦ neg_le.mpr hh.1⟩
    have hnot : u i ∉ core a := by
      intro hmem
      have hd₂ := (le_min_iff.mp hd').2
      apply hpi
      unfold p
      exact ⟨by linarith [hmem.1],by linarith [hmem.2]⟩
    have hxlog : ‖x‖*(1+2*log (n:ℝ)) ≤ a := by
      have hl : 0 ≤ log (n:ℝ) := log_nonneg (by exact_mod_cast hn')
      rw [← mul_assoc] at hw₃
      exact (mul_le_mul_of_nonneg_right hwindow (by positivity)).trans hw₃
    have hh := H n hn' p hp _ hui hup (hmin i hil) (hmv.trans hm'.2) hnot x hxa hxlog hq
    have hg : G i = F (u i) := by unfold G;rw [indicator_of_notMem hpi,sub_zero]
    have hA : A i = B p := indicator_of_mem (mem_compl hpi) _
    have hd₁ : ‖x‖^2*B p ≤ bound i := by
      unfold bound
      rw [hA]
      exact le_add_of_nonneg_left (by positivity)
    rw [hg]
    refine ⟨fun hf ↦ (hh.2 hf).trans hd₁,fun hx' ↦ ?_⟩
    have hw₁ : ‖step x‖ * |W p| < 1 := product_small hR' hn'
      (hnorm.trans (by rw [mul_div_assoc];gcongr)) (by rw [abs_abs]; exact hmax' i hil)
    exact (neg_le_abs _).trans ((hh.1 hw₁).trans hd₁)
  have hsum : ∑ i ∈ Finset.range n, G i = (∑ i ∈ Finset.range n, F (u i)) -
      ∑ i ∈ Finset.range n, (core d).indicator F (s.obs i w) := by unfold G;rw [Finset.sum_sub_distrib]
  have hbd : ∑ i ∈ Finset.range n, bound i ≤ 2*η*(n*‖x‖^2) := by
    unfold bound A
    rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
    linarith only [mul_le_mul_of_nonneg_left hbs.le (sq_nonneg ‖x‖)]
  dsimp only
  change (_ → (∑ i ∈ Finset.range n,F (u i)) + _ ≤ _) ∧
    (_ → -((∑ i ∈ Finset.range n,F (u i)) + _) ≤ _)
  change -_ ≤ (∑ i ∈ Finset.range n,(core d).indicator F (s.obs i w)) + _ ∧
    (∑ i ∈ Finset.range n,(core d).indicator F (s.obs i w)) + _ ≤ _ at hcen
  have hη₀ : 4*η = ε := by unfold η; ring
  rw [← hη₀]
  constructor
  · intro hf
    have h₄ := (Finset.sum_le_sum (s:=Finset.range n)
      (fun i hi ↦ (hlocal i (Finset.mem_range.mp hi)).1 (hf i (Finset.mem_range.mp hi)))).trans hbd
    rw [hsum] at h₄
    linarith only [h₄,hcen.2,hη]
  intro hx'
  have h₄ := (Finset.sum_le_sum (s:=Finset.range n)
    (fun i hi ↦ (hlocal i (Finset.mem_range.mp hi)).2 hx')).trans hbd
  rw [Finset.sum_neg_distrib,hsum] at h₄
  linarith only [h₄,hcen.1,hη]

theorem expansion (ht : t ∈ Ico (-1:ℝ) (1/2)) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)),
      ∀ u, Regular.ShiftSample (fun j ↦ s.obs j w) u t m n → (∀ j < n, (n:ℝ)^(-2:ℝ) ≤ u j) →
      ∀ x : V, ‖x‖ ≤ R*logWindow n → shifted t x ∈ domain →
      let E := (∑ i ∈ Finset.range n, FKMLRegular.residual (trueParam 1 t) (step x) (u i)) +
        n * form t x x / 2
      ((∀ i < n, 0 < density (physical (trueParam 1 t) (u i)) (move (trueParam 1 t) (step x))) →
        E ≤ ε*(1+n*‖x‖^2)) ∧
      (‖x‖ ≤ R/√(n:ℝ) → -E ≤ ε*(1+n*‖x‖^2)) := by
  filter_upwards [expansion_perturbed s ht hR he] with w hw
  filter_upwards [hw] with n hn m hm u hu
  exact hn m hm u (hu.perturbed hm.1)

end Asymptotics.FKMLContact.Vector
