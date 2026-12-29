module

public import Asymptotics.Families.FKMLContactFastSlope
public import Asymptotics.Families.FKMLRegularTail
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform approximation to the regular score at a moving FKML endpoint

Issue #142. On a compact probability interval the secants have a common
modulus. Outside that interval the shape error has an integrable weight.
The distance error has a constant weight throughout.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Fast

variable {b t x y d ε : ℝ}

private abbrev Box := ℝ × ℝ × ℝ × ℝ × ℝ × ℝ
private def F (z : Box) := coeff z.1 z.2.1 z.2.2.1 z.2.2.2.1 z.2.2.2.2.1 z.2.2.2.2.2

private theorem coeff_cont {z : Box} (ha : z.2.1 ∈ Band) (hc : z.2.2.1 ∈ Band)
    (hb : z.2.2.2.1 ∈ Band) : ContinuousAt F z := by
  have h₁ := (Jb_continuous (q:=(z.2.1,z.1)) (band_pos ha)).comp (x:=z)
    (f:=fun w : Box ↦ (w.2.1,w.1)) (by fun_prop)
  have h₂ := (Jx_continuous (q:=(z.2.2.2.1,z.2.2.2.2.1)) (band_pos hb)).comp (x:=z)
    (f:=fun w : Box ↦ (w.2.2.2.1,w.2.2.2.2.1)) (by fun_prop)
  have h₃ := (Gb_continuous (q:=(z.2.2.1,z.1)) (band_pos hc)).comp (x:=z)
    (f:=fun w : Box ↦ (w.2.2.1,w.1)) (by fun_prop)
  have h₄ := (Gx_continuous (q:=(z.2.2.2.1,z.2.2.2.2.2)) (band_pos hb)).comp (x:=z)
    (f:=fun w : Box ↦ (w.2.2.2.1,w.2.2.2.2.2)) (by fun_prop)
  exact h₁.add (h₂.mul (h₃.neg.div h₄ (ne_of_gt
    ((by norm_num : (0:ℝ)<1/3).trans_le (Gx_lower hb _)))))

private theorem mid {a c r : ℝ} (h : c ∈ uIcc a b) (hr : |b-a| < r) : |c-a| < r := by
  rcases le_total a b with hl|hl
  · rw [uIcc_of_le hl] at h
    rw [abs_lt] at hr ⊢
    constructor <;> linarith [h.1,h.2]
  rw [uIcc_of_ge hl] at h
  rw [abs_lt] at hr ⊢
  constructor <;> linarith [h.1,h.2]

private theorem compact_coeff (ht : t ∈ Band) (L : ℝ) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ b ∈ Band, |b-t| < δ → ∀ x ∈ Icc L 0, ∀ y ≤ (0:ℝ),
      |G b y-G t x| < δ → ∀ a ∈ uIcc t b, ∀ c ∈ uIcc t b,
      ∀ u ∈ uIcc x y, ∀ v ∈ uIcc x y, |coeff x a c b u v - slope t x| < ε := by
  let I := Icc (L-1) (0:ℝ)
  let K : Set Box := I ×ˢ Band ×ˢ Band ×ˢ Band ×ˢ I ×ˢ I
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))))
  have hf : ContinuousOn F K := fun z hz ↦
    (coeff_cont hz.2.1 hz.2.2.1 hz.2.2.2.1).continuousWithinAt
  obtain ⟨r,hr,hu⟩ := Metric.uniformContinuousOn_iff.mp
    (hk.uniformContinuousOn_of_continuous hf) _ he
  let δ := min r (min r 1/(3*(|L|+3)))
  have hδ : 0 < δ := by unfold δ; positivity
  refine ⟨δ,hδ,?_⟩
  intro b hb hbt x hx y hy hg a ha c hc u h₁ v h₂
  have htr := hbt.trans_le (min_le_left _ _)
  have hxy : |y-x| < min r 1 := by
    apply (log_prob_change ht hb hx.2 y).trans_lt
    have hL : |x| ≤ |L| := by
      rw [abs_of_nonpos hx.2,abs_of_nonpos (hx.1.trans hx.2)];linarith [hx.1]
    have hd := (le_div_iff₀ (by positivity : 0 < 3*(|L|+3))).mp
      (show δ ≤ min r 1/(3*(|L|+3)) from min_le_right _ _)
    linarith only [hg,hd,mul_le_mul (add_le_add_left hL 2) hbt.le (abs_nonneg _) (by positivity)]
  have hi (z : ℝ) (hz : z ∈ uIcc x y) : z ∈ I := by
    have h := (abs_lt.mp ((mid hz hxy).trans_le (min_le_right _ _))).1
    exact ⟨by linarith [hx.1],hz.2.trans (max_le hx.2 hy)⟩
  have hx' : x ∈ I := ⟨by linarith [hx.1],hx.2⟩
  have hh := hu (x:=(x,a,c,b,u,v)) ⟨hx',between ht hb ha,between ht hb hc,hb,hi u h₁,hi v h₂⟩
    (y:=(x,t,t,t,x,x)) ⟨hx',ht,ht,ht,hx',hx'⟩
  rw [← Real.dist_eq]
  apply hh
  simpa only [Prod.dist_eq,max_lt_iff,dist_self,Real.dist_eq] using
    And.intro hr (And.intro (mid ha htr) (And.intro (mid hc htr)
      (And.intro htr (And.intro (mid h₁ (hxy.trans_le (min_le_left _ _)))
        (mid h₂ (hxy.trans_le (min_le_left _ _)))))))

theorem linearize (ht : t ∈ Band) :
    ∃ C > (0:ℝ), ∀ d > (0:ℝ), ∀ ε > (0:ℝ), ∃ K > (0:ℝ), ∃ δ > (0:ℝ),
      ∀ b ∈ Band, |b-t| < δ → ∀ p ∈ Ioo (0:ℝ) 1, ∀ v ∈ Ioc (0:ℝ) 1,
      |J b (log v) - J t (log p) - slope t (log p)*(b-t)| ≤
        (ε + outside d (fun u ↦ C*(1+log u^2)) p)* |b-t| + K* |G b (log v)-G t (log p)| := by
  obtain ⟨C,hC,h⟩ := coeff_bound
  refine ⟨2*C,by positivity,?_⟩
  intro d hd ε he
  obtain ⟨δ,hδ,hnear⟩ := compact_coeff ht (log d) he
  let M := 2*C*(1+log d^2)
  have hM : 0 < M := by unfold M; positivity
  refine ⟨M/δ+C,by positivity,min δ 1,by positivity,?_⟩
  intro b hb hbt p hp v hv
  let x := log p
  let y := log v
  have hx : x ≤ 0 := log_nonpos hp.1.le hp.2.le
  have hy : y ≤ 0 := log_nonpos hv.1.le hv.2
  obtain ⟨a,ha,c,hc,u,hu,w,hw,heq⟩ := secants (x:=x) (y:=y) ht hb
  have h' := h b hb a (between ht hb ha) c (between ht hb hc) x hx u
    (hu.2.trans (max_le hx hy)) w
  have h₀ : |slope t x| ≤ C*(1+x^2) := (h t ht t ht t ht x hx x hx x).1
  have h₁ := (abs_sub (coeff x a c b u w) (slope t x)).trans (add_le_add h'.1 h₀)
  let D := |G b y-G t x|
  let A := outside d (fun u ↦ 2*C*(1+log u^2)) p
  have h₂ : |coeff x a c b u w-slope t x| * |b-t| ≤ (ε+A)* |b-t| + M/δ*D := by
    have hD : 0 ≤ D := abs_nonneg _
    by_cases hpi : p ∈ core d
    · have hA : A = 0 := indicator_of_notMem (notMem_compl_iff.mpr hpi) _
      rw [hA,add_zero]
      have hx' : log d ≤ x := log_le_log hd hpi.1
      by_cases hg : D < δ
      · have H := hnear b hb (lt_min_iff.mp hbt).1 x ⟨hx',hx⟩ y hy hg a ha c hc u hu w hw
        exact (mul_le_mul_of_nonneg_right H.le (abs_nonneg _)).trans (le_add_of_nonneg_right (by positivity))
      have h₃ : |coeff x a c b u w-slope t x| ≤ M := by
        have hs : x^2 ≤ log d^2 := by nlinarith
        unfold M
        nlinarith
      apply le_trans (mul_le_of_le_one_right (abs_nonneg _) (lt_min_iff.mp hbt).2.le)
      have h₄ := mul_le_mul_of_nonneg_left (le_of_not_gt hg) (div_pos hM hδ).le
      rw [div_mul_cancel₀ _ hδ.ne'] at h₄
      exact h₃.trans (h₄.trans (le_add_of_nonneg_left (by positivity)))
    have hA : A = 2*C*(1+x^2) := indicator_of_mem (mem_compl hpi) _
    exact (mul_le_mul_of_nonneg_right (show |coeff x a c b u w-slope t x| ≤ ε+A by
      rw [hA]; linarith) (abs_nonneg _)).trans (le_add_of_nonneg_right (by positivity))
  change |J b y-J t x-slope t x*(b-t)| ≤ (ε+A)* |b-t| + (M/δ+C)*D
  rw [heq,add_sub_right_comm,← sub_mul]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,add_mul (M/δ)]
  exact (add_le_add h₂ (mul_le_mul_of_nonneg_right h'.2 (abs_nonneg _))).trans_eq (add_assoc _ _ _)

end Asymptotics.FKMLContact.Fast
