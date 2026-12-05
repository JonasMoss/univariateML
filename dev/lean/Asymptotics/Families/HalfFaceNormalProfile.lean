module
public import UnivariateML.Family.TwoPieceNormal
public import Asymptotics.Basic.Model
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.HalfFaceNormalProfile
open UnivariateML.TwoPieceNormal (leftSquares rightSquares modeProfile)

noncomputable def root (x : ℝ) := x^(1/3:ℝ)

theorem root_cube {x : ℝ} (hx : 0≤x) : root x ^ 3=x := by
  rw [root,← rpow_natCast,← rpow_mul hx]
  norm_num

theorem root_nonneg {x : ℝ} (hx : 0≤x) : 0≤root x := rpow_nonneg hx _

theorem root_continuous : Continuous root := continuous_rpow_const (by norm_num)

theorem squares_nonneg {n : ℕ} (x : Fin n→ℝ) (d : ℝ) :
    0≤leftSquares x d ∧ 0≤rightSquares x d := by
  unfold leftSquares rightSquares
  exact ⟨Finset.sum_nonneg fun _ _ ↦ sq_nonneg _,Finset.sum_nonneg fun _ _ ↦ sq_nonneg _⟩

theorem split_squares {n : ℕ} (x : Fin n→ℝ) (d : ℝ) :
    leftSquares x d+rightSquares x d=∑ i,(x i-d)^2 := by
  unfold leftSquares rightSquares
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i hi
  rcases le_total (x i) d with h|h
  · rw [max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]
    ring
  · rw [max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h)]
    ring

/-- The cubic profile is equivalent to minimizing the sum of the two
cube roots, including a zero side at an endpoint. -/
theorem root_profile_min {n : ℕ} (x : Fin n→ℝ) {d : ℝ}
    (hd : IsMinOn (modeProfile x) univ d) :
    IsMinOn (fun c ↦ root (leftSquares x c)+root (rightSquares x c)) univ d := by
  intro c hc
  have h := hd hc
  change (root (leftSquares x d)+root (rightSquares x d))^3 ≤
    (root (leftSquares x c)+root (rightSquares x c))^3 at h
  exact (pow_le_pow_iff_left₀
    (add_nonneg (root_nonneg (squares_nonneg x d).1) (root_nonneg (squares_nonneg x d).2))
    (add_nonneg (root_nonneg (squares_nonneg x c).1) (root_nonneg (squares_nonneg x c).2))
    (by decide : 3≠0)).mp h

noncomputable def markSum {n : ℕ} (x : Fin n→ℝ) (d : ℝ) :=
  ∑ i, (max (d-(n:ℝ)*x i) 0)^2

theorem marked_left {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (d : ℝ) :
    markSum x d=(n:ℝ)^2*leftSquares x (d/n) := by
  unfold markSum leftSquares
  rw [Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i hi
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [← mul_pow, mul_max_of_nonneg _ _ hn'.le,mul_zero]
  congr 2
  field_simp [hn'.ne']

/-- Exact scaled mode criterion in a centered half-normal sample. The
edge term is isolated without expanding a cube root at zero. -/
noncomputable def localProfile {n : ℕ} (x : Fin n→ℝ) (d : ℝ) :=
  (n:ℝ)*(root (leftSquares x (d/n)/n)+root (rightSquares x (d/n)/n)-
    root ((∑ i,x i^2)/(n:ℝ)))

theorem scaled_left_root {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (d : ℝ) :
    (n:ℝ)*root (leftSquares x (d/n)/n)=root (markSum x d) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hl := (squares_nonneg x (d/n)).1
  have hm : 0≤markSum x d := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  apply (pow_left_inj₀ (mul_nonneg hn'.le (root_nonneg (div_nonneg hl hn'.le))) (root_nonneg hm) (by decide : 3≠0)).mp
  rw [mul_pow, root_cube (div_nonneg hl hn'.le),root_cube hm,marked_left hn]
  field_simp [hn'.ne']

theorem left_bound {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (hx : ∀ i,0≤x i) (d : ℝ) :
    leftSquares x (d/n)≤(max d 0)^2/n := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  calc
    _ ≤ ∑ _i : Fin n,(max d 0/n)^2 := by
      apply Finset.sum_le_sum
      intro i hi
      apply pow_le_pow_left₀ (le_max_right _ _) _ 2
      apply max_le
      · exact (sub_le_self _ (hx i)).trans (div_le_div_of_nonneg_right (le_max_left _ _) hn'.le)
      · exact div_nonneg (le_max_right _ _) hn'.le
    _ = _ := by simp [Finset.sum_const,nsmul_eq_mul]; field_simp [hn'.ne']

/-- Deterministic bulk linearization of the *exact* SNORM profiled mode
criterion.  In any triangular data array with positive support and
convergent first two moments, the surviving-side term is linear in
the local threshold displacement. No stochastic differentiability
or moment convergence of the crossing penalty is required. -/
theorem moving_linearization (x : (n:ℕ)→Fin n→ℝ) (hx : ∀ n i,0≤x n i)
    {m₁ m₂ : ℝ} (h₂ : 0<m₂)
    (hm₁ : Tendsto (fun n : ℕ ↦ (∑ i,x n i)/(n:ℝ)) atTop (𝓝 m₁))
    (hm₂ : Tendsto (fun n : ℕ ↦ (∑ i,(x n i)^2)/(n:ℝ)) atTop (𝓝 m₂))
    (d : ℕ→ℝ) {d₀ : ℝ} (hd : Tendsto d atTop (𝓝 d₀)) :
    Tendsto (fun n : ℕ ↦ localProfile (x n) (d n)-root (markSum (x n) (d n)))
      atTop (𝓝 (-2*d₀*m₁/(3*(root m₂)^2))) := by
  let R (n : ℕ) := rightSquares (x n) (d n/n)/(n:ℝ)
  let Q (n : ℕ) := (∑ i,(x n i)^2)/(n:ℝ)
  let L (n : ℕ) := leftSquares (x n) (d n/n)
  have hL : Tendsto L atTop (𝓝 0) := by
    have h := ((hd.max (tendsto_const_nhds (x:=(0:ℝ)))).pow 2).mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
    rw [mul_zero] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun n ↦ (squares_nonneg (x n) (d n/n)).1)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simpa [L,div_eq_mul_inv] using left_bound hn (x n) (hx n) (d n)
  have hdiff : Tendsto (fun n : ℕ ↦ (n:ℝ)*(R n-Q n)) atTop (𝓝 (-2*d₀*m₁)) := by
    have h := (((hd.const_mul (-2)).mul hm₁).add
      ((hd.pow 2).mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))))).sub hL
    simp only [mul_zero,add_zero,sub_zero] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
    have hsplit := split_squares (x n) (d n/n)
    have he : ∑ i : Fin n,(x n i-d n/n)^2 =
        (∑ i,(x n i)^2)-2*(d n/n)*(∑ i,x n i)+(n:ℝ)*(d n/n)^2 := by
      simp_rw [sub_sq,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.mul_sum]
      simp [mul_comm,mul_left_comm,Finset.sum_const,nsmul_eq_mul]
    rw [he] at hsplit
    change -2*d n*((∑ i,x n i)/(n:ℝ))+(d n)^2*(n:ℝ)⁻¹-L n=(n:ℝ)*(R n-Q n)
    dsimp [R,Q,L]
    have hh : (n:ℝ)*(d n/n)^2=(d n)^2/(n:ℝ) := by field_simp [hn']
    rw [hh] at hsplit
    have he' : 2*(d n/n)*(∑ i,x n i)=2*d n*((∑ i,x n i)/(n:ℝ)) := by ring
    rw [he'] at hsplit
    rw [mul_sub,mul_div_cancel₀ _ hn',mul_div_cancel₀ _ hn']
    rw [← div_eq_mul_inv]
    linarith [hsplit]
  have hR : Tendsto R atTop (𝓝 m₂) := by
    have h := (hdiff.mul (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)))).add hm₂
    rw [mul_zero,zero_add] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change (n:ℝ)*(R n-Q n)*(n:ℝ)⁻¹+Q n=R n
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
    <;> ring
  have hr := root_continuous.continuousAt.tendsto.comp hR
  have hq := root_continuous.continuousAt.tendsto.comp hm₂
  have hden := ((hr.pow 2).add (hr.mul hq)).add (hq.pow 2)
  have hpos : 0<root m₂ := rpow_pos_of_pos h₂ _
  have hden' : Tendsto (fun n ↦ (root (R n))^2+root (R n)*root (Q n)+(root (Q n))^2)
      atTop (𝓝 (3*(root m₂)^2)) := by
    change Tendsto (fun n ↦ (root (R n))^2+root (R n)*root (Q n)+(root (Q n))^2) atTop _ at hden
    convert hden using 1 <;> ring
  have hf := hdiff.div hden' (by positivity : 3*(root m₂)^2≠0)
  apply hf.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ),
    hden'.eventually (Ioi_mem_nhds (show 0<3*(root m₂)^2 by positivity))] with n hn hdp
  have hrn : 0≤R n := div_nonneg (squares_nonneg (x n) _).2 (Nat.cast_nonneg _)
  have hqn : 0≤Q n := div_nonneg (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) (Nat.cast_nonneg _)
  change (n:ℝ)*(R n-Q n)/((root (R n))^2+root (R n)*root (Q n)+(root (Q n))^2)=_
  have he : (n:ℝ)*(R n-Q n)/((root (R n))^2+root (R n)*root (Q n)+(root (Q n))^2)
      =(n:ℝ)*(root (R n)-root (Q n)) := by
    have hh : R n-Q n=(root (R n)-root (Q n))*((root (R n))^2+root (R n)*root (Q n)+(root (Q n))^2) := by
      calc
        _ = (root (R n))^3-(root (Q n))^3 := by rw [root_cube hrn,root_cube hqn]
        _ = _ := by ring
    rw [hh]
    exact (mul_div_assoc _ _ _).trans (by rw [mul_div_cancel_right₀ _ hdp.ne'])
  rw [he]
  unfold localProfile
  simp only [mul_sub,mul_add,scaled_left_root hn]
  dsimp [R,Q]
  ring

theorem local_linearization (x : (n:ℕ)→Fin n→ℝ) (hx : ∀ n i,0≤x n i)
    {m₁ m₂ : ℝ} (h₂ : 0<m₂)
    (hm₁ : Tendsto (fun n : ℕ ↦ (∑ i,x n i)/(n:ℝ)) atTop (𝓝 m₁))
    (hm₂ : Tendsto (fun n : ℕ ↦ (∑ i,(x n i)^2)/(n:ℝ)) atTop (𝓝 m₂))
    (d : ℝ) :
    Tendsto (fun n : ℕ ↦ localProfile (x n) d-root (markSum (x n) d))
      atTop (𝓝 (-2*d*m₁/(3*(root m₂)^2))) :=
  moving_linearization x hx h₂ hm₁ hm₂ (fun _ ↦ d) tendsto_const_nhds

#print axioms local_linearization
end Asymptotics.HalfFaceNormalProfile
end
