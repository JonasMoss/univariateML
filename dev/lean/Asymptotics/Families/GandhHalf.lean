module

public import Asymptotics.Families.GandhSections
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Symmetric Tukey g-and-h at the critical half-tie

With g = 0 and h = 1 each pair of distinct observations contributes
strictly less than minus twice the log distance between them. If half
the sample equals the center this bound is approachable for all pairs
at once, with the scale converging to zero.

## Deviations

The shapes are held at these values. The location may be free or held
at the point of multiplicity one half.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald Asymptotics.GQuantileAttainment

namespace Asymptotics.GandhHalf

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ m z w t y : ℝ}

def F (m σ z : ℝ) := forward (Gandh.shape 0) m σ 1 z
def S (σ z : ℝ) := score (Gandh.shape 0) σ 1 z

theorem form (m σ z : ℝ) : F m σ z = m + σ * exp (z^2/2) * z := by
  simp [F,forward,Gandh.shape,Gandh.base]

theorem log_form (hs : 0 < σ) (z : ℝ) : S σ z = -z^2 - log σ - log (1+z^2) := by
  simp only [S,score,jac,Gandh.shape,Gandh.base,ite_true,one_mul,zero_mul,exp_zero,← sq]
  rw [log_mul (by positivity) (by positivity),log_mul hs.ne' (exp_pos _).ne',log_exp]
  ring

theorem geometry (z w : ℝ) :
    |exp (z^2/2) * z - exp (w^2/2) * w| <
      exp (z^2/2) * exp (w^2/2) * sqrt (1+z^2) * sqrt (1+w^2) := by
  let E := exp (z^2/2)
  let G := exp (w^2/2)
  have he : 1 ≤ E := one_le_exp_iff.mpr (by positivity)
  have hg : 1 ≤ G := one_le_exp_iff.mpr (by positivity)
  have he' : 0 < E := zero_lt_one.trans_le he
  have hg' : 0 < G := zero_lt_one.trans_le hg
  have hh : |z| + |w| ≤ sqrt (1+z^2) * sqrt (1+w^2) := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow,sq_sqrt (by positivity),sq_sqrt (by positivity),add_sq,sq_abs,sq_abs]
    have hv := sq_nonneg (1 - |z| * |w|)
    rw [sub_sq,mul_pow,sq_abs,sq_abs] at hv
    linarith
  have hu := abs_sub (E*z) (G*w)
  rw [abs_mul,abs_mul,abs_of_pos he',abs_of_pos hg'] at hu
  rw [mul_assoc (_ * _) (sqrt _) (sqrt _)]
  refine hu.trans_lt ?_
  by_cases h : z = 0 ∨ w = 0
  · have hs : |z| + |w| < sqrt (1+z^2) * sqrt (1+w^2) := by
      rcases h with rfl|rfl
      · simp only [abs_zero,zero_add,zero_pow (by decide : 2 ≠ 0),add_zero,sqrt_one,one_mul]
        exact (lt_sqrt (abs_nonneg _)).mpr (by rw [sq_abs]; linarith)
      · simp only [abs_zero,add_zero,zero_pow (by decide : 2 ≠ 0),sqrt_one,mul_one]
        exact (lt_sqrt (abs_nonneg _)).mpr (by rw [sq_abs]; linarith)
    have hz := le_mul_of_one_le_right (mul_nonneg he'.le (abs_nonneg z)) hg
    have hw := le_mul_of_one_le_left (mul_nonneg hg'.le (abs_nonneg w)) he
    change _ < E * G * _
    exact lt_of_le_of_lt (by linarith only [hz,hw]) (mul_lt_mul_of_pos_left hs (mul_pos he' hg'))
  · obtain ⟨hz,hw⟩ := not_or.mp h
    have hg'' : 1 < G := one_lt_exp_iff.mpr (by positivity)
    have h1 := lt_mul_of_one_lt_right (mul_pos he' (abs_pos.mpr hz)) hg''
    have h2 := le_mul_of_one_le_left (mul_nonneg hg'.le (abs_nonneg w)) he
    change _ < E * G * _
    exact lt_of_lt_of_le (by linarith only [h1,h2])
      (mul_le_mul_of_nonneg_left hh (mul_pos he' hg').le)

theorem pair_strict (hs : 0 < σ) (hz : F m σ z = t) (hw : F m σ w = y) (hn : y ≠ t) :
    S σ z + S σ w < -(2 * log |y - t|) := by
  have hf : |y - t| = σ * |exp (z^2/2) * z - exp (w^2/2) * w| := by
    rw [abs_sub_comm,← hz,← hw,form,form,add_sub_add_left_eq_sub,
      mul_assoc σ,mul_assoc σ,← mul_sub,abs_mul,abs_of_pos hs]
  have hg := log_lt_log (abs_pos.mpr (sub_ne_zero.mpr hn))
    (hf.trans_lt (mul_lt_mul_of_pos_left (geometry z w) hs))
  rw [log_mul hs.ne' (by positivity),log_mul (by positivity) (by positivity),
    log_mul (by positivity) (by positivity),log_mul (by positivity) (by positivity),
    log_exp,log_exp,log_sqrt (by positivity),log_sqrt (by positivity)] at hg
  rw [log_form hs,log_form hs]
  linarith

def latent (m σ y : ℝ) := Function.invFun (F m σ) y

theorem eval (hs : 0 < σ) (m y : ℝ) : F m σ (latent m σ y) = y := by
  have h : Function.Surjective (F m σ) := fun x ↦
    (GandhConsistency.transport 0 one_pos).surj (p := !₂[m,σ]) hs x
  exact Function.rightInverse_invFun h y

theorem unique (hs : 0 < σ) (hz : F m σ z = y) : latent m σ y = z :=
  (Gandh.increasing 0 m hs zero_le_one).injective ((eval hs m y).trans hz.symm)

theorem zero (hs : 0 < σ) (m : ℝ) : latent m σ m = 0 :=
  unique hs (by simp [form])

theorem latent_grows (hn : y ≠ t) :
    Tendsto (fun σ ↦ (latent t σ y)^2) (𝓝[>] 0) atTop := by
  refine tendsto_atTop.mpr fun b ↦ ?_
  let B := exp (b/2) * (|b|+1)
  have hB : 0 < B := by unfold B; positivity
  filter_upwards [self_mem_nhdsWithin,
    mem_nhdsWithin_of_mem_nhds (gt_mem_nhds (div_pos (abs_pos.mpr (sub_ne_zero.mpr hn)) hB))]
    with σ hs he
  have hs' : 0 < σ := hs
  let z := latent t σ y
  by_contra! h
  change z^2 < b at h
  have hz : |z| ≤ |b|+1 := by nlinarith [sq_abs z,sq_nonneg (|z|-1),le_abs_self b]
  have ht : |y-t| = σ * (exp (z^2/2) * |z|) := by
    have hv : F t σ z = y := eval hs' t y
    rw [← hv,form,add_sub_cancel_left,abs_mul,abs_of_pos (by positivity),mul_assoc]
  have hlt : σ * B < |y-t| := (lt_div_iff₀ hB).mp he
  refine hlt.not_ge (ht.trans_le ?_)
  unfold B
  gcongr

theorem pair_limit (hn : y ≠ t) :
    Tendsto (fun σ ↦ S σ (latent t σ t) + S σ (latent t σ y)) (𝓝[>] 0)
      (𝓝 (-(2 * log |y - t|))) := by
  have hu := tendsto_inv_atTop_zero.comp (latent_grows hn)
  have he := ((hu.const_add 1).log (by norm_num)).const_sub (-(2 * log |y - t|))
  rw [add_zero,log_one,sub_zero] at he
  apply he.congr'
  filter_upwards [self_mem_nhdsWithin,(latent_grows hn).eventually (eventually_gt_atTop 0)]
    with σ hs hz
  have hs' : 0 < σ := hs
  let z := latent t σ y
  have hv : F t σ z = y := eval hs' t y
  have hz' : 0 < z^2 := hz
  have hnz : z ≠ 0 := by intro h; simp [h] at hz'
  have ht : |y-t| = σ * exp (z^2/2) * |z| := by
    rw [← hv,form,add_sub_cancel_left,abs_mul,abs_of_pos (by positivity)]
  have hd : log |y-t| = log σ + z^2/2 + log |z| := by
    rw [ht,log_mul (by positivity) (abs_pos.mpr hnz).ne',log_mul hs'.ne' (exp_pos _).ne',log_exp]
  have hlog : log (1 + (z^2)⁻¹) = log (1+z^2) - 2 * log |z| := by
    have heq : 1 + (z^2)⁻¹ = (1+z^2)/|z|^2 := by rw [sq_abs]; field_simp; ring
    rw [heq,log_div (by positivity) (by positivity),log_pow]
    norm_num
  change -(2 * log |y - t|) - log (1 + (z^2)⁻¹) = S σ (latent t σ t) + S σ z
  rw [zero hs',log_form hs',log_form hs',hd,hlog]
  norm_num
  ring

def rest (x : Fin n → ℝ) (t : ℝ) := Finset.univ.filter fun i ↦ x i ≠ t

theorem rest_card (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t) :
    (n : ℝ) = 2 * (rest x t).card := by
  have h : GandhSections.atMedian x t + (rest x t).card = n := by
    unfold GandhSections.atMedian rest
    rw [← Finset.sum_boole]
    rw [← Finset.sum_add_distrib]
    convert Finset.sum_const (s := Finset.univ (α := Fin n)) (1:ℝ) using 1
    · apply Finset.sum_congr rfl
      intro i _
      by_cases hi : x i = t <;> simp [hi]
    · simp
  linarith

theorem sum_pairs (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t)
    (f : ℝ → ℝ) : (∑ i, f (x i)) = ∑ i ∈ rest x t, (f t + f (x i)) := by
  have hs : (∑ i, (f (x i) - f t)) = ∑ i ∈ rest x t, (f (x i) - f t) := by
    unfold rest
    rw [Finset.sum_filter]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    by_cases hi : x i = t <;> simp [hi]
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, Finset.sum_const, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, nsmul_eq_mul, rest_card he] at hs
  rw [Finset.sum_add_distrib, Finset.sum_const, nsmul_eq_mul]
  linarith

def bound (x : Fin n → ℝ) (t : ℝ) := ∑ i ∈ rest x t, -(2 * log |x i - t|)

def sum (x : Fin n → ℝ) (m σ : ℝ) := ∑ i, S σ (latent m σ (x i))

theorem strict (hn : 0 < n) (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t)
    (m : ℝ) (hs : 0 < σ) : sum x m σ < bound x t := by
  have hr : (rest x t).Nonempty := by
    by_contra! h
    have hu := rest_card he
    simp [h,hn.ne'] at hu
  unfold sum bound
  rw [sum_pairs he (fun y ↦ S σ (latent m σ y))]
  exact Finset.sum_lt_sum_of_nonempty hr fun i hi ↦
    pair_strict hs (eval hs m t) (eval hs m (x i)) (Finset.mem_filter.mp hi).2

theorem approach (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t) :
    Tendsto (sum x t) (𝓝[>] 0) (𝓝 (bound x t)) := by
  have hf (σ : ℝ) := sum_pairs he (fun y ↦ S σ (latent t σ y))
  apply Tendsto.congr (f₁ := fun σ ↦ ∑ i ∈ rest x t,
    (S σ (latent t σ t) + S σ (latent t σ (x i)))) (fun σ ↦ (hf σ).symm)
  exact tendsto_finsetSum _ fun i hi ↦ pair_limit (Finset.mem_filter.mp hi).2

theorem no_max (hn : 0 < n) (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t)
    {H : Holds} (hc : ∀ s > 0, H t s 0 1) (hf : ∀ u s a b, H u s a b → a = 0 ∧ b = 1) :
    ¬ ∃ v, IsGreatest (values Gandh.shape x H) v := by
  rintro ⟨v,⟨u,s,a,b,z,h,hs,_,hz,_,rfl⟩,hmax⟩
  obtain ⟨rfl,rfl⟩ := hf _ _ _ _ h
  have hv : (∑ i, score (Gandh.shape 0) s 1 (z i)) = sum x u s := by
    unfold sum
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [unique hs (show F u s (z i) = x i from hz i)]
    rfl
  have hu := (approach he).eventually (lt_mem_nhds (strict hn he u hs))
  obtain ⟨r,hr',hr⟩ := (hu.and self_mem_nhdsWithin).exists
  have hpos : 0 < r := hr
  apply hr'.not_ge
  rw [← hv]
  exact hmax ⟨t,r,0,1,fun i ↦ latent t r (x i),hc r hpos,hpos,zero_le_one,
    fun i ↦ eval hpos t (x i),fun _ ↦ (Gandh.regular 0).positive hpos zero_le_one _,rfl⟩

theorem scale_only (hn : 0 < n)
    (he : GandhSections.atMedian x t = n - GandhSections.atMedian x t) :
    ¬ ∃ v, IsGreatest (values Gandh.shape x fun m _ a b ↦ a = 0 ∧ b = 1 ∧ m = t) v :=
  no_max hn he (fun _ _ ↦ ⟨rfl,rfl,rfl⟩) (fun _ _ _ _ h ↦ ⟨h.1,h.2.1⟩)

theorem joint (hn : 0 < n) {j : Fin n} (he : mult x j = n - mult x j) :
    ¬ ∃ v, IsGreatest (values Gandh.shape x fun _ _ a b ↦ a = 0 ∧ b = 1) v :=
  no_max (t := x j) hn he (fun _ _ ↦ ⟨rfl,rfl⟩) (fun _ _ _ _ h ↦ h)

end
end Asymptotics.GandhHalf
end
