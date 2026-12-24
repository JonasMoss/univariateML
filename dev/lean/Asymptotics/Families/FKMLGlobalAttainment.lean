module

public import Asymptotics.Families.FKMLGlobalSelector
public import Asymptotics.Families.FKMLGlobalRadial
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global attainment on a distinct FKML sample

A positive product level forces some density value above a fixed threshold,
bounding both location and scale from above. All observations except the
one nearest to the fitted location force factors of order at most the scale
as that scale tends to zero. Three observations suffice for decay.

## Deviations

The deterministic conclusion assumes pairwise distinct observations and
sample size at least three. It gives existence without uniqueness.
-/

public section

open Set MeasureTheory
namespace Asymptotics.FKMLGlobal
open FKMLFractional

variable {n : ℕ} {q : Chart} {d ε : ℝ}

private theorem separated (hn : 3 ≤ n) {x : Fin n → ℝ} (hx : Function.Injective x) :
    ∃ d > 0, ∀ i j, i ≠ j → 2*d ≤ |x i - x j| := by
  classical
  let : NeZero n := ⟨by omega⟩
  let f (ij : Fin n × Fin n) := if ij.1 = ij.2 then (1 : ℝ) else |x ij.1 - x ij.2|
  obtain ⟨k,_,hk⟩ := Finset.univ.exists_min_image f Finset.univ_nonempty
  have hf : 0 < f k := by
    unfold f
    split
    · exact one_pos
    · rename_i h
      exact abs_pos.mpr (sub_ne_zero.mpr (hx.ne h))
  refine ⟨f k/2,half_pos hf,fun i j h ↦ ?_⟩
  rw [mul_div_cancel₀ _ (by norm_num : (2:ℝ) ≠ 0)]
  simpa only [f,ite_eq_right h] using hk (i,j) (Finset.mem_univ _)

private theorem away (hq : q ∈ domain) {x : ℝ} (hd : 0 < d) (h : d ≤ |x - q.1.1|) :
    density x q ≤ (33/d^2) * q.1.2 := by
  have hs := hq.1
  refine (density_radial hq x).trans ?_
  have hh := pow_le_pow_left₀ hd.le h 2
  rw [sq_abs] at hh
  field_simp
  nlinarith [sq_nonneg q.1.2]

private theorem small_bound (hn : 3 ≤ n) (x : Fin n → ℝ)
    (hd : 0 < d) (hsep : ∀ i j, i ≠ j → 2 * d ≤ |x i - x j|)
    (hq : q ∈ domain) (hs : q.1.2 ≤ 1) :
    ∏ i, density (x i) q ≤ (33/d^2)^(n-1) * q.1.2 := by
  classical
  let : NeZero n := ⟨by omega⟩
  obtain ⟨i,hi,hmin⟩ := Finset.univ.exists_min_image
    (fun i : Fin n ↦ |x i - q.1.1|) Finset.univ_nonempty
  have haway (j : Fin n) (hj : j ∈ Finset.univ.erase i) :
      density (x j) q ≤ (33/d^2)*q.1.2 := by
    apply away hq hd
    have h := abs_sub_le (x j) q.1.1 (x i)
    rw [abs_sub_comm q.1.1] at h
    linarith only [h,hmin j (Finset.mem_univ _),hsep j i (Finset.mem_erase.mp hj).1]
  rw [← Finset.mul_prod_erase _ _ hi]
  have h0 := hq.1
  refine (mul_le_mul (density_scale hq _) (Finset.prod_le_prod₀
    (fun _ _ ↦ density_nonneg hq _) haway)
    (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq _) (by positivity)).trans ?_
  rw [Finset.prod_const,Finset.card_erase_of_mem hi,Finset.card_univ,Fintype.card_fin,mul_pow]
  have he : q.1.2 ^ (n-1) ≤ q.1.2^2 :=
    pow_le_pow_of_le_one h0.le hs (by omega)
  calc
    _ ≤ q.1.2⁻¹ * ((33/d^2)^(n-1)*q.1.2^2) := by gcongr
    _ = _ := by field_simp

private theorem bounded_point {x c : ℝ} (hq : q ∈ domain)
    (hc : 0 < c) (h : c ≤ density x q) :
    q.1.2 ≤ 33/c ∧ |x - q.1.1| ≤ 33/c := by
  have hs := hq.1
  have hr := (le_div_iff₀ (by positivity)).mp (h.trans (density_radial hq x))
  rw [mul_comm c,← le_div_iff₀ hc] at hr
  refine ⟨le_trans ?_ hr,le_trans ?_ hr⟩
  · exact le_mul_of_one_le_right hs.le (le_add_of_nonneg_right (sq_nonneg _))
  · rw [show q.1.2 * (1+((x-q.1.1)/q.1.2)^2) =
      q.1.2 + |x-q.1.1|^2/q.1.2 by rw [sq_abs]; field_simp]
    field_simp
    nlinarith [sq_nonneg (q.1.2 - |x-q.1.1|)]

private theorem level_box (hn : 3 ≤ n) (x : Fin n → ℝ) (hx : Function.Injective x)
    (hε : 0 < ε) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ domain ∧
      ∀ q ∈ domain, ε ≤ ∏ i, density (x i) q → q ∈ K := by
  let : NeZero n := ⟨by omega⟩
  obtain ⟨d,hd,hsep⟩ := separated hn hx
  obtain ⟨j,_,hj⟩ := Finset.univ.exists_max_image (fun i ↦ |x i|) Finset.univ_nonempty
  let c := min 1 ε / 2
  have hc : 0 < c := by unfold c; positivity
  have hc1 : c ≤ 1 := by unfold c; linarith [min_le_left (1:ℝ) ε]
  have hce : c < ε := by unfold c; linarith [min_le_right (1:ℝ) ε]
  let M := |x j| + 33/c
  let m := min 1 (ε / (33/d^2)^(n-1))
  have hm : 0 < m := by unfold m; positivity
  refine ⟨(Icc (-M) M ×ˢ Icc m (33/c)) ×ˢ
      (Icc (-1 : ℝ) 1 ×ˢ Icc (-1 : ℝ) 1),
    (isCompact_Icc.prod isCompact_Icc).prod (isCompact_Icc.prod isCompact_Icc),
    fun q h ↦ ⟨hm.trans_le h.1.2.1,h.2⟩,?_⟩
  intro q hq h
  have hw : ∃ i, c ≤ density (x i) q := by
    by_contra! hbad
    have h1 : ∏ i, density (x i) q ≤ ∏ _ : Fin n, c :=
      Finset.prod_le_prod₀ (fun _ _ ↦ density_nonneg hq _) (fun i _ ↦ (hbad i).le)
    rw [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at h1
    have he := pow_le_pow_of_le_one hc.le hc1 (show 1 ≤ n by omega)
    rw [pow_one] at he
    exact hce.not_ge (h.trans (h1.trans he))
  obtain ⟨i,hi⟩ := hw
  obtain ⟨hs,hl⟩ := bounded_point hq hc hi
  refine ⟨⟨?_,⟨?_,hs⟩⟩,hq.2⟩
  · apply abs_le.mp
    have he := abs_sub (x i) (x i-q.1.1)
    rw [sub_sub_cancel] at he
    exact he.trans (add_le_add (hj i (Finset.mem_univ _)) hl)
  · rcases le_total q.1.2 1 with h1 | h1
    · refine (min_le_right _ _).trans ((div_le_iff₀ (by positivity)).mpr ?_)
      rw [mul_comm]
      exact h.trans (small_bound hn x hd hsep hq h1)
    exact (min_le_left _ _).trans h1

/-- A uniform trial strictly contains any finite sample. -/
theorem positive_product (x : Fin n → ℝ) :
    ∃ q ∈ domain, 0 < ∏ i, density (x i) q := by
  let s := (∑ i, |x i|) + 1
  have hs : 0 < s := by unfold s; positivity
  let q : Chart := ((0,s),1,1)
  have hq : q ∈ domain := by norm_num [domain,q,hs]
  refine ⟨q,hq,Finset.prod_pos fun i _ ↦ ?_⟩
  have hx : |x i| < s := by
    have h := Finset.single_le_sum (f := fun j ↦ |x j|)
      (fun j _ ↦ abs_nonneg _) (Finset.mem_univ i)
    exact h.trans_lt (lt_add_one _)
  let u := (x i + s) / (2 * s)
  have hu : u ∈ Ioo (0 : ℝ) 1 := by
    obtain ⟨hl,hr⟩ := abs_lt.mp hx
    exact ⟨div_pos (by linarith) (by positivity),
      (div_lt_iff₀ (by positivity : 0 < 2 * s)).mpr (by linarith)⟩
  have he : physical q u = x i := by
    norm_num [physical,q,tail,u]
    field_simp
    ring
  rw [← he,density_on hq hu]
  exact weight_pos hq hu

/-- Every injective sample of size at least three admits a global FKML product maximizer. -/
theorem product_attainment (hn : 3 ≤ n) (x : Fin n → ℝ) (hx : Function.Injective x) :
    ∃ q ∈ domain, IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain q := by
  let F := fun z ↦ ∏ i, density (x i) z
  obtain ⟨z,hz,hpos⟩ := positive_product x
  obtain ⟨K,hk,hs,hcover⟩ := level_box hn x hx hpos
  have hz' : z ∈ K := hcover z hz le_rfl
  obtain ⟨a,_,hm⟩ := exists_compact_rule hk ⟨z,hz'⟩ hs n
  refine ⟨a x,hs (hm x).1,isMaxOn_iff.mpr fun q hq ↦ ?_⟩
  rcases le_total (F z) (F q) with he | he
  · exact (hm x).2 (hcover q hq he)
  exact he.trans ((hm x).2 hz')

/-- The extended total log likelihood attains its global maximum at every
sample path with at least three observations and no ties. -/
theorem distinct_attainment {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
    (s : IIDSample P ν) (hn : 3 ≤ n) (w : Ω)
    (hx : Function.Injective (fun i : Fin n ↦ s.obs i w)) :
    ∃ q ∈ domain, IsMaxOn (extendedTotal s logE n w) domain q := by
  let x := fun i : Fin n ↦ s.obs i w
  obtain ⟨q,hq,hm⟩ := product_attainment hn x hx
  have hl : extendedTotal s logE n w = fun z ↦ ∑ i, logE (x i) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (s.obs i w) z) n).symm
  rw [hl]
  exact ⟨q,hq,(max_log_iff Subset.rfl hq x).mpr hm⟩

end Asymptotics.FKMLGlobal
