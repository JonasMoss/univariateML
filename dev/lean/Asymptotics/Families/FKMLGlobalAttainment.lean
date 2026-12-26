module

public import Asymptotics.Families.FKMLGlobalSelector
public import Asymptotics.Families.FKMLGlobalRadial
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global attainment for FKML samples with ties

A positive product level forces some density value above a fixed threshold,
bounding both location and scale from above. All observations except the
group nearest to the fitted location force factors of order at most the scale
as that scale tends to zero. Strict sub-half multiplicities suffice for decay.

## Deviations

Closed restrictions require a positive trial. The strict majority witness uses two free
shapes. The companion FKMLHalf module treats all-free half ties.
General shape-restricted escapes are outside this argument.
No uniqueness claim is made.
-/

public section

open Set MeasureTheory
namespace Asymptotics.FKMLGlobal
open FKMLFractional

variable {n : ℕ} {q : Chart} {d ε : ℝ}

private theorem separated (hn : 0 < n) (x : Fin n → ℝ) :
    ∃ d > 0, ∀ i j, x i ≠ x j → 2*d ≤ |x i - x j| := by
  classical
  let : NeZero n := ⟨by omega⟩
  let f (ij : Fin n × Fin n) := if x ij.1 = x ij.2 then (1 : ℝ) else |x ij.1 - x ij.2|
  obtain ⟨k,_,hk⟩ := Finset.univ.exists_min_image f Finset.univ_nonempty
  have hf : 0 < f k := by
    unfold f
    split
    · exact one_pos
    · rename_i h
      exact abs_pos.mpr (sub_ne_zero.mpr h)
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

open Classical in
/-- No value occurs in half or more of the sample. -/
@[expose] def Subhalf (x : Fin n → ℝ) : Prop :=
  ∀ i, 2 * (Finset.univ.filter fun j ↦ x j = x i).card < n

open Classical in
private theorem small_bound (hn : 0 < n) (x : Fin n → ℝ) (e : ℕ)
    (hx : ∀ i, 2 * (Finset.univ.filter fun j ↦ x j = x i).card + e ≤ n)
    (hd : 0 < d) (hsep : ∀ i j, x i ≠ x j → 2 * d ≤ |x i - x j|)
    (hq : q ∈ domain) (hs : q.1.2 ≤ 1) :
    ∏ i, density (x i) q ≤ (max 1 (33/d^2))^n * q.1.2 ^ e := by
  classical
  let : NeZero n := ⟨by omega⟩
  obtain ⟨i,_,hmin⟩ := Finset.univ.exists_min_image
    (fun i : Fin n ↦ |x i - q.1.1|) Finset.univ_nonempty
  let S := Finset.univ.filter fun j ↦ x j = x i
  let C := max 1 (33/d^2)
  have hc : 1 ≤ C := le_max_left _ _
  have h0 := hq.1
  have haway (j : Fin n) (hj : j ∈ Sᶜ) : density (x j) q ≤ C*q.1.2 := by
    have hne : x j ≠ x i := by simpa [S] using hj
    refine (away hq hd ?_).trans (mul_le_mul_of_nonneg_right (le_max_right _ _) h0.le)
    have h := abs_sub_le (x j) q.1.1 (x i)
    rw [abs_sub_comm q.1.1] at h
    linarith only [h,hmin j (Finset.mem_univ _),hsep j i hne]
  have hk : 2*S.card + e ≤ n := hx i
  rw [← Finset.prod_mul_prod_compl S]
  refine (mul_le_mul (Finset.prod_le_prod₀ (fun _ _ ↦ density_nonneg hq _)
    (fun j _ ↦ density_scale hq (x j))) (Finset.prod_le_prod₀
    (fun _ _ ↦ density_nonneg hq _) haway)
    (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq _) (by positivity)).trans ?_
  rw [Finset.prod_const, Finset.prod_const, Finset.card_compl, Fintype.card_fin, mul_pow]
  have he : q.1.2 ^ (n-S.card) ≤ q.1.2^(S.card+e) :=
    pow_le_pow_of_le_one h0.le hs (by omega)
  have hC : C^(n-S.card) ≤ C^n := pow_le_pow_right₀ hc (by omega)
  calc
    _ ≤ q.1.2⁻¹ ^ S.card * (C^n * q.1.2^(S.card+e)) := by gcongr
    _ = _ := by rw [inv_pow, pow_add]; unfold C; field_simp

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

private theorem level_box (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ} (hm : 0 < m)
    (hε : 0 < ε) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ domain ∧
      ∀ q ∈ domain, m ≤ q.1.2 → ε ≤ ∏ i, density (x i) q → q ∈ K := by
  let : NeZero n := ⟨by omega⟩
  obtain ⟨j,_,hj⟩ := Finset.univ.exists_max_image (fun i ↦ |x i|) Finset.univ_nonempty
  let c := min 1 ε / 2
  have hc : 0 < c := by unfold c; positivity
  have hc1 : c ≤ 1 := by unfold c; linarith [min_le_left (1:ℝ) ε]
  have hce : c < ε := by unfold c; linarith [min_le_right (1:ℝ) ε]
  let M := |x j| + 33/c
  refine ⟨(Icc (-M) M ×ˢ Icc m (33/c)) ×ˢ
      (Icc (-1 : ℝ) 1 ×ˢ Icc (-1 : ℝ) 1),
    (isCompact_Icc.prod isCompact_Icc).prod (isCompact_Icc.prod isCompact_Icc),
    fun q h ↦ ⟨hm.trans_le h.1.2.1,h.2⟩,?_⟩
  intro q hq hscale h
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
  refine ⟨⟨?_,⟨hscale,hs⟩⟩,hq.2⟩
  · apply abs_le.mp
    have he := abs_sub (x i) (x i-q.1.1)
    rw [sub_sub_cancel] at he
    exact he.trans (add_le_add (hj i (Finset.mem_univ _)) hl)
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

/-- Closed constraints can encode any held coordinates. Only the competitive
level of one positive witness needs to be bounded away from scale zero. -/
theorem restricted_attainment (hn : 0 < n) (x : Fin n → ℝ)
    {C : Set Chart} (hc : IsClosed C) {z : Chart} (hz : z ∈ domain ∩ C)
    (hpos : 0 < ∏ i, density (x i) z) {m : ℝ} (hm : 0 < m)
    (hscale : ∀ q ∈ domain ∩ C, (∏ i, density (x i) z) ≤ ∏ i, density (x i) q →
      m ≤ q.1.2) :
    ∃ q ∈ domain ∩ C, 0 < ∏ i, density (x i) q ∧
      IsMaxOn (fun r ↦ ∏ i, density (x i) r) (domain ∩ C) q := by
  let F := fun r ↦ ∏ i, density (x i) r
  obtain ⟨K,hk,hs,hcover⟩ := level_box hn x hm hpos
  have hz' : z ∈ K ∩ C := ⟨hcover z hz.1 (hscale z hz le_rfl) le_rfl,hz.2⟩
  obtain ⟨a,_,ha⟩ := exists_compact_rule (hk.inter_right hc) ⟨z,hz'⟩
    (fun _ h ↦ hs h.1) n
  refine ⟨a x,⟨hs (ha x).1.1,(ha x).1.2⟩,hpos.trans_le ((ha x).2 hz'),
    isMaxOn_iff.mpr fun q hq ↦ ?_⟩
  rcases le_total (F z) (F q) with he | he
  · exact (ha x).2 ⟨hcover q hq.1 (hscale q hq he) he,hq.2⟩
  exact he.trans ((ha x).2 hz')

/-- At fixed positive scale, feasibility suffices even for a constant sample. -/
theorem fixed_scale_iff (hn : 0 < n) (x : Fin n → ℝ)
    {C : Set Chart} (hc : IsClosed C) {s : ℝ} (hs : ∀ q ∈ C, q.1.2 = s) :
    (∃ q ∈ domain ∩ C, 0 < ∏ i, density (x i) q ∧
      IsMaxOn (fun r ↦ ∏ i, density (x i) r) (domain ∩ C) q) ↔
    ∃ q ∈ domain ∩ C, 0 < ∏ i, density (x i) q := by
  constructor
  · rintro ⟨q,hq,h,_⟩
    exact ⟨q,hq,h⟩
  rintro ⟨z,hz,hpos⟩
  exact restricted_attainment hn x hc hz hpos hz.1.1
    (fun q hq _ ↦ le_of_eq ((hs z hz.2).trans (hs q hq.2).symm))

theorem subhalf_restricted (hn : 0 < n) (x : Fin n → ℝ) (hx : Subhalf x)
    {C : Set Chart} (hc : IsClosed C) {z : Chart} (hz : z ∈ domain ∩ C)
    (hpos : 0 < ∏ i, density (x i) z) :
    ∃ q ∈ domain ∩ C, 0 < ∏ i, density (x i) q ∧
      IsMaxOn (fun r ↦ ∏ i, density (x i) r) (domain ∩ C) q := by
  obtain ⟨d,hd,hsep⟩ := separated hn x
  let m := min 1 ((∏ i, density (x i) z) / (max 1 (33/d^2))^n)
  have hm : 0 < m := by unfold m; positivity
  apply restricted_attainment hn x hc hz hpos hm
  intro q hq h
  rcases le_total q.1.2 1 with h1 | h1
  · refine (min_le_right _ _).trans ((div_le_iff₀ (by positivity)).mpr ?_)
    rw [mul_comm]
    exact h.trans (by simpa using small_bound hn x 1 hx hd hsep hq.1 h1)
  exact (min_le_left _ _).trans h1

theorem subhalf_attainment (hn : 0 < n) (x : Fin n → ℝ) (hx : Subhalf x) :
    ∃ q ∈ domain, IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain q := by
  obtain ⟨z,hz,hpos⟩ := positive_product x
  obtain ⟨q,hq,_,hm⟩ := subhalf_restricted hn x hx isClosed_univ ⟨hz,mem_univ _⟩ hpos
  exact ⟨q,hq.1,by simpa using hm⟩

theorem subhalf_of_injective (hn : 3 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) : Subhalf x := by
  intro i
  classical
  have h : (Finset.univ.filter fun j ↦ x j = x i) = {i} := by
    ext j
    simp [hx.eq_iff]
  rw [h, Finset.card_singleton]
  omega

/-- Every injective sample of size at least three admits a global FKML product maximizer. -/
theorem product_attainment (hn : 3 ≤ n) (x : Fin n → ℝ) (hx : Function.Injective x) :
    ∃ q ∈ domain, IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain q := by
  exact subhalf_attainment (by omega) x (subhalf_of_injective hn hx)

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

/-- At shapes (−1,−1) the standardized quantile is a difference of reciprocals. -/
private theorem heavy_quantile (t s u : ℝ) :
    physical ((t,s),-1,-1) u = t + s * ((1-u)⁻¹ - u⁻¹) := by
  norm_num [physical,tail,Real.rpow_neg_one]
  ring_nf
  simp

private theorem heavy_lower {t s x D : ℝ} (hs : 0 < s) (hs1 : s ≤ 1)
    (hd : |x - t| ≤ D) :
    (2*(D+3)^2)⁻¹ * s ≤ density x ((t,s),-1,-1) := by
  have hD := (abs_nonneg _).trans hd
  let q : Chart := ((t,s),-1,-1)
  have hq : q ∈ domain := by norm_num [domain,q,hs]
  let v := s/(D+3)
  have hv : 0 < v := by unfold v; positivity
  have hv2 : v < 1/2 := (div_lt_iff₀ (by positivity : 0 < D+3)).mpr (by linarith)
  have h1 : s * v⁻¹ = D+3 := by unfold v; field_simp
  have h2 : s * (1-v)⁻¹ ≤ 2 := by
    rw [← div_eq_mul_inv, div_le_iff₀ (by linarith : 0 < 1-v)]
    linarith
  have hsub : Icc v (1-v) ⊆ Ioo (0:ℝ) 1 :=
    fun _ h ↦ ⟨hv.trans_le h.1,h.2.trans_lt (by linarith)⟩
  have hc : ContinuousOn (physical q) (Icc v (1-v)) :=
    fun u hu ↦ (physical_deriv q (hsub hu)).continuousAt.continuousWithinAt
  obtain ⟨u,hu,he⟩ := intermediate_value_Icc (by linarith : v ≤ 1-v) hc
    (show x ∈ Icc (physical q v) (physical q (1-v)) by
      obtain ⟨hl,hr⟩ := abs_le.mp hd
      unfold q
      rw [heavy_quantile,heavy_quantile,sub_sub_cancel]
      constructor <;> linarith)
  have hu0 := (hsub hu).1
  have hu1 := sub_pos.mpr (hsub hu).2
  have hbound (w : ℝ) (hw : v ≤ w) : w ^ ((-1:ℝ)-1) ≤ (v^2)⁻¹ := by
    rw [show (-1:ℝ)-1 = -((2:ℕ):ℝ) by norm_num, Real.rpow_neg (hv.le.trans hw),
      Real.rpow_natCast]
    have hw0 := hv.trans_le hw
    exact (inv_le_inv₀ (by positivity) (by positivity)).mpr (by gcongr)
  change _ ≤ density x q
  rw [← he,density_on hq (hsub hu)]
  change _ ≤ (s * (u ^ ((-1:ℝ)-1) + (1-u) ^ ((-1:ℝ)-1)))⁻¹
  calc
    _ = (s * ((v^2)⁻¹ + (v^2)⁻¹))⁻¹ := by unfold v; field_simp; ring
    _ ≤ _ := by
      apply (inv_le_inv₀ (by positivity) (by positivity)).mpr
      exact mul_le_mul_of_nonneg_left (add_le_add (hbound u hu.1)
        (hbound (1-u) (by linarith [hu.2]))) hs.le

private theorem heavy_center (t : ℝ) {s : ℝ} (hs : 0 < s) :
    density t ((t,s),-1,-1) = (8*s)⁻¹ := by
  have hq : ((t,s),-1,-1) ∈ domain := by norm_num [domain,hs]
  have h := density_on hq (show (1:ℝ)/2 ∈ Ioo 0 1 by constructor <;> norm_num)
  rw [heavy_quantile] at h
  norm_num [weight,show (-1:ℝ)-1 = -((2:ℕ):ℝ) by norm_num] at h
  rw [h]
  ring_nf

open Classical in
/-- Collapse at a strict majority gives arbitrarily high likelihood. The
witnesses also apply when location is held at the majority value. -/
theorem majority_unbounded (x : Fin n → ℝ) (t : ℝ)
    (hx : n < 2 * (Finset.univ.filter fun j ↦ x j = t).card) (M : ℝ) :
    ∃ s : ℝ, 0 < s ∧ M < ∏ i, density (x i) ((t,s),-1,-1) := by
  classical
  let S := Finset.univ.filter fun j ↦ x j = t
  have hk : n < 2*S.card := hx
  let D := ∑ i, |x i - t|
  have hd : 0 ≤ D := by unfold D; positivity
  let c := (2*(D+3)^2)⁻¹
  have hc : 0 < c := by unfold c; positivity
  let A := (8:ℝ)⁻¹ ^ S.card * c ^ Sᶜ.card
  have ha : 0 < A := by unfold A; positivity
  let s := min 1 (A / (|M|+1))
  have hs : 0 < s := by unfold s; positivity
  have hs1 : s ≤ 1 := min_le_left _ _
  have hM : M < A/s := by
    have h : s * (|M|+1) ≤ A := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    rw [lt_div_iff₀ hs]
    nlinarith [mul_le_mul_of_nonneg_left (le_abs_self M) hs.le]
  refine ⟨s,hs,hM.trans_le ?_⟩
  have hnear (j : Fin n) (hj : j ∈ S) : (8*s)⁻¹ ≤ density (x j) ((t,s),-1,-1) := by
    rw [(Finset.mem_filter.mp hj).2,heavy_center t hs]
  have hfar (j : Fin n) (_ : j ∈ Sᶜ) : c*s ≤ density (x j) ((t,s),-1,-1) :=
    heavy_lower hs hs1 (Finset.single_le_sum (f := fun i ↦ |x i-t|)
      (fun _ _ ↦ abs_nonneg _) (Finset.mem_univ j))
  have hq : ((t,s),-1,-1) ∈ domain := by norm_num [domain,hs]
  rw [← Finset.prod_mul_prod_compl S]
  refine le_trans ?_ (mul_le_mul (Finset.prod_le_prod₀ (fun _ _ ↦ by positivity) hnear)
    (Finset.prod_le_prod₀ (fun _ _ ↦ by positivity) hfar)
    (by positivity) (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq _))
  rw [Finset.prod_const,Finset.prod_const,mul_inv,mul_pow,mul_pow]
  have hcard : Sᶜ.card + 1 ≤ S.card := by
    rw [Finset.card_compl,Fintype.card_fin]
    omega
  have he := pow_le_pow_of_le_one hs.le hs1 hcard
  rw [pow_succ] at he
  calc
    A/s = (8:ℝ)⁻¹ ^ S.card * (s⁻¹)^S.card * (c^Sᶜ.card * (s^S.card / s)) := by
      unfold A
      rw [inv_pow]
      field_simp
      rw [← mul_pow,one_div,inv_mul_cancel₀ hs.ne',one_pow]
    _ ≤ _ := by
      have h : s^S.card / s ≤ s^Sᶜ.card := (div_le_iff₀ hs).mpr he
      gcongr

open Classical in
/-- Away from exact half ties this is a necessary and sufficient condition
for an all-free global maximum, including all odd sample sizes. -/
theorem attainment_iff_of_no_half (hn : 0 < n) (x : Fin n → ℝ)
    (hh : ∀ i, 2 * (Finset.univ.filter fun j ↦ x j = x i).card ≠ n) :
    (∃ q ∈ domain, IsMaxOn (fun z ↦ ∏ i, density (x i) z) domain q) ↔ Subhalf x := by
  refine ⟨?_,subhalf_attainment hn x⟩
  rintro ⟨q,_,hm⟩ i
  by_contra! h
  obtain ⟨s,hs,hgt⟩ := majority_unbounded x (x i) (lt_of_le_of_ne h (hh i).symm)
    (∏ j, density (x j) q)
  exact hgt.not_ge (hm (show ((x i,s),-1,-1) ∈ domain by norm_num [domain,hs]))

open Classical in
/-- The all-free likelihood is bounded exactly when there is no strict
majority. This includes exact half ties regardless of attainment. -/
theorem bounded_iff (hn : 0 < n) (x : Fin n → ℝ) :
    BddAbove ((fun q ↦ ∏ i, density (x i) q) '' domain) ↔
      ∀ i, 2 * (Finset.univ.filter fun j ↦ x j = x i).card ≤ n := by
  constructor
  · rintro ⟨M,hM⟩ i
    by_contra! h
    obtain ⟨s,hs,hgt⟩ := majority_unbounded x (x i) h M
    exact hgt.not_ge (hM ⟨((x i,s),-1,-1),by norm_num [domain,hs],rfl⟩)
  intro hx
  obtain ⟨d,hd,hsep⟩ := separated hn x
  refine ⟨(max 1 (33/d^2))^n,?_⟩
  rintro _ ⟨q,hq,rfl⟩
  rcases le_total q.1.2 1 with hs | hs
  · simpa using small_bound hn x 0 hx hd hsep hq hs
  apply le_trans _ (one_le_pow₀ (le_max_left (1:ℝ) (33/d^2)) (n := n))
  calc
    _ ≤ ∏ _ : Fin n, (1 : ℝ) := Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg hq (x i))
      (fun i _ ↦ (density_scale hq (x i)).trans (inv_le_one_of_one_le₀ hs))
    _ = _ := by simp

end Asymptotics.FKMLGlobal
