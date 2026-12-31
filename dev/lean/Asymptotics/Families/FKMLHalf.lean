module

public import Asymptotics.Families.FKMLGlobalAttainment
import all Asymptotics.Families.FKMLGlobalAttainment
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sharp all-free FKML collapse ceilings

## Deviations
All four coordinates vary over the fitted domain. No algorithm for comparing
a finite witness with a ceiling is assumed.
-/

public section
noncomputable section
open Set Filter Topology Real Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {ι : Type} {L : Ultrafilter ι}
local notation "F" => (L : Filter ι)

private theorem extract {g : ι → ℝ} {a b : ℝ} (h : ∀ᶠ i in F, g i ∈ Icc a b) :
    ∃ v ∈ Icc a b, Tendsto g F (𝓝 v) :=
  isCompact_Icc.ultrafilter_le_nhds' (L.map g) h

-- Rescale the argument by u ↦ u^c to gain the vanishing factor
-- u^(1-c) in the radial estimate, including at limiting shape zero.
private theorem tail_limit {u a : ι → ℝ} {A : ℝ}
    (hu : Tendsto u F (𝓝 0)) (ha : Tendsto a F (𝓝 A))
    (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ a i ∈ Icc (-1 : ℝ) 1)
    (hA : -1 < A) (hA' : A ≤ 0) :
    Tendsto (fun i ↦ tail (a i) (u i) ^ 2 * u i ^ (1 - a i)) F (𝓝 0) := by
  let c := (1 - A) / 2
  have hc : 0 < c := by unfold c; linarith
  have hc1 : 0 < 1 - c := by unfold c; linarith
  have hp := (hu.rpow_const (.inr hc1.le)).const_mul (16 / c ^ 2)
  rw [zero_rpow hc1.ne',mul_zero] at hp
  apply squeeze_zero' _ _ hp
  · filter_upwards [he] with i hi
    have := hi.1.1
    positivity
  filter_upwards [he, ha.eventually (Ioo_mem_nhds (show -c < A by unfold c; linarith)
    (show A < c by linarith))] with i hi hai
  have h := hi.1
  have hv := rpow_pos_of_pos h.1 c
  have hq : a i / c ∈ Icc (-1 : ℝ) 1 :=
    ⟨(le_div_iff₀ hc).mpr (by linarith [hai.1]),(div_le_iff₀ hc).mpr (by linarith [hai.2])⟩
  have heq : tail (a i / c) (u i ^ c) = c * tail (a i) (u i) := by
    by_cases hz : a i = 0
    · simp [tail,hz,log_rpow h.1]
    rw [tail,ite_eq_right (div_ne_zero hz hc.ne'),tail,ite_eq_right hz,← rpow_mul h.1.le,
      mul_div_cancel₀ _ hc.ne']
    field_simp
  have hb := tail_square hq (show u i ^ c ∈ Ioo (0 : ℝ) 1 from
    ⟨hv,rpow_lt_one h.1.le h.2 hc⟩)
  rw [heq,mul_pow,← rpow_mul h.1.le] at hb
  have e := mul_le_mul_of_nonneg_right hb (rpow_pos_of_pos h.1 (1 - a i)).le
  rw [mul_assoc 16,← rpow_add h.1,
    show c * (a i / c - 1) + (1 - a i) = 1 - c by field_simp; ring] at e
  field_simp
  nlinarith only [e]

private theorem shape_tail {u a : ι → ℝ} {A : ℝ}
    (hu : Tendsto u F (𝓝 0)) (ha : Tendsto a F (𝓝 A))
    (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ a i ∈ Icc (-1 : ℝ) 1)
    {y : ι → ℝ} {Y : ℝ} (hy : Tendsto y F (𝓝 Y)) (hY : 0 < Y)
    (hb : ∀ᶠ i in F, y i ≤ tail (a i) (u i) ^ 2 * u i ^ (1 - a i))
    (hA : A ≤ 0) : A = -1 ∧ Y ≤ 1 := by
  have ha0 : -1 ≤ A := ge_of_tendsto ha (he.mono fun i hi ↦ hi.2.1)
  rcases ha0.eq_or_lt with rfl | h
  · refine ⟨rfl,?_⟩
    have hl := (ha.pow 2).mul hy
    have hle : (-1 : ℝ) ^ 2 * Y ≤ 1 := le_of_tendsto hl (by
      filter_upwards [he,hb,ha.eventually (gt_mem_nhds (by norm_num : (-1 : ℝ) < 0))]
        with i hi hi' hn
      have h := hi.1
      refine (mul_le_mul_of_nonneg_left hi' (sq_nonneg _)).trans ?_
      rw [← mul_assoc,← mul_pow,tail,ite_eq_right hn.ne,mul_div_cancel₀ _ hn.ne]
      have hp := one_lt_rpow_of_pos_of_lt_one_of_neg h.1 h.2 hn
      calc
        _ ≤ (u i ^ a i) ^ 2 * u i ^ (1 - a i) :=
          mul_le_mul_of_nonneg_right (by nlinarith) (rpow_pos_of_pos h.1 _).le
        _ = u i ^ (1 + a i) := by rw [← rpow_two,← rpow_mul h.1.le,← rpow_add h.1]; ring_nf
        _ ≤ 1 := rpow_le_one h.1.le h.2.le (by linarith [hi.2.1]))
    norm_num at hle
    exact hle
  exact (hY.not_ge (le_of_tendsto_of_tendsto hy (tail_limit hu ha he h hA) hb)).elim

private theorem pole {u a s d : ι → ℝ} {A D : ℝ}
    (ha : Tendsto a F (𝓝 A)) (hs : Tendsto s F (𝓝 0)) (hd : Tendsto d F (𝓝 D))
    (hD : 0 < D) (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧
      d i ≤ s i * tail (a i) (u i)) :
    Tendsto u F (𝓝 0) ∧ A ≤ 0 := by
  obtain ⟨v,hv,hv'⟩ := extract (L:=L) (g:=u) (a:=0) (b:=1)
    (he.mono fun _ h ↦ Ioo_subset_Icc_self h.1)
  have hnot : ¬ (0 < v ∨ 0 < A) := by
    intro h
    have ht := (tail_continuousAt h).tendsto.comp (ha.prodMk_nhds hv')
    have hle := le_of_tendsto_of_tendsto hd (hs.mul ht) (he.mono fun _ hi ↦ hi.2)
    simp [hD.not_ge] at hle
  push Not at hnot
  exact ⟨hv.1.antisymm hnot.1 ▸ hv',hnot.2⟩

private theorem force {u a s d z : ι → ℝ} {A D Z : ℝ}
    (ha : Tendsto a F (𝓝 A)) (hs : Tendsto s F (𝓝 0)) (hd : Tendsto d F (𝓝 D))
    (hz : Tendsto z F (𝓝 Z)) (hD : 0 < D) (hZ : 0 < Z)
    (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ a i ∈ Icc (-1 : ℝ) 1 ∧
      d i ≤ s i * tail (a i) (u i) ∧ s i ^ 2 * z i ≤ u i ^ (1 - a i)) :
    A = -1 ∧ Z ≤ (D ^ 2)⁻¹ := by
  obtain ⟨hu,hA⟩ := pole ha hs hd hD (u:=u) (he.mono fun _ h ↦ ⟨h.1,h.2.2.1⟩)
  have hb : ∀ᶠ i in F, d i ^ 2 * z i ≤ tail (a i) (u i) ^ 2 * u i ^ (1 - a i) := by
    filter_upwards [he,hd.eventually_const_le hD,hz.eventually_const_le hZ] with i h hi hj
    calc
      _ ≤ (s i * tail (a i) (u i)) ^ 2 * z i := by gcongr; exact h.2.2.1
      _ = tail (a i) (u i) ^ 2 * (s i ^ 2 * z i) := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left h.2.2.2 (sq_nonneg _)
  obtain ⟨e,b⟩ := shape_tail hu ha (he.mono fun _ h ↦ ⟨h.1,h.2.1⟩)
    ((hd.pow 2).mul hz) (by positivity) hb hA
  exact ⟨e,by rw [← one_div, le_div_iff₀ (by positivity),mul_comm]; exact b⟩

variable {q : ι → Chart} {t A B : ℝ}

private theorem remote {x Z : ℝ}
    (hq : ∀ᶠ i in F, q i ∈ domain) (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    (ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 A))
    (hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 B))
    (hx : x ≠ t) (hz : Tendsto (fun i ↦ density x (q i) / (q i).1.2) F (𝓝 Z))
    (hZ : 0 < Z) :
    Z ≤ ((x - t) ^ 2)⁻¹ ∧ (x < t → A = -1) ∧ (t < x → B = -1) := by
  have h : ∀ᶠ i in F, ∃ u ∈ Ioo (0 : ℝ) 1, physical (q i) u = x := by
    have hl := (hm.sub hs).eventually (isOpen_ne.mem_nhds (show t - 0 ≠ x by simpa using hx.symm))
    have hr := (hm.add hs).eventually (isOpen_ne.mem_nhds (show t + 0 ≠ x by simpa using hx.symm))
    filter_upwards [hl,hr,hz.eventually (lt_mem_nhds hZ)] with i l r p
    by_contra h
    have hc : ¬contact (q i) x := by
      rintro (⟨_,e⟩|⟨_,e⟩)
      · exact l e.symm
      · exact r e.symm
    rw [density,dite_eq_right h,ite_eq_right hc] at p
    simp at p
  choose u hu using fun i ↦ show ∃ v : ℝ,
    (∃ w ∈ Ioo (0 : ℝ) 1, physical (q i) w = x) →
      v ∈ Ioo (0 : ℝ) 1 ∧ physical (q i) v = x from by
        by_cases hi : ∃ w ∈ Ioo (0 : ℝ) 1, physical (q i) w = x
        · exact ⟨_,fun _ ↦ hi.choose_spec⟩
        exact ⟨0,fun h ↦ (hi h).elim⟩
  have he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ 1 - u i ∈ Ioo (0 : ℝ) 1 ∧
      physical (q i) (u i) = x ∧ density x (q i) = weight (q i) (u i) := by
    filter_upwards [h,hq] with i hi hqi
    obtain ⟨v,e⟩ := hu i hi
    exact ⟨v,⟨sub_pos.mpr v.2,sub_lt_self _ v.1⟩,e,e ▸ density_on hqi v⟩
  rcases hx.lt_or_gt with l | r
  · have H := force ha hs (hm.sub_const x) hz (sub_pos.mpr l) hZ (u:=u) (by
      filter_upwards [he,hq] with i hi hqi
      obtain ⟨v,w,e,f⟩ := hi
      have h0 := hqi.1
      refine ⟨v,hqi.2.1,?_,?_⟩
      · unfold physical at e
        nlinarith [mul_pos h0 (tail_pos_local (q i).2.2 w)]
      · rw [f]
        have b := (le_div_iff₀ h0).mp (bound_left hqi v)
        field_simp
        nlinarith)
    rw [← neg_sub t x,neg_sq]
    exact ⟨H.2,fun _ ↦ H.1,fun a ↦ (l.not_ge a.le).elim⟩
  have H := force hb hs (hm.const_sub x) hz (sub_pos.mpr r) hZ (u:=fun i ↦ 1 - u i) (by
    filter_upwards [he,hq] with i hi hqi
    obtain ⟨v,w,e,f⟩ := hi
    have h0 := hqi.1
    refine ⟨w,hqi.2.2,?_,?_⟩
    · unfold physical at e
      nlinarith [mul_pos h0 (tail_pos_local (q i).2.1 v)]
    · rw [f]
      have b := (le_div_iff₀ h0).mp (bound_right hqi v)
      field_simp
      nlinarith)
  exact ⟨H.2,fun a ↦ (r.not_ge a.le).elim,fun _ ↦ H.1⟩

private theorem cap {z : Chart} (hz : z ∈ domain) (x : ℝ) :
    z.1.2 * density x z ≤ 1 / 2 := by
  have hs := hz.1
  have h : density x z ≤ (2 * z.1.2)⁻¹ := by
    unfold density
    split
    · rename_i h
      exact bound_cap hz h.choose_spec.1
    split
    · exact le_rfl
    positivity
  exact (mul_le_mul_of_nonneg_left h hs.le).trans_eq (by field_simp)

private theorem cap_both {z : Chart} (hz : z ∈ domain) (x : ℝ)
    (ha : z.2.1 < 0) (hb : z.2.2 < 0) :
    (2 * ((1 / 4 : ℝ) ^ (max z.2.1 z.2.2 - 1))) * (z.1.2 * density x z) ^ 2 ≤ 1 / 2 := by
  have hs := hz.1
  unfold density
  split
  · rename_i h
    let u := h.choose
    have hu : u ∈ Ioo (0 : ℝ) 1 := h.choose_spec.1
    have hv : 1 - u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
    let c := max z.2.1 z.2.2 - 1
    have hc : c ≤ 0 := by unfold c; exact sub_nonpos.mpr (max_le (by linarith) (by linarith))
    have h₁ := rpow_le_rpow_of_exponent_ge hu.1 hu.2.le
      (show z.2.1 - 1 ≤ c from sub_le_sub_right (le_max_left _ _) _)
    have h₂ := rpow_le_rpow_of_exponent_ge hv.1 hv.2.le
      (show z.2.2 - 1 ≤ c from sub_le_sub_right (le_max_right _ _) _)
    have hl : (1 / 4 : ℝ) ^ c ≤ u ^ (z.2.1 - 1) * (1 - u) ^ (z.2.2 - 1) := by
      refine le_trans (rpow_le_rpow_of_nonpos (mul_pos hu.1 hv.1)
        (show u * (1 - u) ≤ 1 / 4 by nlinarith [sq_nonneg (u - 1 / 2)]) hc) ?_
      rw [mul_rpow hu.1.le hv.1.le]
      exact mul_le_mul h₁ h₂ (rpow_pos_of_pos hv.1 _).le (rpow_pos_of_pos hu.1 _).le
    change 2 * ((1 / 4 : ℝ) ^ c) * (z.1.2 * weight z u) ^ 2 ≤ _
    unfold weight
    have h0 := hu.1
    have h1 := hv.1
    field_simp
    nlinarith [sq_nonneg (u ^ (z.2.1 - 1) - (1 - u) ^ (z.2.2 - 1))]
  have h : ¬ contact z x := by
    rintro (⟨e,_⟩|⟨e,_⟩) <;> linarith
  rw [ite_eq_right h]
  norm_num

private theorem cap_limit {Z : ℝ}
    (hq : ∀ᶠ i in F, q i ∈ domain)
    (ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 (-1)))
    (hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 (-1)))
    (hz : Tendsto (fun i ↦ (q i).1.2 * density t (q i)) F (𝓝 Z)) :
    Z ≤ 1 / 8 := by
  have h := ((tendsto_const_nhds (x:=(1 / 4 : ℝ))).rpow
    ((ha.max hb).sub_const 1) (.inl (by norm_num))).const_mul 2
  have hle := le_of_tendsto (h.mul (hz.pow 2)) (b:=1 / 2) (by
    filter_upwards [hq,ha.eventually (gt_mem_nhds (by norm_num : (-1 : ℝ)<0)),
      hb.eventually (gt_mem_nhds (by norm_num : (-1 : ℝ)<0))] with i hi a b
    simpa using cap_both hi t a b)
  norm_num [show (-1 : ℝ) - 1 = -((2 : ℕ) : ℝ) by norm_num] at hle
  nlinarith

variable {n : ℕ}

open Classical in
@[expose] def ties (x : Fin n → ℝ) (t : ℝ) :=
  Finset.univ.filter fun j ↦ x j = t

@[expose] def Inside (x : Fin n → ℝ) (t : ℝ) : Prop :=
  (∃ j, x j < t) ∧ (∃ j, t < x j)

open Classical in
@[expose] def height (x : Fin n → ℝ) (t : ℝ) : ℝ :=
  if Inside x t then 1 / 8 else 1 / 2

/-- Multiply the central height once per tie and the inverse squared
distance once per other observation. -/
@[expose] def ceiling (x : Fin n → ℝ) (t : ℝ) : ℝ :=
  ∏ j, if x j = t then height x t else ((x j - t) ^ 2)⁻¹

private def factor (t x : ℝ) (z : Chart) : ℝ :=
  if x = t then z.1.2 * density x z else density x z / z.1.2

private theorem split_prod (x : Fin n → ℝ) (t : ℝ) (h : 2 * (ties x t).card ≤ n)
    {z : Chart} (hz : z ∈ domain) :
    (∏ j, density (x j) z) =
      z.1.2 ^ (n - 2 * (ties x t).card) * ∏ j, factor t (x j) z := by
  classical
  let S := ties x t
  have e : ∀ j, factor t (x j) z =
      (if j ∈ S then z.1.2 else z.1.2⁻¹) * density (x j) z := by
    intro j
    by_cases hj : x j = t <;> simp [factor,S,ties,hj,div_eq_mul_inv,mul_comm]
  simp_rw [e]
  rw [Finset.prod_mul_distrib,← mul_assoc]
  suffices z.1.2 ^ (n - 2 * S.card) *
      (∏ j, if j ∈ S then z.1.2 else z.1.2⁻¹) = 1 by rw [this,one_mul]
  rw [← Finset.prod_mul_prod_compl S]
  have h₁ : (∏ j ∈ S, if j ∈ S then z.1.2 else z.1.2⁻¹) = z.1.2 ^ S.card :=
    (Finset.prod_congr rfl (fun _ h ↦ ite_eq_left h)).trans (Finset.prod_const _)
  have h₂ : (∏ j ∈ Sᶜ, if j ∈ S then z.1.2 else z.1.2⁻¹) = (z.1.2⁻¹) ^ Sᶜ.card :=
    (Finset.prod_congr rfl (fun _ h ↦ ite_eq_right (Finset.mem_compl.mp h))).trans
      (Finset.prod_const _)
  change 2 * S.card ≤ n at h
  rw [h₁,h₂,← mul_assoc,← pow_add,Finset.card_compl,Fintype.card_fin,
    show n - 2 * S.card + S.card = n - S.card by omega,inv_pow,
    mul_inv_cancel₀ (pow_ne_zero _ hz.1.ne')]

private theorem factor_limit
    (hq : ∀ᶠ i in F, q i ∈ domain) (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (x : ℝ) : ∃ Z, 0 ≤ Z ∧ Tendsto (fun i ↦ factor t x (q i)) F (𝓝 Z) := by
  by_cases h : x = t
  · obtain ⟨Z,hl,he⟩ := extract (L:=L) (a:=0) (b:=1 / 2)
      (g:=fun i ↦ (q i).1.2 * density x (q i))
      (hq.mono fun i hi ↦ ⟨mul_nonneg hi.1.le (density_nonneg hi _),cap hi x⟩)
    exact ⟨Z,hl.1,by simpa only [factor,ite_eq_left h] using he⟩
  let d := |x - t|/2
  have hd : 0 < d := half_pos (abs_pos.mpr (sub_ne_zero.mpr h))
  have hh := (hm.const_sub x).abs.eventually_const_le (show d < |x - t| from
    half_lt_self (abs_pos.mpr (sub_ne_zero.mpr h)))
  obtain ⟨Z,hl,he⟩ := extract (L:=L) (a:=0) (b:=33 / d ^ 2)
    (g:=fun i ↦ density x (q i) / (q i).1.2) (by
      filter_upwards [hq,hh] with i hi hi'
      exact ⟨div_nonneg (density_nonneg hi _) hi.1.le,(div_le_iff₀ hi.1).mpr (away hi hd hi')⟩)
  exact ⟨Z,hl.1,by simpa only [factor,ite_eq_right h] using he⟩

-- Pass to limits of the bounded rescaled factors. A positive product
-- forces exact balance of the scale powers and a positive limit on each side.
private theorem escape_bound (x : Fin n → ℝ)
    (hq : ∀ᶠ i in F, q i ∈ domain) (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    (hn : 2 * (ties x t).card ≤ n) {c : ℝ} (hc : 0 < c)
    (hle : ∀ᶠ i in F, c ≤ ∏ j, density (x j) (q i)) :
    2 * (ties x t).card = n ∧ c ≤ ceiling x t := by
  classical
  obtain ⟨a,_,ha⟩ := extract (g:=fun i ↦ (q i).2.1) (hq.mono fun _ h ↦ h.2.1)
  obtain ⟨b,_,hb⟩ := extract (g:=fun i ↦ (q i).2.2) (hq.mono fun _ h ↦ h.2.2)
  choose Z hZ hz using fun j ↦ factor_limit hq hm (x j)
  have hp := tendsto_finsetProd (f:=fun j i ↦ factor t (x j) (q i))
    Finset.univ (fun j _ ↦ hz j)
  have h := ge_of_tendsto ((hs.pow (n - 2 * (ties x t).card)).mul hp) (b:=c) (by
    filter_upwards [hq,hle] with i hi hi'
    exact hi'.trans_eq (split_prod x t hn hi))
  have he : 2 * (ties x t).card = n := by
    by_contra hne
    rw [zero_pow (by omega : n - 2 * (ties x t).card ≠ 0),zero_mul] at h
    exact hc.not_ge h
  rw [he, Nat.sub_self,pow_zero,one_mul] at h
  have hpos (j : Fin n) : 0 < Z j := by
    refine (hZ j).lt_of_ne fun e ↦ hc.not_ge ?_
    exact h.trans_eq (Finset.prod_eq_zero (Finset.mem_univ j) e.symm)
  have hf (j : Fin n) (hj : x j ≠ t) :=
    remote hq hm hs ha hb hj (Z:=Z j) (by simpa only [factor,ite_eq_right hj] using hz j) (hpos j)
  refine ⟨he,h.trans (Finset.prod_le_prod₀ (fun i _ ↦ hZ i) ?_)⟩
  intro j _
  split
  · rename_i hj
    have hzc := hz j
    simp only [factor,hj,ite_eq_left] at hzc
    unfold height
    split
    · rename_i hin
      obtain ⟨⟨l,hl⟩,⟨r,hr⟩⟩ := hin
      exact cap_limit hq ((hf l hl.ne).2.1 hl ▸ ha) ((hf r hr.ne').2.2 hr ▸ hb) hzc
    exact le_of_tendsto hzc (hq.mono fun _ hi ↦ cap hi _)
  · rename_i hj
    exact (hf j hj).1

private theorem solve_tail {s d b : ℝ} (hs : 0 < s) (hd : s < d)
    (hb : b = -1 ∨ b = 1) :
    ∃ u ∈ Ioo (0 : ℝ) 1, d = s * (tail (-1) u - tail b (1 - u)) := by
  let v := s / (d + 3 * s)
  have hd0 := hs.trans hd
  have hv : 0 < v := by unfold v; positivity
  have hv2 : v < 1 / 2 := (div_lt_iff₀ (by positivity : 0 < d + 3 * s)).mpr (by linarith)
  let f := fun u ↦ s * (tail (-1) u - tail b (1 - u))
  have hsub : Icc v (1 / 2) ⊆ Ioo (0 : ℝ) 1 := fun _ h ↦
    ⟨hv.trans_le h.1,h.2.trans_lt (by norm_num)⟩
  have hc : ContinuousOn f (Icc v (1 / 2)) := by
    intro u hu
    have h := hsub hu
    exact ((tail_deriv (-1) h.1).continuousAt.sub
      ((tail_deriv b (sub_pos.mpr h.2)).continuousAt.comp
        (continuousAt_const.sub (continuousAt_id' u)))).const_mul s |>.continuousWithinAt
  have h1 : s * v⁻¹ = d + 3 * s := by unfold v; field_simp
  have h2 : tail b (1 - v) ≤ 2 := by
    rcases hb with rfl | rfl
    · norm_num [tail,Real.rpow_neg_one]
      have h : (1 - v)⁻¹ ≤ 2 := by
        rw [← one_div,div_le_iff₀ (by linarith : 0 < 1 - v)]
        linarith
      linarith
    simp [tail]; linarith
  have h3 : d ≤ f v := by
    have e : tail (-1) v = v⁻¹-1 := by norm_num [tail,Real.rpow_neg_one]; ring
    unfold f
    rw [e]
    nlinarith
  have h4 : f (1 / 2) ≤ d := by
    have e : tail (-1) (1 / 2) = 1 := by norm_num [tail,Real.rpow_neg_one]
    have h := tail_pos_local b (show 1 - 1 / 2 ∈ Ioo (0 : ℝ) 1 by constructor <;> norm_num)
    unfold f
    rw [e]
    nlinarith
  obtain ⟨u,hu,he⟩ := intermediate_value_Icc' hv2.le hc (show d ∈ Icc _ _ from ⟨h4,h3⟩)
  exact ⟨u,hsub hu,he.symm⟩

private theorem exact_tail {u s d z : ι → ℝ} {D b : ℝ}
    (hs : Tendsto s F (𝓝 0)) (hd : Tendsto d F (𝓝 D)) (hD : 0 < D)
    (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ 0 < s i ∧
      d i = s i * (tail (-1) (u i) - tail b (1 - u i)) ∧
      z i = (s i ^ 2 * ((u i ^ 2)⁻¹ + (1 - u i) ^ (b - 1)))⁻¹) :
    Tendsto z F (𝓝 ((D ^ 2)⁻¹)) := by
  have hu := (pole (a:=fun _ ↦ -1) tendsto_const_nhds hs hd hD (u:=u) (by
    filter_upwards [he] with i hi
    obtain ⟨h,h0,e,_⟩ := hi
    refine ⟨h,?_⟩
    have hv := tail_pos_local b (show 1 - u i ∈ Ioo (0 : ℝ) 1 from
      ⟨sub_pos.mpr h.2,sub_lt_self _ h.1⟩)
    nlinarith)).1
  have hv := hu.const_sub 1
  rw [sub_zero] at hv
  have ht := (tail_continuousAt (a:=b) (Or.inl one_pos)).tendsto.comp
    (tendsto_const_nhds.prodMk_nhds hv)
  have hh := ((hd.add (hs.mul (ht.const_add 1))).pow 2).add
    ((hs.pow 2).mul (hv.rpow_const (p:=b - 1) (.inl one_ne_zero)))
  simp only [zero_mul,add_zero,zero_pow (by decide : 2 ≠ 0)] at hh
  refine (hh.inv₀ (by positivity)).congr' ?_
  filter_upwards [he] with i hi
  obtain ⟨h,h0,e,f⟩ := hi
  simp only [Function.comp_apply,e,f]
  have ht' : tail (-1) (u i) = (u i)⁻¹-1 := by norm_num [tail,Real.rpow_neg_one]; ring
  rw [ht',← inv_pow]
  ring

private theorem witness_limit {s d z : ι → ℝ} {D b : ℝ}
    (hs : Tendsto s F (𝓝 0)) (hd : Tendsto d F (𝓝 D)) (hD : 0 < D)
    (hb : b = -1 ∨ b = 1)
    (he : ∀ᶠ i in F, 0 < s i ∧ ∀ u ∈ Ioo (0 : ℝ) 1,
      d i = s i * (tail (-1) u - tail b (1 - u)) →
      z i = (s i * (u ^ ((-1 : ℝ) - 1) + (1 - u) ^ (b - 1)))⁻¹ / s i) :
    Tendsto z F (𝓝 ((D ^ 2)⁻¹)) := by
  let P := fun i u ↦ u ∈ Ioo (0 : ℝ) 1 ∧ d i = s i * (tail (-1) u - tail b (1 - u))
  have h : ∀ᶠ i in F, ∃ u, P i u := by
    filter_upwards [he,hs.eventually (gt_mem_nhds (half_pos hD)),
      hd.eventually (lt_mem_nhds (half_lt_self hD))] with i hi hl hr
    exact solve_tail hi.1 (hl.trans hr) hb
  classical
  let u := fun i ↦ if h : ∃ v, P i v then h.choose else 0
  apply exact_tail (b:=b) (u:=u) hs hd hD
  filter_upwards [he,h] with i hi hh
  have hx : P i (u i) := by simpa only [u,dite_eq_left hh] using hh.choose_spec
  refine ⟨hx.1,hi.1,hx.2,?_⟩
  rw [hi.2 _ hx.1 hx.2,show (-1 : ℝ) - 1 = -((2 : ℕ) : ℝ) by norm_num,
    Real.rpow_neg hx.1.1.le,Real.rpow_natCast,div_eq_mul_inv,← mul_inv]
  ring

open Classical in
/-- Center an interior tie and put an extreme tie in contact. -/
private def path (x : Fin n → ℝ) (t s : ℝ) : Chart :=
  ((if ∃ j, x j < t then (if ∃ j, t < x j then t else t - s) else t + s,s),
    if ∃ j, x j < t then -1 else 1, if ∃ j, t < x j then -1 else 1)

private theorem path_mem (x : Fin n → ℝ) (t : ℝ) {s : ℝ} (hs : 0 < s) :
    path x t s ∈ domain := by
  unfold path
  split_ifs <;> norm_num [domain,hs]

private theorem path_center (x : Fin n → ℝ) (t : ℝ) {s : ℝ} (hs : 0 < s) :
    s * density t (path x t s) = height x t := by
  classical
  by_cases hl : ∃ j, x j < t
  · by_cases hr : ∃ j, t < x j
    · simp [path,height,Inside,hl,hr,heavy_center t hs]
      field_simp
    have h : contact (path x t s) t := Or.inr (by simp [path,hl,hr])
    rw [contact_eq (path_mem x t hs) h]
    simp [path,height,Inside,hl,hr]
    field_simp
  have h : contact (path x t s) t := Or.inl (by simp [path,hl])
  rw [contact_eq (path_mem x t hs) h]
  simp [path,height,Inside,hl]
  field_simp

private theorem path_factor (x : Fin n → ℝ) (t : ℝ) (j : Fin n)
    {s : ι → ℝ} (hs : Tendsto s F (𝓝 0)) (hp : ∀ᶠ i in F, 0 < s i) :
    Tendsto (fun i ↦ factor t (x j) (path x t (s i))) F
      (𝓝 (if x j = t then height x t else ((x j - t) ^ 2)⁻¹)) := by
  classical
  by_cases hj : x j = t
  · simp only [factor,hj,ite_eq_left]
    exact tendsto_const_nhds.congr' (hp.mono fun i h ↦ (path_center x t h).symm)
  simp only [factor,ite_eq_right hj]
  let m := fun i ↦ (path x t (s i)).1.1
  have hm : Tendsto m F (𝓝 t) := by
    by_cases h : ∃ j, x j < t
    · by_cases h' : ∃ j, t < x j
      · simp [m,path,h,h']
      simpa [m,path,h,h'] using hs.const_sub t
    simpa [m,path,h] using hs.const_add t
  rcases lt_or_gt_of_ne hj with hl | hr
  · let b : ℝ := if ∃ j, t < x j then -1 else 1
    have hq (i) : path x t (s i) = ((m i,s i),-1,b) := by
      simp [m,path,b,show ∃ j, x j < t from ⟨j,hl⟩]
    rw [← neg_sub t (x j),neg_sq]
    apply witness_limit (b:=b) hs (hm.sub_const (x j)) (sub_pos.mpr hl)
      (by unfold b; split <;> simp)
    filter_upwards [hp] with i hi
    refine ⟨hi,fun u hu he ↦ ?_⟩
    have e : physical (path x t (s i)) u = x j := by
      rw [hq]; unfold physical; dsimp; linarith
    rw [← e,density_on (path_mem x t hi) hu,hq]
    rfl
  let a : ℝ := if ∃ j, x j < t then -1 else 1
  have hq (i) : path x t (s i) = ((m i,s i),a,-1) := by
    simp [m,path,a,show ∃ j, t < x j from ⟨j,hr⟩]
  apply witness_limit (b:=a) hs (hm.const_sub (x j)) (sub_pos.mpr hr)
    (by unfold a; split <;> simp)
  filter_upwards [hp] with i hi
  refine ⟨hi,fun u hu he ↦ ?_⟩
  have hv : 1 - u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
  have e : physical (path x t (s i)) (1 - u) = x j := by
    rw [hq]; unfold physical; dsimp; rw [sub_sub_cancel]; linarith
  rw [← e,density_on (path_mem x t hi) hv,hq]
  simp only [weight,sub_sub_cancel,add_comm]

/-- Each half-tie ceiling can be approached with arbitrarily small scale. -/
theorem ceiling_sharp (x : Fin n → ℝ) (t : ℝ) (ht : 2 * (ties x t).card = n)
    {c δ : ℝ} (hc : c < ceiling x t) (hδ : 0 < δ) :
    ∃ z ∈ domain, z.1.2 < δ ∧ c < ∏ j, density (x j) z := by
  let l := Ultrafilter.of (𝓝[>] (0 : ℝ))
  have he : Tendsto id (l : Filter ℝ) (𝓝[>] (0 : ℝ)) := Ultrafilter.of_le _
  obtain ⟨hs,hp⟩ := tendsto_nhdsWithin_iff.mp he
  have hl := tendsto_finsetProd (f:=fun j s ↦ factor t (x j) (path x t s))
    Finset.univ (fun j _ ↦ path_factor x t j hs hp)
  obtain ⟨s,hpos,hsmall,hbig⟩ := (hp.and ((hs.eventually (gt_mem_nhds hδ)).and
    (hl.eventually (lt_mem_nhds hc)))).exists
  have hq := path_mem x t (s:=s) hpos
  refine ⟨path x t s,hq,hsmall,?_⟩
  rw [split_prod x t ht.le hq,ht,Nat.sub_self,pow_zero,one_mul]
  exact hbig

private theorem center_bound (hn : 0 < n) (x : Fin n → ℝ) {c : ℝ} (hc : 0 < c) :
    ∃ M : ℝ, ∀ z ∈ domain, c ≤ ∏ j, density (x j) z → z.1.1 ∈ Icc (-M) M := by
  let : NeZero n := ⟨by omega⟩
  let d := min 1 c / 2
  have hd : 0 < d := by unfold d; positivity
  have hd1 : d ≤ 1 := by unfold d; linarith [min_le_left (1 : ℝ) c]
  have hdc : d < c := by unfold d; linarith [min_le_right (1 : ℝ) c]
  refine ⟨(∑ j, |x j|) + 33 / d,fun z hz h ↦ ?_⟩
  have hw : ∃ i, d ≤ density (x i) z := by
    by_contra! hbad
    have h1 : ∏ i, density (x i) z ≤ ∏ _ : Fin n, d :=
      Finset.prod_le_prod₀ (fun _ _ ↦ density_nonneg hz _) (fun i _ ↦ (hbad i).le)
    rw [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at h1
    have he := pow_le_pow_of_le_one hd.le hd1 (show 1 ≤ n by omega)
    rw [pow_one] at he
    exact hdc.not_ge (h.trans (h1.trans he))
  obtain ⟨i,hi⟩ := hw
  apply abs_le.mp
  have h' := abs_sub (x i) (x i - z.1.1)
  rw [sub_sub_cancel] at h'
  exact h'.trans (add_le_add (Finset.single_le_sum (f:=fun j ↦ |x j|)
    (fun _ _ ↦ abs_nonneg _) (Finset.mem_univ i)) (bounded_point hz hd hi).2)

/-- Every positive level strictly above all ceilings excludes a neighborhood
of scale zero uniformly over the entire fitted square and all locations. -/
theorem ceiling_upper (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ t, 2 * (ties x t).card ≤ n)
    {c : ℝ} (hc : 0 < c) (hu : ∀ t, 2 * (ties x t).card = n → ceiling x t < c) :
    ∃ m > 0, ∀ z ∈ domain, c ≤ ∏ j, density (x j) z → m ≤ z.1.2 := by
  by_contra! h
  let l := Ultrafilter.of (𝓝[>] (0 : ℝ))
  have he : Tendsto id (l : Filter ℝ) (𝓝[>] (0 : ℝ)) := Ultrafilter.of_le _
  obtain ⟨hs,hp⟩ := tendsto_nhdsWithin_iff.mp he
  classical
  let Q := fun s : ℝ ↦ if h' : 0 < s then (h s h').choose else ((0,1),0,0)
  have he' : ∀ᶠ s in (l : Filter ℝ), Q s ∈ domain ∧ c ≤ ∏ j, density (x j) (Q s) ∧
      (Q s).1.2 < s := by
    filter_upwards [hp] with s hs'
    have h0 : 0 < s := hs'
    simpa only [Q,dite_eq_left h0] using (h s h0).choose_spec
  obtain ⟨M,hM⟩ := center_bound hn x hc
  obtain ⟨t,_,hm⟩ := extract (g:=fun s ↦ (Q s).1.1) (L:=l)
    (he'.mono fun s hi ↦ hM _ hi.1 hi.2.1)
  have h0 : Tendsto (fun s ↦ (Q s).1.2) (l : Filter ℝ) (𝓝 0) :=
    squeeze_zero' (he'.mono fun _ hi ↦ hi.1.1.le) (he'.mono fun _ hi ↦ hi.2.2.le) hs
  obtain ⟨ht,ht'⟩ := escape_bound x (q:=Q) (he'.mono fun _ hi ↦ hi.1) hm h0
    (hx t) hc (he'.mono fun _ hi ↦ hi.2.1)
  exact (hu t ht).not_ge ht'

/-- Every global upper bound dominates each half-tie ceiling. -/
theorem ceiling_le_bound (x : Fin n → ℝ) {c : ℝ}
    (hc : ∀ z ∈ domain, (∏ j, density (x j) z) ≤ c)
    (t : ℝ) (ht : 2 * (ties x t).card = n) : ceiling x t ≤ c := by
  by_contra! h
  obtain ⟨z,hz,_,hgt⟩ := ceiling_sharp x t ht h zero_lt_one
  exact hgt.not_ge (hc z hz)

/-- All - free existence for every nonempty sample. The witness inequality
is non-strict, including when two values each occur exactly half the time. -/
theorem attainment_iff (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ z ∈ domain, IsMaxOn (fun q ↦ ∏ j, density (x j) q) domain z) ↔
    (∀ t, 2 * (ties x t).card ≤ n) ∧
      ∃ z ∈ domain, ∀ t, 2 * (ties x t).card = n → ceiling x t ≤ ∏ j, density (x j) z := by
  constructor
  · rintro ⟨z,hz,hmax⟩
    refine ⟨fun t ↦ ?_,z,hz,ceiling_le_bound x (fun q hq ↦ hmax hq)⟩
    by_contra! h
    obtain ⟨s,hs,hgt⟩ := majority_unbounded x t h (∏ j, density (x j) z)
    exact hgt.not_ge (hmax (show ((t,s),-1,-1) ∈ domain by norm_num [domain,hs]))
  rintro ⟨hx,z,hz,hbound⟩
  by_cases hm : IsMaxOn (fun q ↦ ∏ j, density (x j) q) domain z
  · exact ⟨z,hz,hm⟩
  rw [isMaxOn_iff] at hm
  push Not at hm
  obtain ⟨w,hw,hgt⟩ := hm
  have hp := (Finset.prod_nonneg (s:=Finset.univ)
    (fun j _ ↦ density_nonneg hz (x j))).trans_lt hgt
  obtain ⟨m,hm,hscale⟩ := ceiling_upper hn x hx hp (fun t ht ↦ (hbound t ht).trans_lt hgt)
  obtain ⟨q,hq,_,hmax⟩ := restricted_attainment hn x isClosed_univ ⟨hw,mem_univ _⟩ hp hm
    (fun r hr ↦ hscale r hr.1)
  exact ⟨q,hq.1,by simpa using hmax⟩

/-- For a bounded likelihood with no maximizer, the supremum is exactly
one of the half-tie ceilings, and every finite trial lies strictly below it. -/
theorem finite_escape (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ t, 2 * (ties x t).card ≤ n)
    (hm : ¬ ∃ z ∈ domain, IsMaxOn (fun q ↦ ∏ j, density (x j) q) domain z) :
    ∃ t, 2 * (ties x t).card = n ∧
      (∀ z ∈ domain, (∏ j, density (x j) z) < ceiling x t) ∧
      IsLUB ((fun q ↦ ∏ j, density (x j) q) '' domain) (ceiling x t) := by
  classical
  rw [attainment_iff hn, and_iff_right hx] at hm
  push Not at hm
  let S := Finset.univ.filter fun j ↦ 2 * (ties x (x j)).card = n
  have witness (t : ℝ) (ht : 2 * (ties x t).card = n) : ∃ j ∈ S, x j = t := by
    obtain ⟨j,hj⟩ := Finset.card_pos.mp (show 0 < (ties x t).card by omega)
    have e := (Finset.mem_filter.mp hj).2
    exact ⟨j,Finset.mem_filter.mpr ⟨Finset.mem_univ _,by rw [e]; exact ht⟩,e⟩
  obtain ⟨z,hz,_⟩ := positive_product x
  obtain ⟨v,hv,_⟩ := hm z hz
  obtain ⟨j,hj,_⟩ := witness v hv
  obtain ⟨i,hi,hmax⟩ := S.exists_max_image (fun k ↦ ceiling x (x k)) ⟨j,hj⟩
  have ht := (Finset.mem_filter.mp hi).2
  have hstrict (q : Chart) (hq : q ∈ domain) : (∏ k, density (x k) q) < ceiling x (x i) := by
    obtain ⟨t,h,hgt⟩ := hm q hq
    obtain ⟨k,hk,rfl⟩ := witness t h
    exact hgt.trans_le (hmax k hk)
  refine ⟨x i,ht,hstrict,?_,?_⟩
  · rintro _ ⟨q,hq,rfl⟩
    exact (hstrict q hq).le
  intro c hc
  exact ceiling_le_bound x (fun q hq ↦ hc ⟨q,hq,rfl⟩) _ ht

/-- The same criterion in the extended log likelihood used for selection. -/
theorem log_attainment_iff (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ z ∈ domain, IsMaxOn (fun q ↦ ∑ j, logE (x j) q) domain z) ↔
    (∀ t, 2 * (ties x t).card ≤ n) ∧
      ∃ z ∈ domain, ∀ t, 2 * (ties x t).card = n → ceiling x t ≤ ∏ j, density (x j) z := by
  rw [← attainment_iff hn x]
  exact exists_congr fun z ↦ and_congr_right fun hz ↦ max_log_iff Subset.rfl hz x

end Asymptotics.FKMLGlobal
