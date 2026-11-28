module

public import UnivariateML.Family.AF3GEDEquality

/-! Exact all-free SGED criterion in terms of the range uniform and
the two optimized half profiles. -/

@[expose] public section

namespace UnivariateML.AF3GEDCriterion

open Real Set Filter SG4Chart SG4FreeWidth AF3GEDProfile
open scoped Topology

noncomputable section

def meanPower {n : ℕ} (d : Fin n → ℝ) (t : ℝ) : ℝ :=
  (∑ i, (d i)^(1/t))/(n : ℝ)

def halfProfile {n : ℕ} (d : Fin n → ℝ) (t : ℝ) : ℝ :=
  exp ((n : ℝ)*(logProfilePeak t - log (meanPower d t ^ t)))

private theorem meanPower_pos {n : ℕ} {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hplus : ∃ i, 0 < d i) (t : ℝ) : 0 < meanPower d t := by
  obtain ⟨i,hi⟩ := hplus
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  apply div_pos _ hn
  exact (rpow_pos_of_pos hi (1/t)).trans_le
    (Finset.single_le_sum (fun j _ ↦ rpow_nonneg (hd j) _) (Finset.mem_univ i))

private theorem right_profile {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hmin : ∀ k, x i ≤ x k) (hij : x i < x j) {t : ℝ} (ht : 0 < t) :
    IsGreatest ((fun S ↦ rightHalf x (x i) S t) '' Ioi 0)
      (halfProfile (fun k ↦ x k-x i) t) := by
  let d (k : Fin n) := x k-x i
  let m := meanPower d t
  have hd (k : Fin n) : 0 ≤ d k := sub_nonneg.mpr (hmin k)
  have hm : 0 < m := meanPower_pos hd ⟨j,sub_pos.mpr hij⟩ t
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  have hG : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
  let S₀ := (m/t)^t
  have hS₀ : 0 < S₀ := rpow_pos_of_pos (div_pos hm ht) _
  have hform (S : ℝ) (hS : 0 < S) :
      rightHalf x (x i) S t = exp ((n : ℝ)*(-log (S*normalizer t)-m*S⁻¹^(1/t))) := by
    have hsum : (∑ k, (d k/S)^(1/t)) = (n : ℝ)*(m*S⁻¹^(1/t)) := by
      simp_rw [div_eq_mul_inv, mul_rpow (hd _) (inv_nonneg.mpr hS.le)]
      rw [← Finset.sum_mul]
      dsimp [m,meanPower]
      field_simp
    rw [rightHalf, if_pos hmin, ← exp_log (inv_pos.mpr (mul_pos hS hG)), ← exp_nat_mul,
      ← exp_add, log_inv]
    change exp ((n : ℝ)*(-log (S*normalizer t)) - ∑ k, (d k/S)^(1/t)) = _
    rw [hsum]
    congr 1
    ring
  have hprof (S : ℝ) (hS : 0 < S) :
      -log (S*normalizer t)-m*S⁻¹^(1/t) ≤ logProfilePeak t-log (m^t) := by
    let u := m*S⁻¹^(1/t)/t
    have hpow := rpow_pos_of_pos (inv_pos.mpr hS) (1/t)
    have hu := div_pos (mul_pos hm hpow) ht
    have hl : log u = log m-(1/t)*log S-log t := by
      dsimp [u]
      rw [log_div (mul_pos hm hpow).ne' ht.ne', log_mul hm.ne' hpow.ne',
        log_rpow (inv_pos.mpr hS),log_inv]
      ring
    have hl' : t*log u = t*log m-log S-t*log t := by
      rw [hl]
      field_simp
    have he : t*u=m*S⁻¹^(1/t) := by dsimp [u]; field_simp
    rw [logProfilePeak,log_rpow hm,log_mul hS.ne' hG.ne',← he]
    change -(log S+log (normalizer t))-t*u ≤
      t*(log t-1)-log (normalizer t)-t*log m
    linarith only [hl',mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hu) ht.le]
  have hopt : rightHalf x (x i) S₀ t = halfProfile d t := by
    have hS : log S₀ = t*(log m-log t) := by
      unfold S₀
      rw [log_rpow (div_pos hm ht),log_div hm.ne' ht.ne']
    have hm₀ : m*S₀⁻¹^(1/t)=t := by
      unfold S₀
      rw [inv_rpow (rpow_nonneg (div_pos hm ht).le _), ← rpow_mul (div_pos hm ht).le,
        show t*(1/t)=1 by field_simp, rpow_one, inv_div]
      field_simp [hm.ne']
    rw [hform S₀ hS₀, hm₀,log_mul hS₀.ne' hG.ne',hS,halfProfile,logProfilePeak]
    change exp ((n : ℝ)*(-(t*(log m-log t)+log (normalizer t))-t)) =
      exp ((n : ℝ)*(t*(log t-1)-log (normalizer t)-log (m^t)))
    rw [log_rpow hm]
    congr 1
    ring
  refine ⟨⟨S₀,hS₀,hopt⟩,?_⟩
  rintro _ ⟨S,hS,rfl⟩
  change rightHalf x (x i) S t ≤ halfProfile d t
  rw [hform S hS,halfProfile]
  exact exp_le_exp.mpr (mul_le_mul_of_nonneg_left (hprof S hS) hn.le)

private theorem left_profile {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (hmax : ∀ k, x k ≤ x j) (hij : x i < x j) {t : ℝ} (ht : 0 < t) :
    IsGreatest ((fun S ↦ leftHalf x (x j) S t) '' Ioi 0)
      (halfProfile (fun k ↦ x j-x k) t) := by
  have he : (fun k ↦ -x k - -x j) = (fun k ↦ x j-x k) := by
    funext k
    ring
  simpa only [leftHalf,he] using
    right_profile (fun k ↦ -x k) j i (fun k ↦ neg_le_neg (hmax k)) (neg_lt_neg hij) ht

def halfHeights {n : ℕ} (x : Fin n → ℝ) (i j : Fin n) : Set ℝ :=
  {y | ∃ t ∈ Ioc (0 : ℝ) 1,
      y = halfProfile (fun k ↦ x k-x i) t ∨ y = halfProfile (fun k ↦ x j-x k) t}

private theorem half_nonempty {n : ℕ} (x : Fin n → ℝ) (i j : Fin n) :
    (halfHeights x i j).Nonempty :=
  ⟨_,1,by norm_num,Or.inl rfl⟩

private theorem none_condition (p : Chart) : p ∈ condition none :=
  fun _ h ↦ by cases h

private theorem domain_none : domain none = finite := by
  ext p
  exact ⟨fun h ↦ h.1,fun h ↦ ⟨h,none_condition p⟩⟩

private theorem face_benchmark {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (i j : Fin n)
    (hij : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j)) :
    let B := SG4Envelope.faceHeights (domain none) (limitDomain none) (face x)
    IsLUB B (max ((x j-x i)⁻¹^n) (sSup (halfHeights x i j))) := by
  intro B
  have hF : IsLUB B (sSup B) := by
    rcases allFree_criterion_failure hn x with ⟨_,h,_,_⟩ | ⟨_,h,_,_⟩
    · exact (hij.ne ((h i).trans (h j).symm)).elim
    · exact h
  let U := (x j-x i)⁻¹^n
  have hU : U ∈ B := by
    obtain ⟨p,hp,he⟩ := (range_uniform_best x i j hij hx).1
    exact Or.inr ⟨p,⟨hp.1,by
      intro hd
      exact hd.1.2.2.1.1.ne' hp.2⟩,he⟩
  let H := halfHeights x i j
  have hHB : H ⊆ B := by
    rintro y ⟨t,ht,rfl | rfl⟩
    · obtain ⟨S,hS,he⟩ := (right_profile x i j (fun k ↦ (hx k).1) hij ht.1).1
      refine Or.inr ⟨(x i,S,t,1),⟨⟨⟨mem_univ _,hS,⟨ht.1.le,ht.2⟩,by norm_num⟩,
        none_condition _⟩,?_⟩,?_⟩
      · exact fun h ↦ lt_irrefl _ h.1.2.2.2.2
      · simpa [face,ht.1.ne',show (-1 : ℝ) ≠ 1 by norm_num] using he
    · obtain ⟨S,hS,he⟩ := (left_profile x i j (fun k ↦ (hx k).2) hij ht.1).1
      refine Or.inr ⟨(x j,S,t,-1),⟨⟨⟨mem_univ _,hS,⟨ht.1.le,ht.2⟩,by norm_num⟩,
        none_condition _⟩,?_⟩,?_⟩
      · exact fun h ↦ lt_irrefl _ h.1.2.2.2.1
      · simpa [face,ht.1.ne',show (-1 : ℝ) ≠ 1 by norm_num] using he
  have hHb : BddAbove H := ⟨sSup B,fun _ h ↦ hF.1 (hHB h)⟩
  refine ⟨?_,fun b hb ↦ max_le (hb hU) (csSup_le (half_nonempty x i j) fun _ h ↦ hb (hHB h))⟩
  rintro _ (rfl | ⟨⟨c,S,t,z⟩,hp,rfl⟩)
  · exact (pow_nonneg (inv_nonneg.mpr (sub_nonneg.mpr hij.le)) _).trans (le_max_left _ _)
  have hp' := hp.1.1
  by_cases ht₀ : t = 0
  · exact ((range_uniform_best x i j hij hx).2
      (mem_image_of_mem (face x) ⟨hp.1,ht₀⟩)).trans (le_max_left _ _)
  have ht : t ∈ Ioc (0 : ℝ) 1 := ⟨lt_of_le_of_ne hp'.2.2.1.1 (fun he ↦ ht₀ he.symm),hp'.2.2.1.2⟩
  have hS : 0 < S := hp'.2.1
  have hz' : z ∈ Icc (-1 : ℝ) 1 := hp'.2.2.2
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hz' with hz | hz | hz
  · subst z
    have hjoin := (leftHalf_join_best x j hS ht.1 (fun k ↦ (hx k).2) c).1
    have hpr := (left_profile x i j (fun k ↦ (hx k).2) hij ht.1).2
      (mem_image_of_mem _ hS)
    change face x (c,S,t,_) ≤ max U (sSup H)
    simpa only [face,Prod.fst,Prod.snd,ht₀,if_false,if_true,
      show (-1 : ℝ) ≠ 1 by norm_num] using hjoin.trans (hpr.trans
      ((le_csSup hHb ⟨t,ht,Or.inr rfl⟩).trans (le_max_right U _)))
  · subst z
    have hjoin := (rightHalf_join_best x i hS ht.1 (fun k ↦ (hx k).1) c).1
    have hpr := (right_profile x i j (fun k ↦ (hx k).1) hij ht.1).2
      (mem_image_of_mem _ hS)
    change face x (c,S,t,_) ≤ max U (sSup H)
    simpa only [face,Prod.fst,Prod.snd,ht₀,if_false,if_true,
      show (-1 : ℝ) ≠ 1 by norm_num] using hjoin.trans (hpr.trans
      ((le_csSup hHb ⟨t,ht,Or.inl rfl⟩).trans (le_max_right U _)))
  · exact (hp.2 ⟨⟨mem_univ _,hS,ht,hz⟩,none_condition _⟩).elim

/-- Upper bound in a cell of reciprocal shape `[lo,hi]`: take the
profile peak at the larger shape and the power mean at the smaller shape. -/
def cellBound {n : ℕ} (d : Fin n → ℝ) (lo hi : ℝ) : ℝ :=
  exp ((n : ℝ)*(logProfilePeak lo-log (meanPower d hi ^ hi)))

private theorem half_cell_bound {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ)
    (hd : ∀ i, 0 ≤ d i) (hp : ∃ i, 0 < d i)
    {lo hi t : ℝ} (hlo : 0 < lo) (ht : t ∈ Icc lo hi) :
    halfProfile d t ≤ cellBound d lo hi := by
  have ht' := hlo.trans_le ht.1
  have hhi := ht'.trans_le ht.2
  have hm := power_mean_mono hn d hd (one_div_pos.mpr hhi) (one_div_le_one_div_of_le ht' ht.2)
  simp only [one_div, inv_inv] at hm
  have he : meanPower d hi ^ hi ≤ meanPower d t ^ t := by simpa [meanPower,one_div] using hm
  have hl := log_le_log (rpow_pos_of_pos (meanPower_pos hd hp hi) hi) he
  have hb := log_profile_peak_anti hlo ht' ht.1
  unfold halfProfile cellBound
  apply exp_le_exp.mpr
  exact mul_le_mul_of_nonneg_left (sub_le_sub hb hl) (by positivity)

private theorem extreme_mean_lower {n : ℕ} (hn : 0 < n) (x d : Fin n → ℝ)
    (hd : ∀ i, 0 ≤ d i) (i : Fin n) {R : ℝ}
    (h : ∀ j, x j = x i → d j = R) (t : ℝ) :
    SG4HeldSdSkew.count x (x i)/(n : ℝ)*R^(1/t) ≤ meanPower d t := by
  classical
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold meanPower
  rw [div_mul_eq_mul_div]
  apply div_le_div_of_nonneg_right _ hN.le
  let I := Finset.univ.filter (fun j ↦ x j = x i)
  calc
    _ = ∑ j ∈ I, (d j)^(1/t) := by
      rw [show (∑ j ∈ I, (d j)^(1/t)) = ∑ _j ∈ I, R^(1/t) from
        Finset.sum_congr rfl fun j hj ↦ by rw [h j (Finset.mem_filter.mp hj).2]]
      simp [SG4HeldSdSkew.count,I,nsmul_eq_mul]
    _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ I)
      (fun j _ _ ↦ rpow_nonneg (hd j) _)

private theorem half_tail {n : ℕ} (hn : 0 < n) {d : Fin n → ℝ} {R m t : ℝ}
    (hR : 0 < R) (ht : 0 < t) (htm : t ≤ m)
    (hm : m*R^(1/t) ≤ meanPower d t) :
    halfProfile d t < R⁻¹^n := by
  have hm' := ht.trans_le htm
  have hp := rpow_pos_of_pos hR (1/t)
  have hd : 0 < meanPower d t := (mul_pos hm' hp).trans_le hm
  have hh := log_le_log (mul_pos hm' hp) hm
  rw [log_mul hm'.ne' hp.ne',log_rpow hR] at hh
  have h := mul_le_mul_of_nonneg_left hh ht.le
  have he : t*(log m+(1/t)*log R)=t*log m+log R := by field_simp
  rw [he] at h
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [← exp_log (inv_pos.mpr hR), ← exp_nat_mul, log_inv, halfProfile,log_rpow hd]
  exact exp_lt_exp.mpr (mul_lt_mul_of_pos_left (by linarith [extreme_tail_negative ht htm]) hN)

private theorem screen {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (i j : Fin n) (hij : x i < x j) (hx : ∀ k, x k ∈ Icc (x i) (x j))
    {p : Chart} (hp : p ∈ finite) (cells : Set (ℝ × ℝ)) :
    let m := min (SG4HeldSdSkew.count x (x i)) (SG4HeldSdSkew.count x (x j))/(n : ℝ)
    ((x j-x i)⁻¹^n < value x p) →
    (∀ t ∈ Icc m 1, ∃ c ∈ cells, 0 < c.1 ∧ t ∈ Icc c.1 c.2) →
    (∀ c ∈ cells,
      cellBound (fun k ↦ x k-x i) c.1 c.2 < value x p ∧
      cellBound (fun k ↦ x j-x k) c.1 c.2 < value x p) →
    ∃ q ∈ finite, IsMaxOn (value x) finite q := by
  intro m hU hc hB
  let l (k : Fin n) := x j-x k
  let r (k : Fin n) := x k-x i
  let R := x j-x i
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hl (k : Fin n) : 0 ≤ l k := sub_nonneg.mpr (hx k).2
  have hr (k : Fin n) : 0 ≤ r k := sub_nonneg.mpr (hx k).1
  have hR : 0 < R := sub_pos.mpr hij
  have hH : ∀ v ∈ halfHeights x i j, v ≤ value x p := by
    rintro v ⟨t,ht,rfl | rfl⟩
    · by_cases h : t ≤ m
      · have he := extreme_mean_lower hn x r hr j (R := R)
          (fun k hk ↦ by dsimp [r,R]; rw [hk]) t
        have hm : m*R^(1/t) ≤ _ := (mul_le_mul_of_nonneg_right
          (div_le_div_of_nonneg_right (min_le_right _ _) hN.le)
          (rpow_nonneg hR.le (1/t))).trans he
        exact ((half_tail hn hR ht.1 h hm).trans hU).le
      · obtain ⟨c,hc',hlo,htc⟩ := hc t ⟨(le_of_not_ge h),ht.2⟩
        exact (half_cell_bound hn r hr ⟨j,hR⟩ hlo htc |>.trans (hB c hc').1.le)
    · by_cases h : t ≤ m
      · have he := extreme_mean_lower hn x l hl i (R := R)
          (fun k hk ↦ by dsimp [l,R]; rw [hk]) t
        have hm : m*R^(1/t) ≤ _ := (mul_le_mul_of_nonneg_right
          (div_le_div_of_nonneg_right (min_le_left _ _) hN.le)
          (rpow_nonneg hR.le (1/t))).trans he
        exact ((half_tail hn hR ht.1 h hm).trans hU).le
      · obtain ⟨c,hc',hlo,htc⟩ := hc t ⟨(le_of_not_ge h),ht.2⟩
        exact (half_cell_bound hn l hl ⟨i,hR⟩ hlo htc |>.trans (hB c hc').2.le)
  have hbound := max_le hU.le (csSup_le (half_nonempty x i j) hH)
  rcases allFree_criterion_failure hn x with ⟨c,hc,_,_⟩ | ⟨_,hF,hiff,_⟩
  · exact (hij.ne ((hc i).trans (hc j).symm)).elim
  · rw [hF.unique (face_benchmark hn x i j hij hx),domain_none] at hiff
    exact hiff.mpr ⟨p,hp,hbound⟩

/-- Constants collapse. Otherwise the geometric comparison is exact,
including equality with either half profile or the range uniform. At the
explicit six-observation deformation boundary, equality is attained. -/
theorem allFree_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ((∃ c, (∀ i, x i = c) ∧
      Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ finite, IsMaxOn (value x) finite p) ∨
    (∃ i j, x i < x j ∧ (∀ k, x k ∈ Icc (x i) (x j)) ∧
      ((∃ p ∈ finite, IsMaxOn (value x) finite p) ↔
        ∃ p ∈ finite, max ((x j-x i)⁻¹^n) (sSup (halfHeights x i j)) ≤ value x p))) ∧
    (let a := sSup {a ∈ Icc (0 : ℝ) 1 |
      ∃ p ∈ finite, 1 < value (SG4Deformation.sample a) p}
     a ∈ Ioo (0 : ℝ) 1 ∧
        ∃ p ∈ finite, IsMaxOn (value (SG4Deformation.sample a)) finite p ∧
          value (SG4Deformation.sample a) p = 1) ∧
    (∀ (i j : Fin n), x i < x j → (∀ k, x k ∈ Icc (x i) (x j)) →
      ∀ p ∈ finite, ∀ cells : Set (ℝ × ℝ),
      let m := min (SG4HeldSdSkew.count x (x i)) (SG4HeldSdSkew.count x (x j))/(n : ℝ)
      ((x j-x i)⁻¹^n < value x p) →
      (∀ t ∈ Icc m 1, ∃ c ∈ cells, 0 < c.1 ∧ t ∈ Icc c.1 c.2) →
      (∀ c ∈ cells,
        cellBound (fun k ↦ x k-x i) c.1 c.2 < value x p ∧
        cellBound (fun k ↦ x j-x k) c.1 c.2 < value x p) →
      ∃ q ∈ finite, IsMaxOn (value x) finite q) := by
  refine ⟨?_,?_,fun i j hij hx _ hp cells ↦ screen hn x i j hij hx hp cells⟩
  · rcases allFree_criterion_failure hn x with h | ⟨hne,hF,hiff,_⟩
    · exact Or.inl (by simpa only [domain_none] using h)
    · let k : Fin n := ⟨0,hn⟩
      obtain ⟨i,_,hmin⟩ := Finset.exists_min_image Finset.univ x ⟨k,Finset.mem_univ _⟩
      obtain ⟨j,_,hmax⟩ := Finset.exists_max_image Finset.univ x ⟨k,Finset.mem_univ _⟩
      have hx (l : Fin n) : x l ∈ Icc (x i) (x j) :=
        ⟨hmin l (Finset.mem_univ _),hmax l (Finset.mem_univ _)⟩
      have hij : x i < x j := by
        apply lt_of_le_of_ne (hx i).2
        intro e
        obtain ⟨a,b,hab⟩ := hne
        have he (l : Fin n) : x l = x i :=
          le_antisymm ((hx l).2.trans_eq e.symm) (hx l).1
        exact hab ((he a).trans (he b).symm)
      have he := hF.unique (face_benchmark hn x i j hij hx)
      rw [he, domain_none] at hiff
      exact Or.inr ⟨i,j,hij,hx,hiff⟩
  · dsimp only
    exact ⟨AF3GEDEquality.equality_example.1,AF3GEDEquality.equality_example.2.1⟩

end
end UnivariateML.AF3GEDCriterion
end
