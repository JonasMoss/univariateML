module

public import UnivariateML.Family.AF3StudentCriterion
public import UnivariateML.Family.CT1StudentCertificates
public import Mathlib.Analysis.Complex.ExponentialBounds
public import UnivariateML.Generic.CT1GammaHalf
public import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.longLine false
set_option linter.style.whitespace false

/-! The rational twenty-observation Student witness.
The sample is spelled out here because the earlier feasibility module
does not export the list underlying its normalized sample. -/

@[expose] public section

namespace UnivariateML.CT1StudentWitness

open Real Set Finset SS3AllFree CT1StudentData CT1StudentShapeTwo CT1StudentCertificates

noncomputable section

/-- The integer observations shifted by 67 and rescaled by 152. -/
@[no_expose] def sample (i : Fin 20) : ℝ := (observations i : ℝ)/152

private theorem count_le (i : Fin 20) :
    (univ.filter fun j ↦ observations j = observations i).card ≤ 3 := by
  revert i
  decide

private theorem exponent_pos (y : ℝ) : 0 < TDist.exponent sample y 2 := by
  classical
  have hc : TDist.multiplicity sample y ≤ 3 := by
    by_cases h : ∃ i, sample i = y
    · obtain ⟨i,rfl⟩ := h
      have he : (univ.filter fun j ↦ sample j = sample i) =
          (univ.filter fun j ↦ observations j = observations i) := by
        ext j
        simp only [mem_filter,Finset.mem_univ,true_and]
        change (observations j : ℝ)/152 = (observations i : ℝ)/152 ↔ _
        constructor
        · intro h
          have he : (observations j : ℝ) = (observations i : ℝ) := by linarith
          exact_mod_cast he
        · exact fun h ↦ by rw [h]
      rw [TDist.multiplicity, he]
      exact count_le i
    · have he : (univ.filter fun j ↦ sample j = y) = ∅ := by
        ext j
        simp only [mem_filter,Finset.mem_univ,true_and,Finset.notMem_empty,iff_false]
        exact fun hx ↦ h ⟨j,hx⟩
      simp [TDist.multiplicity, he]
  have hc' : (TDist.multiplicity sample y : ℝ) ≤ 3 := by exact_mod_cast hc
  unfold TDist.exponent
  norm_num
  linarith

private theorem ordinary_width {n : ℕ} (x : Fin n → ℝ) (c : ℝ)
    {q a b : ℝ} (hq : 0 < q) (ha : 0 < a) (hb : 0 < b) :
    objective x (c,a+b,q,a/(a+b)) =
      exp ((n : ℝ)*(log 2+TDist.logNormalizer q-log (a+b)) -
        (q+1)/2*∑ i, log (1+(x i-c)^2 / (q*(if x i < c then a else b)^2))) := by
  have hab : 0 < a+b := add_pos ha hb
  have hs := sqrt_pos.mpr hq
  let A := SS3HeldSkew.denominatorInverse (a+b) q
  have hA : 0 < A := one_div_pos.mpr (mul_pos hs hab)
  have hpeak : TwoPieceStudent.logPeak q + log A = log 2+TDist.logNormalizer q-log (a+b) := by
    unfold TwoPieceStudent.logPeak A SS3HeldSkew.denominatorInverse
    rw [one_div,log_inv,log_mul hs.ne' hab.ne',log_sqrt hq.le]
    ring
  unfold objective SS3HeldSkew.objective SS3HeldShapeSkew.value SS3HeldShapeSkew.logLik
  change exp ((n : ℝ)*(TwoPieceStudent.logPeak q + log A) -
    (q+1)/2*∑ i, SS3HeldShapeSkew.loss (a/(a+b)) ((x i-c)*A)) = _
  rw [hpeak]
  congr 3
  apply sum_congr rfl
  intro i _
  unfold SS3HeldShapeSkew.loss TwoPieceStudent.side
  have hsquare {r v : ℝ} (hv : 0 < v) :
      (r*A/(v/(a+b)))^2 = r^2/(q*v^2) := by
    rw [show r*A/(v/(a+b)) = r/(sqrt q*v) by
      dsimp [A,SS3HeldSkew.denominatorInverse]
      field_simp [hv.ne',hab.ne',hs.ne']]
    rw [div_pow,mul_pow,sq_sqrt hq.le]
  by_cases h : x i < c
  · rw [if_pos (mul_neg_of_neg_of_pos (sub_neg.mpr h) hA),if_pos h,hsquare ha]
  · rw [if_neg (not_lt_of_ge (mul_nonneg (sub_nonneg.mpr (le_of_not_gt h)) hA.le)),
      if_neg h,show 1-a/(a+b)=b/(a+b) by field_simp [hab.ne']; ring,hsquare hb]

private theorem peak_eq {q : ℝ} (hq : 0 < q) :
    log 2 + TDist.logNormalizer q =
      log (4 * CT1GammaHalf.ratio (q/2)/(q*π))/2 := by
  have hx : 0 < q/2 := by positivity
  have hb : 0 < q/2+1/2 := by positivity
  have ha := Gamma_pos_of_pos hx
  have hg := Gamma_pos_of_pos hb
  have hr : 0 < CT1GammaHalf.ratio (q/2) := by
    unfold CT1GammaHalf.ratio
    exact sq_pos_of_pos (div_pos hg ha)
  unfold TDist.logNormalizer
  rw [log_div (by positivity) (by positivity),
    log_mul (by norm_num : (4:ℝ) ≠ 0) hr.ne',
    show (4:ℝ)=2^2 by norm_num, log_pow, CT1GammaHalf.ratio, log_pow,
    log_div hg.ne' ha.ne', show (q+1)/2 = q/2+1/2 by ring]
  norm_num
  <;> ring

private theorem peak_lower {q r : ℝ} (hq : 0 < q) (hr : 0 < r)
    (h : r ≤ CT1GammaHalf.ratio (q/2)) :
    log (4*r/(q*3.14159265358979323847))/2 ≤ log 2+TDist.logNormalizer q := by
  rw [peak_eq hq]
  apply div_le_div_of_nonneg_right _ (by norm_num)
  apply log_le_log (by positivity)
  calc
    _ ≤ 4*r/(q*π) := div_le_div_of_nonneg_left (by positivity) (by positivity)
      (mul_le_mul_of_nonneg_left pi_lt_d20.le hq.le)
    _ ≤ _ := by gcongr

private theorem log_box {x y lo hi : ℚ} {k : ℤ}
    (hy : 1 ≤ y) (hx : x = 2^k*y)
    (hl : lo ≤ (k : ℚ) * (if k < 0 then CT1RationalLog.upper 2 14
      else CT1RationalLog.lower 2 14) + CT1RationalLog.lower y 14)
    (hu : (k : ℚ) * (if k < 0 then CT1RationalLog.lower 2 14
      else CT1RationalLog.upper 2 14) + CT1RationalLog.upper y 14 ≤ hi) :
    (lo : ℝ) ≤ log (x : ℝ) ∧ log (x : ℝ) ≤ (hi : ℝ) := by
  have h := CT1RationalLog.reduced_bounds hy hx 14
  have hl' : (lo : ℝ) ≤
      ((k : ℝ) * (if k < 0 then CT1RationalLog.upper 2 14
      else CT1RationalLog.lower 2 14 : ℚ)) + CT1RationalLog.lower y 14 := by
    exact_mod_cast hl
  have hu' : ((k : ℝ) * (if k < 0 then CT1RationalLog.lower 2 14
      else CT1RationalLog.upper 2 14 : ℚ)) + CT1RationalLog.upper y 14 ≤ (hi : ℝ) := by
    exact_mod_cast hu
  exact ⟨hl'.trans h.1, h.2.trans hu'⟩

set_option maxHeartbeats 3000000 in
/-- The prescribed rational witness is in the all-free chart and its
product likelihood exceeds the exponential of `20 * 0.11909450`. -/
theorem sample_witness_lower :
    AF3StudentCriterion.sampleWitness ∈ domain ∧
      exp (20 * (0.11909450 : ℝ)) <
        objective sample AF3StudentCriterion.sampleWitness := by
  refine ⟨AF3StudentCriterion.exact_sample_feasible.2, ?_⟩
  have he : AF3StudentCriterion.sampleWitness =
      (77/200, 111713/10^6 + 143348/10^6, 41/20,
       (111713/10^6)/(111713/10^6 + 143348/10^6)) := by
    norm_num [AF3StudentCriterion.sampleWitness]
  rw [he, ordinary_width sample (77/200) (by norm_num) (by norm_num) (by norm_num)]
  apply exp_lt_exp.mpr
  have hratio : (1264873492189/1562500000000) ≤ CT1GammaHalf.ratio (41/20/2) := by
    refine le_trans ?_ (CT1GammaHalf.shifted_bounds (x := 41/20/2) (by norm_num) 96).1
    norm_num [prod_range_succ]
  have hp := peak_lower (q := 41/20) (r := (1264873492189/1562500000000)) (by norm_num) (by norm_num) hratio
  have hpeak := (log_box (x := (6476152280007680000000/12880529879718152277727)) (y := (12952304560015360000000/12880529879718152277727))
    (k := -1) (lo := (-68759030950453/100000000000000)) (hi := (-3437951547521/5000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).1
  have hw := (log_box (x := (255061/1000000)) (y := (255061/250000))
    (k := -2) (lo := (-27325050934903/20000000000000)) (hi := (-4269539208577/3125000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h0 := (log_box (x := (70942276921/10442276921)) (y := (70942276921/41769107684))
    (k := 2) (lo := (766401556283/400000000000)) (hi := (191600389070801/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h1 := (log_box (x := (648397936455569/184713436455569)) (y := (648397936455569/369426872911138))
    (k := 1) (lo := (15696237191513/12500000000000)) (hi := (125569897532137/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h2 := (log_box (x := (11147205767209/4505205767209)) (y := (11147205767209/9010411534418))
    (k := 1) (lo := (45297764867427/50000000000000)) (hi := (90595529734887/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h3 := (log_box (x := (291897936455569/184713436455569)) (y := (291897936455569/184713436455569))
    (k := 0) (lo := (2287992882317/5000000000000)) (hi := (9151971529271/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h4 := (log_box (x := (226185436455569/184713436455569)) (y := (226185436455569/184713436455569))
    (k := 0) (lo := (20254954610609/100000000000000)) (hi := (316483665791/1562500000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h5 := (log_box (x := (219297936455569/184713436455569)) (y := (219297936455569/184713436455569))
    (k := 0) (lo := (17162561367457/100000000000000)) (hi := (1072660085467/6250000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h6 := (log_box (x := (19013284711769/19008784711769)) (y := (19013284711769/19008784711769))
    (k := 0) (lo := (23670463439/100000000000000)) (hi := (11835231727/50000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h7 := (log_box (x := (19051565961769/19008784711769)) (y := (19051565961769/19008784711769))
    (k := 0) (lo := (112403767333/50000000000000)) (hi := (224807534681/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h8 := (log_box (x := (19128909711769/19008784711769)) (y := (19128909711769/19008784711769))
    (k := 0) (lo := (314978131409/50000000000000)) (hi := (629956262833/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h9 := (log_box (x := (19245315961769/19008784711769)) (y := (19245315961769/19008784711769))
    (k := 0) (lo := (618323944929/50000000000000)) (hi := (1236647889873/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h10 := (log_box (x := (20413284711769/19008784711769)) (y := (20413284711769/19008784711769))
    (k := 0) (lo := (1425693494003/20000000000000)) (hi := (712846747003/10000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h11 := (log_box (x := (29776565961769/19008784711769)) (y := (29776565961769/19008784711769))
    (k := 0) (lo := (44882048146767/100000000000000)) (hi := (22441024073391/50000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h12 := (log_box (x := (31689065961769/19008784711769)) (y := (31689065961769/19008784711769))
    (k := 0) (lo := (511070473477/1000000000000)) (hi := (10221409469543/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h13 := (log_box (x := (37153909711769/19008784711769)) (y := (37153909711769/19008784711769))
    (k := 0) (lo := (33508389064657/50000000000000)) (hi := (6701677812933/10000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h14 := (log_box (x := (43595315961769/19008784711769)) (y := (43595315961769/38017569423538))
    (k := 1) (lo := (830048486949/1000000000000)) (hi := (83004848694933/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h15 := (log_box (x := (151878909711769/19008784711769)) (y := (151878909711769/76035138847076))
    (k := 2) (lo := (51954558278907/25000000000000)) (hi := (103909116557841/50000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h16 := (log_box (x := (12815540569/1284290569)) (y := (12815540569/10274324552))
    (k := 3) (lo := (230045206193651/100000000000000)) (hi := (5751130154843/2500000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  norm_num [sample, observations, Fin.sum_univ_succ] at *
  linarith only [hp, hpeak, hw, h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16]

private def roots : Fin 64 → ℕ × ℕ :=
  ![
    (0,609), (23,597), (36,585), (47,574), (58,562), (67,550), (76,538), (84,526),
    (92,515), (99,503), (107,491), (115,480), (124,468), (132,457), (141,445), (149,434),
    (158,423), (167,412), (176,401), (185,390), (194,380), (204,370), (213,360), (223,351),
    (233,342), (243,333), (253,325), (264,316), (275,308), (287,300), (300,292), (312,284),
    (325,276), (337,268), (350,261), (363,254), (376,247), (389,240), (401,233), (414,226),
    (427,219), (440,212), (453,205), (466,198), (479,190), (492,183), (504,175), (517,167),
    (530,159), (542,151), (555,142), (567,134), (579,125), (592,116), (604,106), (616,97),
    (628,87), (640,77), (651,67), (663,58), (675,47), (686,36), (698,23), (709,0)]

set_option maxRecDepth 20000 in
set_option maxHeartbeats 4000000 in
private theorem check_roots (i : Fin 64) :
    let l : ℚ := (i.val : ℚ)/64
    let r : ℚ := ((i.val : ℚ)+1)/64
    let a : ℚ := ((roots i).1 : ℚ)/1000
    let b : ℚ := ((roots i).2 : ℚ)/1000
    57/100 ≤ a+b ∧
      a^3 ≤ (∑ j, (max (l - (observations j : ℚ)/152) 0)^2)/20 ∧
      b^3 ≤ (∑ j, (max ((observations j : ℚ)/152 - r) 0)^2)/20 := by
  fin_cases i <;> norm_num [roots,observations,Fin.sum_univ_succ,max_def]

private theorem cbrt_lower {a b : ℝ} (ha : 0 ≤ a) (h : a^3 ≤ b) :
    a ≤ b^(1/3 : ℝ) := by
  have he := rpow_le_rpow (pow_nonneg ha 3) h (by norm_num : (0:ℝ) ≤ 1/3)
  rw [← rpow_natCast, ← rpow_mul ha] at he
  norm_num at he
  exact he

private theorem cover_normal_grid {c : ℝ} (hc : c ∈ Set.Icc (0 : ℝ) 1) :
    ∃ i : Fin 64, c ∈ Set.Icc ((i.val : ℝ)/64) (((i.val : ℝ)+1)/64) := by
  rcases hc.2.eq_or_lt with h | h
  · subst c
    exact ⟨63,by norm_num⟩
  · let j := ⌊64*c⌋₊
    have hc₀ := mul_nonneg (by norm_num : (0:ℝ) ≤ 64) hc.1
    have hj : j < 64 := (Nat.floor_lt hc₀).2 (by norm_num; linarith)
    refine ⟨⟨j,hj⟩, ?_, ?_⟩
    · apply (div_le_iff₀ (by norm_num : (0:ℝ) < 64)).2
      simpa [j,mul_comm] using Nat.floor_le hc₀
    · apply (le_div_iff₀ (by norm_num : (0:ℝ) < 64)).2
      simpa [j,mul_comm] using (Nat.lt_floor_add_one (64*c)).le

/-- Sixty-four exact join cells cover the normal face on the observed
range. Their common upper bound is below the prescribed witness. -/
theorem normal_cover :
    ∀ c ∈ Set.Icc (0 : ℝ) 1, ∃ l r, c ∈ Set.Icc l r ∧
      ((∃ i, sample i < l) ∨ (∃ i, r < sample i)) ∧
      AF3StudentCriterion.normalCellUpper sample l r ≤ exp (20 * (0.11909450 : ℝ)) := by
  intro c hc
  obtain ⟨i, hi⟩ := cover_normal_grid hc
  let l : ℝ := (i.val : ℝ)/64
  let r : ℝ := ((i.val : ℝ)+1)/64
  let a : ℝ := ((roots i).1 : ℝ)/1000
  let b : ℝ := ((roots i).2 : ℝ)/1000
  have hR : 57/100 ≤ a+b ∧
      a^3 ≤ (∑ j, (max (l-sample j) 0)^2)/20 ∧
      b^3 ≤ (∑ j, (max (sample j-r) 0)^2)/20 := by
    dsimp [a,b,l,r,sample]
    constructor
    · have h := (Rat.cast_le (K := ℝ)).2 (check_roots i).1
      simpa using h
    constructor
    · have h := (Rat.cast_le (K := ℝ)).2 (check_roots i).2.1
      simpa using h
    · have h := (Rat.cast_le (K := ℝ)).2 (check_roots i).2.2
      push_cast at h
      simpa using h
  have hSum := hR.1.trans (add_le_add (cbrt_lower (by positivity) hR.2.1)
    (cbrt_lower (by positivity) hR.2.2))
  refine ⟨l,r,hi,?_,?_⟩
  · by_cases hz : i.val = 0
    · right
      exact ⟨19,by norm_num [r,hz,sample,observations]⟩
    · left
      refine ⟨0,?_⟩
      norm_num [sample,observations,l]
      exact Nat.pos_of_ne_zero hz
  · unfold AF3StudentCriterion.normalCellUpper
    apply exp_le_exp.mpr
    have hl := log_le_log (by norm_num : (0:ℝ) < 57/100) hSum
    have hp := log_le_log (by norm_num : (0:ℝ) < 6283/1000)
      (show (6283/1000 : ℝ) ≤ 2*π by linarith [pi_gt_d4])
    have hRoot := (log_box (x := (57/100)) (y := (57/50))
      (k := -1) (lo := (-7026486476921/12500000000000)) (hi := (-11242378363067/20000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).1
    have hPi := (log_box (x := (6283/1000)) (y := (6283/4000))
      (k := 2) (lo := (183784757342059/100000000000000)) (hi := (18378475734211/10000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).1
    have hTwo := (log_box (x := (2/1)) (y := (2/1))
      (k := 0) (lo := (34657359027993/50000000000000)) (hi := (17328679514001/25000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num at hRoot hPi hTwo ⊢
    linarith only [hl,hp,hRoot,hPi,hTwo]

private theorem ratSample_cast (i : Fin 20) : (ratSample i : ℝ) = sample i := by
  simp [ratSample,sample]

private theorem retained_cast (l r : ℚ) (i : Fin 20) :
    (retained l r i : ℝ) =
      if sample i < (l : ℝ) then (l : ℝ)-sample i else max (sample i-(r : ℝ)) 0 := by
  unfold retained
  by_cases h : ratSample i < l
  · have hh : sample i < (l : ℝ) := by rw [← ratSample_cast]; exact_mod_cast h
    simp [h,hh,ratSample_cast]
  · have hh : ¬sample i < (l : ℝ) := by rw [← ratSample_cast]; exact_mod_cast h
    simp [h,hh,Rat.cast_max,ratSample_cast]

private theorem omega_cast (q l : ℚ) (p : Fin 20 → ℚ) :
    ((omega q l p : ℚ) : ℝ) = (((q : ℝ)+1)/20)*
      ∑ i, if sample i < (l : ℝ) then (p i : ℝ) else 0 := by
  unfold omega
  push_cast
  congr 1
  apply sum_congr rfl
  intro i _
  by_cases hi : ratSample i < l
  · have hi' : sample i < (l : ℝ) := by rw [← ratSample_cast]; exact_mod_cast hi
    simp [hi,hi']
  · have hi' : ¬sample i < (l : ℝ) := by rw [← ratSample_cast]; exact_mod_cast hi
    simp [hi,hi']

private theorem entropy_lower {p : ℚ} (h₀ : 0 ≤ p) (h₁ : p ≤ 1) :
    (entropyLower p : ℝ) ≤ binEntropy (p : ℝ) := by
  have hp : 0 ≤ (p : ℝ) := by exact_mod_cast h₀
  have hq : 0 ≤ 1-(p : ℝ) := by exact_mod_cast sub_nonneg.mpr h₁
  have h := mul_le_mul_of_nonneg_left (CT1LogReplay.le_logUpper h₀) hp
  have h' := mul_le_mul_of_nonneg_left (CT1LogReplay.le_logUpper (sub_nonneg.mpr h₁)) hq
  unfold entropyLower
  rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
  simp only [negMulLog_def]
  push_cast at h' ⊢
  linarith only [h,h']

private theorem peak_two : log 2 + TDist.logNormalizer 2 = -log 2/2 := by
  rw [peak_eq (by norm_num : (0:ℝ) < 2)]
  norm_num
  have he : CT1GammaHalf.ratio 1 = π/4 := by
    unfold CT1GammaHalf.ratio
    rw [show (1:ℝ)+1/2=1/2+1 by ring,Gamma_add_one (by norm_num : (1/2:ℝ) ≠ 0),
      Gamma_one,Gamma_one_half_eq,div_one,mul_pow,sq_sqrt pi_pos.le]
    ring
  rw [he,show 4*(π/4)/(2*π)=(2:ℝ)⁻¹ by field_simp [pi_ne_zero],log_inv]

private theorem dual_log_sound {q l r C H : ℚ} (hq : 0 < q) {p : Fin 20 → ℚ}
    (hp : DualPass q l r C H p) (hPeak : log 2+TDist.logNormalizer (q : ℝ) ≤ (C : ℝ)) :
    let d := fun i ↦ if sample i < (l : ℝ) then (l : ℝ)-sample i else
      max (sample i-(r : ℝ)) 0
    let w := ((q : ℝ)+1)/20*∑ i, if sample i < (l : ℝ) then (p i : ℝ) else 0
    log 2+TDist.logNormalizer (q : ℝ)-binEntropy w -
      ((q : ℝ)+1)/40*∑ i, ((p i : ℝ)*log ((d i)^2/(q : ℝ))+binEntropy (p i : ℝ)) ≤
      (H : ℝ) := by
  intro d w
  have hq' : 0 < (q : ℝ) := by exact_mod_cast hq
  have hw := entropy_lower hp.2.2.1 hp.2.2.2.1
  rw [omega_cast] at hw
  have hi (i : Fin 20) :
      ((p i*CT1LogReplay.logLower ((retained l r i)^2/q)+entropyLower (p i) : ℚ) : ℝ) ≤
        (p i : ℝ)*log ((d i)^2/(q : ℝ))+binEntropy (p i : ℝ) := by
    have hl := CT1LogReplay.logLower_le (x := (retained l r i)^2/q) (by positivity)
    push_cast at hl
    rw [retained_cast] at hl
    have hpi : 0 ≤ (p i : ℝ) := by exact_mod_cast (hp.1 i).1
    push_cast
    exact add_le_add (mul_le_mul_of_nonneg_left hl hpi) (entropy_lower (hp.1 i).1 (hp.1 i).2.1)
  have hle := sum_le_sum (s := univ) fun i _ ↦ hi i
  push_cast at hle
  have hc : (dualUpper q l r C p : ℝ) ≤ (H : ℝ) := by exact_mod_cast hp.2.2.2.2
  unfold dualUpper at hc
  push_cast at hc
  apply le_trans _ hc
  have hsum := mul_le_mul_of_nonneg_left hle (show 0 ≤ ((q : ℝ)+1)/40 by positivity)
  change (entropyLower (omega q l p) : ℝ) ≤ binEntropy w at hw
  exact sub_le_sub (sub_le_sub hPeak hw) hsum

private theorem dual_cell_sound {l r : ℚ} {p : Fin 20 → ℚ}
    (h : DualPass 2 l r (-0.3465735901 : ℚ) 0.11909450 p) :
    (∀ i, (p i : ℝ) ∈ Set.Icc (0 : ℝ) 1) ∧
    (∀ i, (if sample i < (l : ℝ) then (l : ℝ)-sample i else
      max (sample i-(r : ℝ)) 0) = 0 → (p i : ℝ) = 0) ∧
    (∑ i, (p i : ℝ)) = (20 : ℝ)/3 ∧
    AF3StudentCriterion.dualCellUpper sample (l : ℝ) (r : ℝ) (fun i ↦ (p i : ℝ))
      ≤ exp (20 * (0.11909450 : ℝ)) := by
  have hC : log 2 + TDist.logNormalizer 2 ≤ (-0.3465735901 : ℝ) := by
    rw [peak_two]
    linarith only [log_two_gt_d9]
  refine ⟨fun i ↦ ⟨by exact_mod_cast (h.1 i).1, by exact_mod_cast (h.1 i).2.1⟩, ?_, ?_, ?_⟩
  · intro i hi
    rw [← retained_cast] at hi
    exact_mod_cast (h.1 i).2.2 (by exact_mod_cast hi)
  · have hm := congrArg (fun x : ℚ ↦ (x : ℝ)) h.2.1
    push_cast at hm
    norm_num at hm
    exact hm
  · have hC' : log 2 + TDist.logNormalizer 2 ≤ ((-0.3465735901 : ℚ) : ℝ) := by
      norm_num at hC ⊢
      exact hC
    have he := dual_log_sound (by norm_num : (0 : ℚ) < 2) h hC' 
    unfold AF3StudentCriterion.dualCellUpper
    apply exp_le_exp.mpr
    norm_num at he ⊢
    linarith only [he]

private theorem dual_cover_sound {l r : ℚ} (cover : DualCover l r) {c : ℝ}
    (hc : c ∈ Set.Icc (l : ℝ) (r : ℝ)) :
    ∃ l r : ℝ, c ∈ Set.Icc l r ∧ ∃ v : Fin 20 → ℝ,
      (∀ i, v i ∈ Set.Icc 0 1) ∧
      (∀ i, (if sample i < l then l-sample i else max (sample i-r) 0)=0 → v i=0) ∧
      (∑ i, v i)=(20:ℝ)/3 ∧
      AF3StudentCriterion.dualCellUpper sample l r v ≤ exp (20 * (0.11909450 : ℝ)) := by
  induction cover with
  | @cell l r p h =>
    exact ⟨l,r,hc,fun i ↦ (p i : ℝ),dual_cell_sound h⟩
  | @split l m r _ _ ha hb =>
    by_cases ht : c ≤ (m : ℝ)
    · exact ha ⟨hc.1,ht⟩
    · exact hb ⟨le_of_not_ge ht,hc.2⟩

private theorem sample_mem (i : Fin 20) : sample i ∈ Set.Icc (0 : ℝ) 1 := by
  have hc : ∀ i : Fin 20, observations i ≤ 152 := by decide
  unfold sample
  constructor
  · positivity
  · rw [div_le_one (by norm_num)]
    exact_mod_cast hc i

private theorem sample_zero : sample 0 = 0 := by norm_num [sample,observations]
private theorem sample_one : sample 19 = 1 := by norm_num [sample,observations]

private theorem low_eq {f : Fin 20 → ℝ} {a : ℝ} {i : Fin 20} (he : f i = a)
    (hl : ∀ j, a ≤ f j) : SS3HeldShapeSd.low f (by decide) = a := by
  apply le_antisymm
  · rw [← he,SS3HeldShapeSd.low]
    exact min'_le _ _ (mem_image_of_mem _ (Finset.mem_univ _))
  · have hm := min'_mem (univ.image f) ⟨f 0,mem_image_of_mem _ (Finset.mem_univ _)⟩
    obtain ⟨j,_,hj⟩ := mem_image.mp hm
    change f j = SS3HeldShapeSd.low f (by decide) at hj
    rw [← hj]
    exact hl j

private def ratHalf (left : Bool) (i : Fin 20) : ℚ :=
  if left then 1-ratSample i else ratSample i

private theorem ratHalf_cast (left : Bool) (i : Fin 20) :
    (ratHalf left i : ℝ) = AF3StudentBounds.halfDistances sample (by decide) left i := by
  cases left
  · have h := low_eq sample_zero (fun j ↦ (sample_mem j).1)
    simp [ratHalf,ratSample_cast,AF3StudentBounds.halfDistances,h]
  · have h := low_eq (f := fun j ↦ -sample j) (i := 19) (a := -1)
      (by rw [sample_one]) (fun j ↦ neg_le_neg (sample_mem j).2)
    simp [ratHalf,ratSample_cast,AF3StudentBounds.halfDistances,h]
    <;> ring

private def halfFactor (a : ℚ) (b : Option ℚ) : ℚ := a*(1+1/b.getD 0)/2

private def halfScore (left : Bool) (a k s : ℚ) : ℚ :=
  -20 + 2*k*∑ i, (ratHalf left i)^2/(a*s^2+(ratHalf left i)^2)

private def halfUpper (left : Bool) (a k L U : ℚ) : ℚ :=
  (-0.2257 : ℚ)-CT1LogReplay.logLower L-
    k/20*∑ i, CT1LogReplay.logLower (1+(ratHalf left i)^2/(a*U^2))

private def HalfPass (left : Bool) (a : ℚ) (b : Option ℚ) (L U : ℚ) : Prop :=
  2 ≤ a ∧ (∀ q ∈ b.toList, a ≤ q) ∧ 0 < L ∧ L ≤ U ∧
    0 ≤ halfScore left a (halfFactor a b) L ∧ halfScore left a (halfFactor a b) U ≤ 0 ∧
    halfUpper left a (halfFactor a b) L U ≤ 0.11909450

private instance (left : Bool) (a : ℚ) (b : Option ℚ) (L U : ℚ) :
    Decidable (HalfPass left a b L U) := by
  unfold HalfPass
  infer_instance

private theorem normal_peak_upper : log 2-log (2*π)/2 ≤ (-0.2257 : ℝ) := by
  have hPi := (log_box (x := 6283/1000) (y := 6283/4000)
    (k := 2) (lo := 1.83784757342) (hi := 1.83784757343)
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).1
  have hp := log_le_log (by norm_num : (0:ℝ) < 6283/1000)
    (show (6283/1000 : ℝ) ≤ 2*π by linarith [pi_gt_d4])
  norm_num at hPi
  linarith only [hp,hPi,log_two_lt_d9]

private theorem half_pass_sound {left : Bool} {a : ℚ} {b : Option ℚ} {L U : ℚ}
    (h : HalfPass left a b L U) :
    AF3StudentCriterion.halfCellCertified (AF3StudentBounds.halfDistances sample (by decide) left)
      (a : ℝ) (b.map (fun t : ℚ ↦ (t : ℝ))) (L : ℝ) (U : ℝ) (exp (20 * (0.11909450 : ℝ))) := by
  let d := AF3StudentBounds.halfDistances sample (by decide) left
  let k := halfFactor a b
  let C := log 2 + ((b.map (fun t : ℚ ↦ (t : ℝ))).elim (-(log (2*π)/2)) TDist.logNormalizer)
  have hk :
      (k : ℝ) = (a : ℝ)*(1+1/((b.map (fun t : ℚ ↦ (t : ℝ))).getD 0))/2 := by
    cases b <;> simp [k,halfFactor]
  have hC : C ≤ (-0.2257 : ℝ) := by
    cases b with
    | none => simpa [C,sub_eq_add_neg] using normal_peak_upper
    | some b =>
      have hb : 0 < (b : ℝ) := by
        have hh := h.1.trans (h.2.1 b (by simp))
        have hp : 0 < b := (by norm_num : (0:ℚ) < 2).trans_le hh
        exact_mod_cast hp
      have he := AF3StudentGamma.normalizer_mono_bound.2 (b : ℝ) hb
      simp only [C,Option.map_some,Option.elim_some]
      linarith only [he,normal_peak_upper]
  have hscore (s : ℚ) :
      (halfScore left a k s : ℝ) =
        AF3HalfWidth.widthScore d (a : ℝ) (k : ℝ) (s : ℝ) := by
    unfold halfScore AF3HalfWidth.widthScore
    push_cast
    simp only [ratHalf_cast,d,Nat.cast_ofNat]
  have hpos : (0 : ℝ) ≤ (halfScore left a k L : ℝ) := by exact_mod_cast h.2.2.2.2.1
  have hneg : (halfScore left a k U : ℝ) ≤ 0 := by exact_mod_cast h.2.2.2.2.2.1
  unfold AF3StudentCriterion.halfCellCertified
  change (2:ℝ) ≤ (a : ℝ) ∧ _ ∧ _ ∧
    0 ≤ AF3HalfWidth.widthScore d (a : ℝ) _ (L : ℝ) ∧ _ ∧ _ 
  rw [← hk, ← hscore L]
  refine ⟨by exact_mod_cast h.1,by exact_mod_cast h.2.2.1,by exact_mod_cast h.2.2.2.1,
    hpos,?_,?_⟩
  · rwa [← hscore U]
  · apply exp_le_exp.mpr
    change AF3StudentBounds.halfCellLogBound d (a : ℝ) (k : ℝ) C (L : ℝ) (U : ℝ) ≤ _
    unfold AF3StudentBounds.halfCellLogBound
    have hL := CT1LogReplay.logLower_le h.2.2.1.le
    have ha : 0 ≤ a := (by norm_num : (0:ℚ) ≤ 2).trans h.1
    have hterm (i : Fin 20) :
        (CT1LogReplay.logLower (1+(ratHalf left i)^2/(a*U^2)) : ℝ) ≤
          log (1+(d i)^2/((a : ℝ)*(U : ℝ)^2)) := by
      have hx := CT1LogReplay.logLower_le
        (x := 1+(ratHalf left i)^2/(a*U^2)) (by positivity)
      simpa [ratHalf_cast,d] using hx
    have hk₀ : 0 ≤ k := by
      cases b
      · simp [k,halfFactor]
        positivity
      · rename_i b
        have hb : 0 ≤ b := ha.trans (h.2.1 b (by simp))
        simp only [k,halfFactor,Option.getD_some]
        positivity
    have hs := mul_le_mul_of_nonneg_left (sum_le_sum (s := univ) (fun i _ ↦ hterm i))
      (show (0:ℝ) ≤ (k : ℝ) by exact_mod_cast hk₀)
    have hupper : (halfUpper left a k L U : ℝ) ≤ (0.11909450 : ℝ) := by
      have he := (Rat.cast_le (K := ℝ)).2 h.2.2.2.2.2.2
      norm_num at he ⊢
      exact he
    unfold halfUpper at hupper
    push_cast at hupper
    norm_num at hupper ⊢
    linarith only [hL,hC,hs,hupper]

private theorem half_2_right : HalfPass false 2 (some 4) (11787003/33554432) (2946751/8388608) := by
  decide +kernel

private theorem half_2_left : HalfPass true 2 (some 4) (16270525/33554432) (8135263/16777216) := by
  decide +kernel

private theorem half_4_right : HalfPass false 4 (some 8) (13755735/33554432) (1719467/4194304) := by
  decide +kernel

private theorem half_4_left : HalfPass true 4 (some 8) (18369003/33554432) (4592251/8388608) := by
  decide +kernel

private theorem half_8_right : HalfPass false 8 none (7197151/16777216) (14394303/33554432) := by
  decide +kernel

private theorem half_8_left : HalfPass true 8 none (9375787/16777216) (18751575/33554432) := by
  decide +kernel


set_option maxHeartbeats 3000000 in
private theorem half_cover (q : Option ℝ) (hq : ∀ q₀, q=some q₀ → 2≤q₀) (left : Bool) :
    ∃ a b L U, AF3StudentCriterion.inHalfCell q a b ∧
      AF3StudentCriterion.halfCellCertified (AF3StudentBounds.halfDistances sample (by decide) left)
        a b L U (exp (20 * (0.11909450 : ℝ))) := by
  have h₂ : ∃ L U, AF3StudentCriterion.halfCellCertified
      (AF3StudentBounds.halfDistances sample (by decide) left) 2 (some 4) L U
      (exp (20 * (0.11909450 : ℝ))) := by
    cases left
    · exact ⟨(11787003/33554432),(2946751/8388608),by
        have h := half_pass_sound half_2_right
        norm_num at h ⊢
        exact h⟩
    · exact ⟨(16270525/33554432),(8135263/16777216),by
        have h := half_pass_sound half_2_left
        norm_num at h ⊢
        exact h⟩
  have h₄ : ∃ L U, AF3StudentCriterion.halfCellCertified
      (AF3StudentBounds.halfDistances sample (by decide) left) 4 (some 8) L U
      (exp (20 * (0.11909450 : ℝ))) := by
    cases left
    · exact ⟨(13755735/33554432),(1719467/4194304),by
        have h := half_pass_sound half_4_right
        norm_num at h ⊢
        exact h⟩
    · exact ⟨(18369003/33554432),(4592251/8388608),by
        have h := half_pass_sound half_4_left
        norm_num at h ⊢
        exact h⟩
  have h₈ : ∃ L U, AF3StudentCriterion.halfCellCertified
      (AF3StudentBounds.halfDistances sample (by decide) left) 8 none L U
      (exp (20 * (0.11909450 : ℝ))) := by
    cases left
    · exact ⟨(7197151/16777216),(14394303/33554432),by
        have h := half_pass_sound half_8_right
        norm_num at h ⊢
        exact h⟩
    · exact ⟨(9375787/16777216),(18751575/33554432),by
        have h := half_pass_sound half_8_left
        norm_num at h ⊢
        exact h⟩
  cases q with
  | none =>
    obtain ⟨L,U,h⟩ := h₈
    exact ⟨8,none,L,U,trivial,h⟩
  | some p =>
    by_cases h : p ≤ 4
    · obtain ⟨L,U,h'⟩ := h₂
      exact ⟨2,some 4,L,U,⟨hq p rfl,h⟩,h'⟩
    · by_cases h' : p ≤ 8
      · obtain ⟨L,U,h''⟩ := h₄
        exact ⟨4,some 8,L,U,⟨le_of_not_ge h,h'⟩,h''⟩
      · obtain ⟨L,U,h''⟩ := h₈
        exact ⟨8,none,L,U,le_of_not_ge h',h''⟩

/-- On the exact normalized twenty-observation sample the full all-free
Student likelihood attains. A single prescribed rational finite witness
strictly exceeds all boundary values. -/
theorem exact_sample_attains :
    (∃ p ∈ domain, IsMaxOn (objective sample) domain p) := by
  let H := exp (20 * (0.11909450 : ℝ))
  exact (AF3StudentCriterion.allFree_criterion sample (by decide +kernel)).2 0 1 sample_mem
    exponent_pos AF3StudentCriterion.sampleWitness sample_witness_lower.1 H H H
    (by simpa [H] using sample_witness_lower.2) normal_cover
    (fun c hc ↦ dual_cover_sound dualData (by simpa using hc)) half_cover

private theorem entropy_mix {a b p : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hp₀ : 0 ≤ p) (hp₁ : p ≤ 1) :
    p*log a+(1-p)*log b+binEntropy p ≤ log (a+b) := by
  rcases hp₀.eq_or_lt with h | h
  · subst p
    simpa using log_le_log hb (by linarith : b ≤ a+b)
  rcases hp₁.eq_or_lt with h' | h'
  · subst p
    simpa using log_le_log ha (by linarith : a ≤ a+b)
  have hq : 0 < 1-p := sub_pos.mpr h'
  have hj := strictConcaveOn_log_Ioi.concaveOn.2
    (show a/p ∈ Set.Ioi 0 from div_pos ha h) (show b/(1-p) ∈ Set.Ioi 0 from div_pos hb hq)
    h.le hq.le (show p+(1-p)=1 by ring)
  simp only [smul_eq_mul] at hj
  rw [show p*(a/p)+(1-p)*(b/(1-p))=a+b by field_simp,
    log_div ha.ne' h.ne',log_div hb.ne' hq.ne'] at hj
  rw [binEntropy_eq_negMulLog_add_negMulLog_one_sub]
  simp only [negMulLog_def]
  linarith only [hj]

private theorem weighted_penalty {d a q p : ℝ} (hd : 0 ≤ d) (ha : 0 < a)
    (hq : 0 < q) (hp : p ∈ Set.Icc 0 1) (hz : d=0 → p=0) :
    p*log (d^2/q)+binEntropy p-2*p*log a ≤ log (1+d^2/(q*a^2)) := by
  let z := sqrt (2/q)
  have hz' : 0 < z := sqrt_pos.mpr (by positivity)
  have h := AF3Bounds.weighted_penalty ha (mul_nonneg hd hz'.le) hp
    (fun he ↦ hz ((mul_eq_zero.mp he).resolve_right hz'.ne'))
  have he : (d*z)^2=2*(d^2/q) := by
    rw [mul_pow,show z^2=2/q from sq_sqrt (by positivity)]
    ring
  rw [he,show 2*(d^2/q)/2=d^2/q by ring,
    show 2*(d^2/q)/(2*a^2)=d^2/(q*a^2) by ring] at h
  exact h

private theorem pilot_dual_bound {q c C H : ℚ} {p : Fin 20 → ℚ} (hq : 0 < q)
    (hc : DualPass q c c C H p) (hPeak : log 2+TDist.logNormalizer (q : ℝ) ≤ (C : ℝ))
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    objective sample ((c : ℝ),a+b,(q : ℝ),a/(a+b)) ≤ exp (20*(H : ℝ)) := by
  let Q := (q : ℝ)
  let l := (c : ℝ)
  let d (i : Fin 20) := if sample i < l then l-sample i else max (sample i-l) 0
  let v (i : Fin 20) := if sample i < l then a else b
  let W := ∑ i, if sample i < l then (p i : ℝ) else 0
  let w := (Q+1)/20*W
  have hQ : 0 < Q := by
    dsimp [Q]
    exact_mod_cast hq
  have hQ' : 0 < Q+1 := by positivity
  have hw' : (omega q c p : ℝ) = w := omega_cast q c p
  have hw₀ : 0 ≤ w := by rw [← hw']; exact_mod_cast hc.2.2.1
  have hw₁ : w ≤ 1 := by rw [← hw']; exact_mod_cast hc.2.2.2.1
  have hm : (∑ i, (p i : ℝ)) = 20/(Q+1) := by
    dsimp [Q]
    exact_mod_cast hc.2.1
  have hP (i : Fin 20) :
      (p i : ℝ)*log (d i^2/Q)+binEntropy (p i : ℝ)-2*(p i : ℝ)*log (v i) ≤
        log (1+(sample i-l)^2/(Q*(v i)^2)) := by
    have he : (d i)^2=(sample i-l)^2 := by
      unfold d
      split
      · ring
      · rw [max_eq_left (sub_nonneg.mpr (le_of_not_gt (by assumption)))]
    have hd : 0 ≤ d i := by
      unfold d
      split
      · exact sub_nonneg.mpr (by exact le_of_lt (by assumption))
      · exact le_max_right _ _
    have hv : 0 < v i := by unfold v; split <;> assumption
    rw [← he]
    apply weighted_penalty hd hv hQ ⟨by exact_mod_cast (hc.1 i).1,by exact_mod_cast (hc.1 i).2.1⟩
    intro h
    have hr : (retained c c i : ℝ)=d i := retained_cast c c i
    rw [← hr] at h
    exact_mod_cast (hc.1 i).2.2 (by exact_mod_cast h)
  have hsum := sum_le_sum (s := univ) (fun i _ ↦ hP i)
  rw [sum_sub_distrib] at hsum
  have hl : (∑ i, 2*(p i : ℝ)*log (v i)) =
      2*(W*log a+(20/(Q+1)-W)*log b) := by
    unfold W
    rw [← hm, ← sum_sub_distrib, sum_mul, sum_mul, ← sum_add_distrib, mul_sum]
    apply sum_congr rfl
    intro i _
    unfold v
    split <;> ring
  rw [hl] at hsum
  have hcancel : (Q+1)/2*(2*(W*log a+(20/(Q+1)-W)*log b)) =
      20*(w*log a+(1-w)*log b) := by
    unfold w
    field_simp [hQ'.ne']
    <;> ring
  have hB := mul_le_mul_of_nonneg_left hsum (show 0 ≤ (Q+1)/2 by positivity)
  rw [mul_sub,hcancel] at hB
  have hA := mul_le_mul_of_nonneg_left (entropy_mix ha hb hw₀ hw₁)
    (by norm_num : (0:ℝ) ≤ 20)
  have hC := dual_log_sound hq hc hPeak
  change log 2+TDist.logNormalizer Q-binEntropy w -
    (Q+1)/40*∑ i, ((p i : ℝ)*log ((d i)^2/Q)+binEntropy (p i : ℝ)) ≤ (H : ℝ) at hC
  have hC' := mul_le_mul_of_nonneg_left hC (by norm_num : (0:ℝ) ≤ 20)
  rw [ordinary_width sample l hQ ha hb]
  apply exp_le_exp.mpr
  change 20*(log 2+TDist.logNormalizer Q-log (a+b)) -
    (Q+1)/2*∑ i, log (1+(sample i-l)^2/(Q*(v i)^2)) ≤ 20*(H : ℝ)
  linarith only [hA,hB,hC']

private theorem peak_upper {q r : ℝ} (hq : 0 < q) (hr : 0 < r)
    (h : CT1GammaHalf.ratio (q/2) ≤ r) :
    log 2+TDist.logNormalizer q ≤ log (4*r/(q*3.14159265358979323846))/2 := by
  rw [peak_eq hq]
  have hπ : (0:ℝ) < 3.14159265358979323846 := by norm_num
  have hratio : 0 < CT1GammaHalf.ratio (q/2) := by
    unfold CT1GammaHalf.ratio
    exact sq_pos_of_pos (div_pos (Gamma_pos_of_pos (by positivity))
      (Gamma_pos_of_pos (by positivity)))
  apply div_le_div_of_nonneg_right _ (by norm_num)
  apply log_le_log (by positivity)
  calc
    _ ≤ 4*r/(q*π) := by gcongr
    _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (by positivity)
      (mul_le_mul_of_nonneg_left pi_gt_d20.le hq.le)

set_option maxHeartbeats 3000000 in
private theorem pilot_peak (i : Fin 6) :
    log 2 + TDist.logNormalizer (pilotShape i : ℝ) ≤ (pilotPeak i : ℝ) := by
  fin_cases i
  · have hratio : CT1GammaHalf.ratio ((9/4)/2) ≤ (45318761517411/50000000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (9/4)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (9/4)) (r := (45318761517411/50000000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (80566687142064000000/157079632679489661923)) (y := (161133374284128000000/157079632679489661923))
      (k := -1) (lo := (-521615342261/781250000000)) (hi := (-21365364419/32000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]
  · have hratio : CT1GammaHalf.ratio ((3/1)/2) ≤ (127323954730637/100000000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (3/1)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (3/1)) (r := (127323954730637/100000000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (254647909461274000000/471238898038468985769)) (y := (509295818922548000000/471238898038468985769))
      (k := -1) (lo := (-61548333610783/100000000000000)) (hi := (-246193334443/400000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]
  · have hratio : CT1GammaHalf.ratio ((5/1)/2) ≤ (226353697247701/100000000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (5/1)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (5/1)) (r := (226353697247701/100000000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (90541478899080400000/157079632679489661923)) (y := (181082957798160800000/157079632679489661923))
      (k := -1) (lo := (-55094481519649/100000000000000)) (hi := (-53803204609/97656250000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]
  · have hratio : CT1GammaHalf.ratio ((10/1)/2) ≤ (59456735892081/12500000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (10/1)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (10/1)) (r := (59456735892081/12500000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (95130777427329600000/157079632679489661923)) (y := (190261554854659200000/157079632679489661923))
      (k := -1) (lo := (-50150034183023/100000000000000)) (hi := (-5015003418299/10000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]
  · have hratio : CT1GammaHalf.ratio ((25/1)/2) ≤ (1225254864609291/100000000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (25/1)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (25/1)) (r := (1225254864609291/100000000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (98020389168743280000/157079632679489661923)) (y := (196040778337486560000/157079632679489661923))
      (k := -1) (lo := (-47157738150479/100000000000000)) (hi := (-23578869075223/50000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]
  · have hratio : CT1GammaHalf.ratio ((80/1)/2) ≤ (3975078609725869/100000000000000) := by
      refine le_trans (CT1GammaHalf.shifted_bounds (x := (80/1)/2) (by norm_num) 32).2 ?_
      norm_num [prod_range_succ]
    have hp := peak_upper (q := (80/1)) (r := (3975078609725869/100000000000000)) (by norm_num) (by norm_num) hratio
    have hlog := (log_box (x := (99376965243146725000/157079632679489661923)) (y := (198753930486293450000/157079632679489661923))
      (k := -1) (lo := (-45783254246707/100000000000000)) (hi := (-22891627123337/50000000000000))
      (by norm_num) (by norm_num)
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
      (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
    norm_num [pilotShape,pilotPeak] at hp hlog ⊢
    linarith only [hp,hlog]

set_option maxHeartbeats 3000000 in
private theorem excluded_witness :
    exp (20*(0.118976 : ℝ)) <
      objective sample ((48/125),(5047073/20000000),2,(11021304/25235365)) := by
  have hwidth : ((5047073/20000000) : ℝ) = (1377663/12500000)+(14214061/100000000) := by norm_num
  have hskew : ((11021304/25235365) : ℝ) = (1377663/12500000)/((1377663/12500000)+(14214061/100000000)) := by norm_num
  rw [hwidth,hskew,ordinary_width sample (48/125) (by norm_num) (by norm_num) (by norm_num),peak_two]
  apply exp_lt_exp.mpr
  have hc := (log_box (x := (2/1)) (y := (2/1))
    (k := 0) (lo := (34657359027993/50000000000000)) (hi := (17328679514001/25000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have hw := (log_box (x := (5047073/20000000)) (y := (5047073/5000000))
    (k := -2) (lo := (-137692380226263/100000000000000)) (hi := (-34423095056553/25000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h0 := (log_box (x := (1490883926841/210883926841)) (y := (1490883926841/843535707364))
    (k := 2) (lo := (1955816590181/1000000000000)) (hi := (195581659018151/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h1 := (log_box (x := (2482163128306409/685161878306409)) (y := (2482163128306409/1370323756612818))
    (k := 1) (lo := (16090381988813/12500000000000)) (hi := (128723055910537/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h2 := (log_box (x := (1737993206431409/685161878306409)) (y := (1737993206431409/1370323756612818))
    (k := 1) (lo := (23270781698401/25000000000000)) (hi := (93083126793637/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h3 := (log_box (x := (22387895475641/13982895475641)) (y := (22387895475641/13982895475641))
    (k := 0) (lo := (23534280066139/50000000000000)) (hi := (47068560132293/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h4 := (log_box (x := (17202348600641/13982895475641)) (y := (17202348600641/13982895475641))
    (k := 0) (lo := (10360554505921/50000000000000)) (hi := (20721109011857/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h5 := (log_box (x := (90709097589601/76129097589601)) (y := (90709097589601/76129097589601))
    (k := 0) (lo := (8761355228677/50000000000000)) (hi := (17522710457369/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h6 := (log_box (x := (72967475370331281/72936270370331281)) (y := (72967475370331281/72936270370331281))
    (k := 0) (lo := (21387388183/50000000000000)) (hi := (42774776381/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h7 := (log_box (x := (73144350370331281/72936270370331281)) (y := (73144350370331281/72936270370331281))
    (k := 0) (lo := (142441988317/50000000000000)) (hi := (284883976649/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h8 := (log_box (x := (73477475370331281/72936270370331281)) (y := (73477475370331281/72936270370331281))
    (k := 0) (lo := (184821261893/25000000000000)) (hi := (739285047587/100000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h9 := (log_box (x := (73966850370331281/72936270370331281)) (y := (73966850370331281/72936270370331281))
    (k := 0) (lo := (17538717049/1250000000000)) (hi := (280619472787/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h10 := (log_box (x := (78757475370331281/72936270370331281)) (y := (78757475370331281/72936270370331281))
    (k := 0) (lo := (767871473093/10000000000000)) (hi := (1535742946189/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h11 := (log_box (x := (116566850370331281/72936270370331281)) (y := (116566850370331281/72936270370331281))
    (k := 0) (lo := (1875515520499/4000000000000)) (hi := (4688788801249/10000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h12 := (log_box (x := (124264350370331281/72936270370331281)) (y := (124264350370331281/72936270370331281))
    (k := 0) (lo := (53282510301699/100000000000000)) (hi := (26641255150857/50000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h13 := (log_box (x := (146242475370331281/72936270370331281)) (y := (146242475370331281/145872540740662562))
    (k := 1) (lo := (13913599662003/20000000000000)) (hi := (2173999947189/3125000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h14 := (log_box (x := (172126850370331281/72936270370331281)) (y := (172126850370331281/145872540740662562))
    (k := 1) (lo := (21466141397913/25000000000000)) (hi := (17172913118337/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h15 := (log_box (x := (606377475370331281/72936270370331281)) (y := (606377475370331281/583490162962650248))
    (k := 3) (lo := (211791663757133/100000000000000)) (hi := (105895831878601/50000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  have h16 := (log_box (x := (2099319530111721/202039530111721)) (y := (2099319530111721/1616316240893768))
    (k := 3) (lo := (117045258302143/50000000000000)) (hi := (46818103320871/20000000000000))
    (by norm_num) (by norm_num)
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])
    (by norm_num [CT1RationalLog.upper, CT1RationalLog.lower, sum_range_succ])).2
  norm_num [sample,observations,Fin.sum_univ_succ] at *
  linarith only [hc,hw, h0, h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, h12, h13, h14, h15, h16]

private theorem pilot_join_inner (i : Fin 20) (h : 0 < i.val) (h' : i.val < 19) :
    ∃ j : Fin 31, pilotJoin j = ratSample i := by
  revert i
  decide +kernel

private theorem pilot_join_mid (i : Fin 19) :
    ∃ j : Fin 31, pilotJoin j = (ratSample i.castSucc+ratSample i.succ)/2 := by
  revert i
  decide +kernel

/-- Every member of the pilot's finite join/shape stencil loses to an
excluded face value for all positive choices of ordinary side widths. -/
def PilotMisses : Prop :=
  ∃ B, boundaryValue sample (by decide) B ∧
    ∀ (c q : ℝ),
      ((∃ i : Fin 20, 0 < i.val ∧ i.val < 19 ∧ c = sample i) ∨
        (∃ i : Fin 19, c = (sample i.castSucc+sample i.succ)/2)) →
      (q = 9/4 ∨ q = 3 ∨ q = 5 ∨ q = 10 ∨ q = 25 ∨ q = 80) →
      ∀ a > 0, ∀ b > 0, objective sample (c,a+b,q,a/(a+b)) < B

/-- A rational shape-two face witness beats all pilot stencil points
with arbitrary positive side widths. -/
theorem pilot_misses : PilotMisses := by
  let B := objective sample (48/125,5047073/20000000,2,11021304/25235365)
  have hB : exp (20*(0.118976 : ℝ)) < B := by
    dsimp [B]
    simpa using excluded_witness
  refine ⟨B,Or.inr (Or.inr (Or.inl ⟨48/125,5047073/20000000,by norm_num,
    11021304/25235365,by norm_num,rfl⟩)),?_⟩
  intro c q hc hq a ha b hb
  have hq' : ∃ i : Fin 6, q = (pilotShape i : ℝ) := by
    rcases hq with rfl|rfl|rfl|rfl|rfl|rfl
    · exact ⟨0,by norm_num [pilotShape]⟩
    · exact ⟨1,by norm_num [pilotShape]⟩
    · exact ⟨2,by norm_num [pilotShape]⟩
    · exact ⟨3,by norm_num [pilotShape]⟩
    · exact ⟨4,by norm_num [pilotShape]⟩
    · exact ⟨5,by norm_num [pilotShape]⟩
  have hc' : ∃ j : Fin 31, c = (pilotJoin j : ℝ) := by
    rcases hc with ⟨i,hi,hi',rfl⟩|⟨i,rfl⟩
    · obtain ⟨j,h⟩ := pilot_join_inner i hi hi'
      exact ⟨j,by rw [h,ratSample_cast]⟩
    · obtain ⟨j,h⟩ := pilot_join_mid i
      exact ⟨j,by simp [h,ratSample_cast]⟩
  obtain ⟨i,rfl⟩ := hq'
  obtain ⟨j,rfl⟩ := hc'
  have hi : ∀ i : Fin 6, 0 < pilotShape i := by decide +kernel
  exact (pilot_dual_bound (hi i) (pilot_pass i j) (pilot_peak i) ha hb).trans_lt hB


open AF3StudentCriterion AF3StudentBounds
/-- The all-free criterion and strict-mass screen, joined with the exact stencil counterexample. -/
theorem allFree_criterion_with_example {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (((∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p) ∧
    (∀ (lo hi : ℝ), (∀ i, x i ∈ Set.Icc lo hi) →
      (∀ y, 0 < TDist.exponent x y 2) →
      ∀ p ∈ domain, ∀ N D H : ℝ, max N (max D H) < objective x p →
      (∀ c ∈ Set.Icc lo hi, ∃ l r, c ∈ Set.Icc l r ∧
        ((∃ i, x i < l) ∨ (∃ i, r < x i)) ∧ normalCellUpper x l r ≤ N) →
      (∀ c ∈ Set.Icc lo hi, ∃ l r, c ∈ Set.Icc l r ∧ ∃ v : Fin n → ℝ,
        (∀ i, v i ∈ Set.Icc 0 1) ∧
        (∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → v i = 0) ∧
        (∑ i, v i) = (n : ℝ)/3 ∧ dualCellUpper x l r v ≤ D) →
      (∀ (q : Option ℝ), (∀ q₀, q = some q₀ → 2 ≤ q₀) → ∀ left : Bool,
        ∃ a b L U, inHalfCell q a b ∧ halfCellCertified (halfDistances x hn left) a b L U H) →
      ∃ z ∈ domain, IsMaxOn (objective x) domain z)) ∧
      (∃ p ∈ domain, IsMaxOn (objective sample) domain p) ∧ PilotMisses :=
  ⟨AF3StudentCriterion.allFree_criterion x hn,exact_sample_attains,pilot_misses⟩

end
end UnivariateML.CT1StudentWitness

end
