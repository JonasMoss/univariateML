module

public import UnivariateML.Family.SG4Deformation
public import UnivariateML.Generic.AF3GEDProfile

/-! The six-observation deformation's half profiles lie strictly below the
range-uniform height, uniformly in the deformation parameter and over all
finite fitted shapes. -/

@[expose] public section

namespace UnivariateML.AF3GEDEquality

open Real Set Filter SG4Chart SG4Deformation
open scoped Topology

noncomputable section

private theorem scale_bound {S t m : ℝ} (hS : 0 < S) (ht : 0 < t) (hm : 0 < m) :
    -log (S*normalizer t)-m*S⁻¹^(1/t) ≤
      t*log t-t*(1+log m)-log (normalizer t) := by
  let u := m*S⁻¹^(1/t)/t
  have hV : 0 < S⁻¹^(1/t) := rpow_pos_of_pos (inv_pos.mpr hS) _
  have hu : 0 < u := div_pos (mul_pos hm hV) ht
  have hlo : log u = log m-(1/t)*log S-log t := by
    unfold u
    rw [log_div (mul_pos hm hV).ne' ht.ne',log_mul hm.ne' hV.ne',
      log_rpow (inv_pos.mpr hS),log_inv]
    ring
  have hℓ : t*log u = t*log m-log S-t*log t := by
    rw [hlo]
    field_simp
  have he : t*u = m*S⁻¹^(1/t) := by unfold u; field_simp
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity)
  rw [log_mul hS.ne' hΓ.ne', ← he]
  linarith only [hℓ, mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hu) ht.le]

private theorem sample_support {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) (i : Fin 6) :
    sample a i ∈ Icc (0 : ℝ) 1 := by
  fin_cases i <;> norm_num [sample] <;> constructor <;> linarith [ha.1,ha.2]

private theorem sample_reflect (a : ℝ) (i : Fin 6) :
    1 - sample a i = sample a (Fin.revPerm i) := by
  fin_cases i <;> norm_num [sample,Fin.revPerm,Fin.rev] <;> ring

private theorem right_bound {a S t : ℝ} (ha : a ∈ Icc (0 : ℝ) 1)
    (hS : 0 < S) (ht : t ∈ Ioc (0 : ℝ) 1) :
    rightHalf (sample a) 0 S t < 1 := by
  let m := (∑ i, (sample a i)^(1/t))/6
  have hp : 1 ≤ 1/t := (le_div_iff₀ ht.1).mpr (by simpa using ht.2)
  have hm := half_power_mean_lower ha hp
  have hm' : 0 < m := (show 0 < 1/6+(2/3)*(1/2 : ℝ)^(1/t) by positivity).trans_le hm
  have hΓ : 0 < normalizer t := Gamma_pos_of_pos (by positivity [ht.1])
  have hsum : (∑ i, (sample a i / S)^(1/t)) = 6*(m*S⁻¹^(1/t)) := by
    simp_rw [div_eq_mul_inv, mul_rpow (sample_support ha _).1 (inv_nonneg.mpr hS.le)]
    rw [← Finset.sum_mul]
    dsimp [m]
    ring
  rw [rightHalf, if_pos (fun i ↦ (sample_support ha i).1), ← exp_log
    (inv_pos.mpr (mul_pos hS hΓ)), ← exp_nat_mul, ← exp_add, log_inv]
  apply exp_lt_one_iff.mpr
  simp only [sub_zero,hsum,Nat.cast_ofNat]
  have h := AF3GEDProfile.half_profile_negative ht.1 ht.2 hm
  have h' := scale_bound hS ht.1 hm'
  change t*log t-t*(1+log m)-log (normalizer t) < 0 at h
  norm_num at *
  linarith only [h,h']

/-- On the entire six-point deformation both finite-shape half faces
fall strictly below the range-uniform height of one, at every width. -/
theorem half_below_uniform {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1)
    {S t : ℝ} (hS : 0 < S) (ht : t ∈ Ioc (0 : ℝ) 1) (c : ℝ) :
    rightHalf (sample a) c S t < 1 ∧ leftHalf (sample a) c S t < 1 := by
  have h₀ : sample a 0 = 0 := by norm_num [sample]
  have h₁ : sample a 5 = 1 := by norm_num [sample]
  have hR := right_bound ha hS ht
  constructor
  · refine ((rightHalf_join_best (sample a) (0 : Fin 6) hS ht.1 ?_ c).1).trans_lt ?_
    · intro i
      rw [h₀]
      exact (sample_support ha i).1
    · simpa only [h₀] using hR
  · refine ((leftHalf_join_best (sample a) (5 : Fin 6) hS ht.1 ?_ c).1).trans_lt ?_
    · intro i
      rw [h₁]
      exact (sample_support ha i).2
    · rw [h₁]
      convert hR using 1
      unfold leftHalf rightHalf
      rw [if_pos (by intro i; change -1 ≤ -sample a i; linarith [(sample_support ha i).2]),
        if_pos (fun i ↦ (sample_support ha i).1)]
      simp only [sub_zero]
      congr 3
      rw [← Equiv.sum_comp Fin.revPerm (fun i ↦ (sample a i / S)^(1/t))]
      exact Finset.sum_congr rfl fun i _ ↦ by rw [← sample_reflect]; ring_nf

private theorem penalty_convex {p : Chart} (hp : p ∈ finite) :
    ConvexOn ℝ univ (fun y ↦ (ratio y p.1 p.2.1 p.2.2.2)^(1/p.2.2.1)) := by
  have hratio : ConvexOn ℝ univ (fun y ↦ ratio y p.1 p.2.1 p.2.2.2) := by
    refine ⟨convex_univ, ?_⟩
    intro x _ y _ a b ha hb hab
    simp only [smul_eq_mul]
    unfold ratio
    apply max_le
    · calc
        _ = a*((p.1-x)/(p.2.1*((1-p.2.2.2)/2))) +
            b*((p.1-y)/(p.2.1*((1-p.2.2.2)/2))) := by
          have he : p.1-(a*x+b*y) = a*(p.1-x)+b*(p.1-y) := by
            nlinarith only [congrArg (p.1 * ·) hab]
          rw [he,add_div,mul_div_assoc a (p.1-x),mul_div_assoc b (p.1-y)]
        _ ≤ _ := add_le_add (mul_le_mul_of_nonneg_left (le_max_left _ _) ha)
          (mul_le_mul_of_nonneg_left (le_max_left _ _) hb)
    · calc
        _ = a*((x-p.1)/(p.2.1*((1+p.2.2.2)/2))) +
            b*((y-p.1)/(p.2.1*((1+p.2.2.2)/2))) := by
          have he : a*x+b*y-p.1 = a*(x-p.1)+b*(y-p.1) := by
            nlinarith only [congrArg (p.1 * ·) hab]
          rw [he,add_div,mul_div_assoc a (x-p.1),mul_div_assoc b (y-p.1)]
        _ ≤ _ := add_le_add (mul_le_mul_of_nonneg_left (le_max_right _ _) ha)
          (mul_le_mul_of_nonneg_left (le_max_right _ _) hb)
  have hpow : 1 ≤ 1/p.2.2.1 :=
    (le_div_iff₀ hp.2.2.1.1).mpr (by simpa using hp.2.2.1.2)
  refine ⟨convex_univ, ?_⟩
  intro x hx y hy a b ha hb hab
  let R (x : ℝ) := ratio x p.1 p.2.1 p.2.2.2
  have hR (x : ℝ) : 0 ≤ R x := ratio_nonneg hp.2.1 hp.2.2.2
  have h := rpow_le_rpow (hR (a • x+b • y)) (hratio.2 hx hy ha hb hab)
    (zero_le_one.trans hpow)
  exact h.trans ((convexOn_rpow hpow).2 (hR x) (hR y) ha hb hab)

private theorem ratio_penalty_convex {p : Chart} (hp : p ∈ finite) :
    ∀ x y a b : ℝ, 0 ≤ a → 0 ≤ b → a+b=1 →
      (ratio (a*x+b*y) p.1 p.2.1 p.2.2.2)^(1/p.2.2.1) ≤
      a*(ratio x p.1 p.2.1 p.2.2.2)^(1/p.2.2.1) +
      b*(ratio y p.1 p.2.1 p.2.2.2)^(1/p.2.2.1) := by
  intro x y a b ha hb hab
  simpa only [smul_eq_mul] using
    (penalty_convex hp).2 (mem_univ x) (mem_univ y) ha hb hab

private theorem centered_dominates {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1)
    {p : Chart} (hp : p ∈ finite) : value (sample a) p ≤ value (sample 0) p := by
  let f (x : ℝ) := (ratio x p.1 p.2.1 p.2.2.2)^(1/p.2.2.1)
  have hh : f (1/2) ≤ (1/2)*f ((1-a)/2)+(1/2)*f ((1+a)/2) := by
    have h := ratio_penalty_convex hp ((1-a)/2) ((1+a)/2) (1/2) (1/2)
      (by norm_num) (by norm_num) (by norm_num)
    simpa only [show (1/2)*((1-a)/2)+(1/2)*((1+a)/2)=(1/2 : ℝ) by ring] using h
  change (p.2.1*normalizer p.2.2.1)⁻¹^6 * exp (-∑ i, f (sample a i)) ≤
    _ * exp (-∑ i, f (sample 0 i))
  apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr _) (by positivity)
  norm_num [sample,Fin.sum_univ_succ]
  linarith only [hh]

private def grouped (a : ℝ) (i : Fin 6) : ℝ :=
  if i.val ≤ 2 then (1-a)/3 else (2+a)/3

private theorem grouped_count {a : ℝ} (ha : 0 ≤ a) (i : Fin 6) :
    SG4HeldSdSkew.count (grouped a) (grouped a i) = 3 := by
  classical
  have hne : (1-a)/3 ≠ (2+a)/3 := by
    intro h
    linarith
  have hf : (Finset.univ.filter fun j ↦ grouped a j = grouped a i) =
      if i.val ≤ 2 then ({0,1,2} : Finset (Fin 6)) else {3,4,5} := by
    ext j
    fin_cases i <;> fin_cases j <;> norm_num [grouped,hne,hne.symm]
  unfold SG4HeldSdSkew.count
  rw [hf]
  split <;> norm_num [Finset.card_insert_of_notMem]

private theorem grouped_dominates (a : ℝ) {p : Chart} (hp : p ∈ finite) :
    value (sample a) p ≤ value (grouped a) p := by
  let f (x : ℝ) := (ratio x p.1 p.2.1 p.2.2.2)^(1/p.2.2.1)
  have hL : f ((1-a)/3) ≤ (1/3)*f 0+(2/3)*f ((1-a)/2) := by
    have h := ratio_penalty_convex hp 0 ((1-a)/2) (1/3) (2/3)
      (by norm_num) (by norm_num) (by norm_num)
    simpa only [show (1/3)*0+(2/3)*((1-a)/2)=(1-a)/3 by ring] using h
  have hR : f ((2+a)/3) ≤ (1/3)*f 1+(2/3)*f ((1+a)/2) := by
    have h := ratio_penalty_convex hp 1 ((1+a)/2) (1/3) (2/3)
      (by norm_num) (by norm_num) (by norm_num)
    simpa only [show (1/3)*1+(2/3)*((1+a)/2)=(2+a)/3 by ring] using h
  change (p.2.1*normalizer p.2.2.1)⁻¹^6 * exp (-∑ i, f (sample a i)) ≤
    _ * exp (-∑ i, f (grouped a i))
  apply mul_le_mul_of_nonneg_left (exp_le_exp.mpr _) (by positivity)
  norm_num [sample,grouped,Fin.sum_univ_succ]
  linarith only [hL,hR]

private theorem coarsened_excludes {a : ℝ} (ha : a ∈ Ico (99/100 : ℝ) 1)
    {p : Chart} (hp : p ∈ finite) : value (sample a) p < 1 := by
  by_cases ht : p.2.2.1 ≤ 1/6
  · exact high_shape_excluded ⟨by linarith [ha.1],ha.2⟩ hp ht
  have hR : grouped a 0 < grouped a 5 := by
    norm_num [grouped]
    linarith [ha.1]
  have h := SG4TwoLevel.finite_strict_bound (grouped a) hR hp
  simp only [grouped_count (show 0 ≤ a by linarith [ha.1]), min_self] at h
  refine (grouped_dominates a hp).trans_lt (h.trans ?_)
  unfold SG4TwoLevel.profileHeight
  have hchord := SG4TwoLevel.shape_profile_chord (3 / ↑(6 : ℕ))
    (t := p.2.2.1) ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩
  norm_num [grouped] at hchord ⊢
  have hD : (99/100 : ℝ) ≤ (2+a)/3-(1-a)/3 := by linarith [ha.1]
  have hlog : -(1/99 : ℝ) ≤ log ((2+a)/3-(1-a)/3) := by
    refine le_trans ?_ (log_le_log (by norm_num : (0:ℝ) < 99/100) hD)
    have hl := log_le_sub_one_of_pos (by norm_num : 0 < (100/99 : ℝ))
    rw [show (100/99 : ℝ) = (99/100 : ℝ)⁻¹ by norm_num, log_inv] at hl
    linarith
  have hlog2 : log 2 < 7/10 := by linarith [log_two_lt_d9]
  have hl : log (1/2)= -log 2 := by rw [one_div, log_inv]
  rw [hl] at hchord
  have hprod := mul_lt_mul_of_pos_left
    (show -1- -log 2 < -(3/10 : ℝ) by linarith) hp.2.2.1.1
  linarith only [hchord,hlog,hprod,lt_of_not_ge ht]


private theorem continuous_sample (i : Fin 6) : Continuous (fun a ↦ sample a i) := by
  fin_cases i <;> norm_num [sample] <;> fun_prop

private theorem continuous_joint {a : ℝ} {p : Chart} (hp : p ∈ finite) :
    ContinuousAt (fun u : ℝ × Chart ↦ value (sample u.1) u.2) (a,p) := by
  have hS : 0 < p.2.1 := hp.2.1
  have ht : 0 < p.2.2.1 := hp.2.2.1.1
  have hz := hp.2.2.2
  have hl : 0 < p.2.1*((1-p.2.2.2)/2) := mul_pos hS (by linarith [hz.2])
  have hr : 0 < p.2.1*((1+p.2.2.2)/2) := mul_pos hS (by linarith [hz.1])
  have hΓ : 0 < normalizer p.2.2.1 := Gamma_pos_of_pos (by positivity)
  have hc : ContinuousAt (fun u : ℝ × Chart ↦ normalizer u.2.2.2.1) (a,p) :=
    (normalizer_continuous ht.le).comp (g := normalizer) (f := fun u : ℝ × Chart ↦ u.2.2.2.1)
      (by fun_prop : ContinuousAt (fun u : ℝ × Chart ↦ u.2.2.2.1) (a,p))
  have hpeak : ContinuousAt (fun u : ℝ × Chart ↦
      (u.2.2.1*normalizer u.2.2.2.1)⁻¹ ^ (6 : ℕ)) (a,p) := by
    fun_prop (disch := exact (mul_pos hS hΓ).ne')
  have hratio (i : Fin 6) : ContinuousAt (fun u : ℝ × Chart ↦
      ratio (sample u.1 i) u.2.1 u.2.2.1 u.2.2.2.2) (a,p) := by
    have h : Continuous (fun u : ℝ × Chart ↦ sample u.1 i) :=
      (continuous_sample i).comp continuous_fst
    unfold ratio
    fun_prop (disch := first | exact hl.ne' | exact hr.ne')
  have hsum : ContinuousAt (fun u : ℝ × Chart ↦
      ∑ i, (ratio (sample u.1 i) u.2.1 u.2.2.1 u.2.2.2.2)^(1/u.2.2.2.1)) (a,p) := by
    apply tendsto_finsetSum Finset.univ
    intro i _
    exact ((continuousAt_rpow _ (Or.inr (one_div_pos.mpr ht))).comp₂
      (hratio i) (by fun_prop (disch := exact ht.ne'))).tendsto
  exact hpeak.mul hsum.neg.rexp

private def improving : Set ℝ :=
  {a ∈ Icc (0 : ℝ) 1 | ∃ p ∈ finite, 1 < value (sample a) p}

private theorem improvement_persists {a : ℝ} (ha : a ∈ Ico (0 : ℝ) 1)
    {p : Chart} (hp : p ∈ finite) (h : 1 < value (sample a) p) :
    ∃ b ∈ improving, a < b := by
  have hC : ContinuousAt (fun t ↦ value (sample t) p) a :=
    (continuous_joint (a := a) hp).comp (f := fun t : ℝ ↦ (t,p)) (by fun_prop)
  have hn : ∀ᶠ t in 𝓝[>] a, 1 < value (sample t) p :=
    (hC.tendsto.eventually (lt_mem_nhds h)).filter_mono nhdsWithin_le_nhds
  obtain ⟨b,hb,hb'⟩ := (hn.and (Ioo_mem_nhdsGT ha.2)).exists
  exact ⟨b,⟨⟨ha.1.trans hb'.1.le,hb'.2.le⟩,p,hp,hb⟩,hb'.1⟩

private theorem endpoint_one_excludes {p : Chart} (hp : p ∈ finite) :
    value (sample 1) p < 1 := by
  have hx : sample 1 = grouped 1 := by
    funext i
    fin_cases i <;> norm_num [sample,grouped]
  rw [hx]
  have hR : grouped 1 0 < grouped 1 5 := by norm_num [grouped]
  have h := SG4TwoLevel.finite_strict_bound (grouped 1) hR hp
  simp only [grouped_count (show (0:ℝ) ≤ 1 by norm_num),min_self] at h
  refine h.trans ?_
  unfold SG4TwoLevel.profileHeight
  have hchord := SG4TwoLevel.shape_profile_chord (3 / ↑(6 : ℕ))
    (t := p.2.2.1) ⟨hp.2.2.1.1.le,hp.2.2.1.2⟩
  norm_num [grouped] at hchord ⊢
  have hl : log (1/2)= -log 2 := by rw [one_div, log_inv]
  rw [hl] at hchord
  have hmul := mul_neg_of_pos_of_neg hp.2.2.1.1
    (show -1- -log 2 < 0 by linarith [log_two_lt_d9])
  linarith only [hchord,hmul]

/-- The supremum of parameters admitting a strict improvement over the
range uniform defines an interior six-observation sample with a finite
maximizer at equality. Both finite-shape halves lie below that height. -/
theorem equality_example :
    let a := sSup {a ∈ Icc (0 : ℝ) 1 | ∃ p ∈ finite, 1 < value (sample a) p}
    a ∈ Ioo (0 : ℝ) 1 ∧
      (∃ p ∈ finite, IsMaxOn (value (sample a)) finite p ∧ value (sample a) p = 1) ∧
      (∀ S > 0, ∀ t ∈ Ioc (0 : ℝ) 1, ∀ c,
        rightHalf (sample a) c S t < 1 ∧ leftHalf (sample a) c S t < 1) := by
  change let a := sSup improving; _
  intro a
  have hub : (99/100 : ℝ) ∈ upperBounds improving := by
    rintro b ⟨hb,p,hp,h⟩
    by_contra! hb'
    rcases hb.2.eq_or_lt with h₁ | h₁
    · subst b
      exact (endpoint_one_excludes hp).not_gt h
    · exact (coarsened_excludes ⟨hb'.le,h₁⟩ hp).not_gt h
  have hb : BddAbove improving := ⟨_,hub⟩
  have ha₁ : a ≤ 99/100 := csSup_le ⟨0,by
    exact ⟨by norm_num,_,initial_witness.1,initial_witness.2⟩⟩ hub
  have ha₁' : a < 1 := ha₁.trans_lt (by norm_num)
  obtain ⟨b,hb',hpos⟩ :=
    improvement_persists (a := 0) (by norm_num) initial_witness.1 initial_witness.2
  have ha₀ : 0 < a := hpos.trans_le (le_csSup hb hb')
  have hno : ∀ p ∈ finite, value (sample a) p ≤ 1 := by
    intro p hp
    by_contra! h
    obtain ⟨z,hz,hl⟩ := improvement_persists ⟨ha₀.le,ha₁'⟩ hp h
    exact hl.not_ge (le_csSup hb hz)
  obtain ⟨s,hs,hlim⟩ := mem_closure_iff_seq_limit.mp (csSup_mem_closure ⟨b,hb'⟩ hb)
  choose p hp hval using fun j ↦ (hs j).2
  have hcenter (j : ℕ) : 1 < value (sample 0) (p j) :=
    (hval j).trans_le (centered_dominates (hs j).1 (hp j))
  have hs₁ (j : ℕ) : s j < 1 := (le_csSup hb (hs j)).trans_lt ha₁'
  have ht (j : ℕ) : 1/6 < (p j).2.2.1 := not_le.mp fun h ↦
    (high_shape_excluded ⟨(hs j).1.1,hs₁ j⟩ (hp j) h).not_gt (hval j)
  have hn : ∃ i j, sample 0 i ≠ sample 0 j :=
    ⟨0,5,by norm_num [sample]⟩
  obtain ⟨K,hK,hKC,hsub⟩ := nonconstant_superlevel hn (a := 1) (by norm_num)
  obtain ⟨⟨c,S,t,z⟩,hK',φ,hφ,hφlim⟩ :=
    hK.tendsto_subseq (fun j ↦ hsub ⟨hp j,(hcenter j).le⟩)
  have hclosed := hKC hK'
  have hS : 0 < S := hclosed.2.1
  have ht' : t ∈ Ioc (0 : ℝ) 1 := by
    refine ⟨?_,hclosed.2.2.1.2⟩
    have hcont : Continuous (fun u : Chart ↦ u.2.2.1) := by fun_prop
    have htlim' := hcont.continuousAt.tendsto.comp hφlim
    exact (show (0 : ℝ) < 1/6 by norm_num).trans_le
      (ge_of_tendsto htlim' (.of_forall fun j ↦ (ht (φ j)).le))
  have hz₀ : z ≠ -1 := by
    rintro rfl
    have h := leftHalf_envelope_upper (sample 0) hS ht'.1 (fun j ↦ hp (φ j))
      hφlim 1 ((half_below_uniform (a := 0) (by norm_num) hS ht' c).2)
    exact (h.and (.of_forall fun j ↦ (hcenter (φ j)).not_gt)).exists.elim
      (fun _ hj ↦ hj.2 hj.1)
  have hz₁ : z ≠ 1 := by
    rintro rfl
    have h := rightHalf_envelope_upper (sample 0) hS ht'.1 (fun j ↦ hp (φ j))
      hφlim 1 ((half_below_uniform (a := 0) (by norm_num) hS ht' c).1)
    exact (h.and (.of_forall fun j ↦ (hcenter (φ j)).not_gt)).exists.elim
      (fun _ hj ↦ hj.2 hj.1)
  have hfin : (c,S,t,z) ∈ finite :=
    ⟨mem_univ _,hS,ht',lt_of_le_of_ne hclosed.2.2.2.1 hz₀.symm,
      lt_of_le_of_ne hclosed.2.2.2.2 hz₁⟩
  have hl := (continuous_joint (a := a) hfin).tendsto.comp
    ((hlim.comp hφ.tendsto_atTop).prodMk_nhds hφlim)
  have hv : 1 ≤ value (sample a) (c,S,t,z) :=
    ge_of_tendsto hl (.of_forall fun j ↦ (hval (φ j)).le)
  have he := hv.antisymm' (hno _ hfin)
  refine ⟨⟨ha₀,ha₁'⟩,⟨_,hfin,?_,he⟩,fun S hS t ht c ↦
    half_below_uniform ⟨ha₀.le,ha₁'.le⟩ hS ht c⟩
  intro q hq
  change value (sample a) q ≤ value (sample a) (c,S,t,z)
  rw [he]
  exact hno q hq


end
end UnivariateML.AF3GEDEquality
end
