module

public import UnivariateML.Family.SS3AllFree
public import UnivariateML.Generic.AF3Bounds
public import UnivariateML.Family.AF3StudentShape

/-! The fixed-shape domination used in the two-level escape classification.
The comparison between optimized half profiles at distinct shapes requires
a separate shape argument. -/

@[expose] public section

namespace UnivariateML.AF3StudentTwoLevel

open Real Set Filter TwoPieceStudent SS3AllFree
open SS3HeldShapeSkew (loss)
open scoped Topology

noncomputable section

private theorem sum_levels {n : ℕ} (x : Fin n → ℝ) {l r : ℝ} (hlr : l < r)
    (hx : ∀ i, x i = l ∨ x i = r) (f : ℝ → ℝ) :
    (∑ i, f (x i)) =
      (TDist.multiplicity x l : ℝ) * f l + (TDist.multiplicity x r : ℝ) * f r := by
  classical
  have he (i : Fin n) : f (x i) =
      (if x i = l then f l else 0) + (if x i = r then f r else 0) := by
    rcases hx i with h | h <;> simp [h, hlr.ne, hlr.ne']
  simp only [he, Finset.sum_add_distrib, TDist.multiplicity,
    ← Finset.sum_filter, Finset.sum_const, nsmul_eq_mul]

/-- Every finite positive-width Student fit to two levels is strictly
dominated by the half profile with the same shape and total width,
oriented from the more frequent endpoint. The bound is the same in both
orientations at equal counts. -/
theorem finite_dominated {n : ℕ} (x : Fin n → ℝ) {l r : ℝ} (hlr : l < r)
    (hx : ∀ i, x i = l ∨ x i = r) (hL : 0 < TDist.multiplicity x l)
    (hR : 0 < TDist.multiplicity x r) {c s q w : ℝ}
    (hs : 0 < s) (hq : 0 < q) (hw : w ∈ Ioo 0 1) :
    objective x (c,s,q,w) <
      exp ((n : ℝ) * (log 2+TDist.logNormalizer q-log s)
        - (q+1)/2 * min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ)
          * log (1+(r-l)^2/(q*s^2))) := by
  let A := SS3HeldSkew.denominatorInverse s q
  have hQ : 0 < sqrt q := sqrt_pos.mpr hq
  have hA : 0 < A := one_div_pos.mpr (mul_pos hQ hs)
  let f : ℝ → ℝ := fun z ↦ log (1+z^2/q)
  have hmono : StrictMonoOn f (Ici 0) := by
    intro a ha b _ hab
    change log (1+a^2/q) < log (1+b^2/q)
    exact log_lt_log (by positivity) (add_lt_add_right
      (div_lt_div_of_pos_right (pow_lt_pow_left₀ hab ha (by decide : 2 ≠ 0)) hq) 1)
  have hzero : f 0 = 0 := by simp [f]
  have hL' : 0 < (TDist.multiplicity x l : ℝ) := by exact_mod_cast hL
  have hR' : 0 < (TDist.multiplicity x r : ℝ) := by exact_mod_cast hR
  let u := s*w
  let v := s*(1-w)
  have hu : 0 < u := mul_pos hs hw.1
  have hv : 0 < v := mul_pos hs (sub_pos.mpr hw.2)
  have huv : u+v=s := by dsimp [u,v]; ring
  have hreal (y : ℝ) :
      loss w ((y-c)*A) = f (|y-c|/(s*side w ((y-c)*A))) := by
    have hs' : 0 < side w ((y-c)*A) := by unfold side; split <;> linarith [hw.1,hw.2]
    unfold loss f
    congr 2
    dsimp [A,SS3HeldSkew.denominatorInverse]
    simp only [div_pow,mul_pow,sq_abs,one_pow,sq_sqrt hq.le]
    field_simp [hq.ne', hs.ne', hs'.ne']
  have hrL (y : ℝ) (hy : y < c) : loss w ((y-c)*A) = f ((c-y)/u) := by
    rw [hreal, side, if_pos (mul_neg_of_neg_of_pos (sub_neg.mpr hy) hA),
      abs_of_neg (sub_neg.mpr hy), neg_sub]
  have hrR (y : ℝ) (hy : c ≤ y) : loss w ((y-c)*A) = f ((y-c)/v) := by
    rw [hreal, side, if_neg (not_lt_of_ge (mul_nonneg (sub_nonneg.mpr hy) hA.le)),
      abs_of_nonneg (sub_nonneg.mpr hy)]
  have hpen : min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ) *
      f ((r-l)/s) <
      (TDist.multiplicity x l : ℝ)*loss w ((l-c)*A) +
      (TDist.multiplicity x r : ℝ)*loss w ((r-c)*A) := by
    have hD := sub_pos.mpr hlr
    have nonneg (t : ℝ) (ht : 0 ≤ t) : 0 ≤ f t := hzero ▸ hmono.monotoneOn (le_refl 0) ht ht
    by_cases hcl : c ≤ l
    · have hcr := hcl.trans hlr.le
      rw [hrR l hcl,hrR r hcr]
      have hlt : (r-l)/s < (r-c)/v := by
        calc
          _ < (r-l)/v := div_lt_div_of_pos_left hD hv (by linarith [huv])
          _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hv.le
      exact ((mul_le_mul_of_nonneg_right (min_le_right _ _) (nonneg _ (by positivity))).trans_lt
        (mul_lt_mul_of_pos_left (hmono (show 0 ≤ (r-l)/s by positivity)
          (show 0 ≤ _ from (div_pos hD hs).le.trans hlt.le) hlt) hR')).trans_le
        (le_add_of_nonneg_left (mul_nonneg hL'.le (nonneg _ (by positivity))))
    by_cases hcr : r < c
    · have hcl' := hlr.trans hcr
      rw [hrL l hcl', hrL r hcr]
      have hlt : (r-l)/s < (c-l)/u := by
        calc
          _ < (r-l)/u := div_lt_div_of_pos_left hD hu (by linarith [huv])
          _ ≤ _ := div_le_div_of_nonneg_right (by linarith) hu.le
      exact ((mul_le_mul_of_nonneg_right (min_le_left _ _) (nonneg _ (by positivity))).trans_lt
        (mul_lt_mul_of_pos_left (hmono (show 0 ≤ (r-l)/s by positivity)
          (show 0 ≤ _ from (div_pos hD hs).le.trans hlt.le) hlt) hL')).trans_le
        (le_add_of_nonneg_right (mul_nonneg hR'.le (nonneg _ (by positivity))))
    have hcl' := lt_of_not_ge hcl
    have hcr' := le_of_not_gt hcr
    rw [hrL l hcl', hrR r hcr', ← huv]
    apply AF3Bounds.two_level_penalty hu hv (by positivity) (by positivity) hD hL' hR' _ hmono hzero
    rw [mul_div_cancel₀ _ hu.ne', mul_div_cancel₀ _ hv.ne']
    linarith
  have hpeak : logPeak q + log A = log 2+TDist.logNormalizer q-log s := by
    unfold logPeak A SS3HeldSkew.denominatorInverse
    rw [log_div one_ne_zero (mul_pos hQ hs).ne', log_one,log_mul hQ.ne' hs.ne',log_sqrt hq.le]
    ring
  change exp (n*(logPeak q+log A)-(q+1)/2*∑ i, loss w ((x i-c)*A)) < _
  rw [hpeak, sum_levels x hlr hx (fun y ↦ loss w ((y-c)*A))]
  apply exp_lt_exp.mpr
  have he : f ((r-l)/s) = log (1+(r-l)^2/(q*s^2)) := by
    unfold f
    simp only [div_pow, div_mul_eq_div_div_swap]
  rw [he] at hpen
  nlinarith only [mul_lt_mul_of_pos_left hpen (show 0 < (q+1)/2 by positivity)]

private theorem half_value {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hL : 0 < TDist.multiplicity x l) (hR : 0 < TDist.multiplicity x r)
    (s q : ℝ) (left : Bool) :
    SS3VariableHalf.halfHeight x hn s (some q) left =
      exp ((n : ℝ)*(log 2+TDist.logNormalizer q-log s) -
        (q+1)/2*(if left then (TDist.multiplicity x l : ℝ) else TDist.multiplicity x r) *
          log (1+(r-l)^2/(q*s^2))) := by
  classical
  have hatom (a : ℝ) (h : 0 < TDist.multiplicity x a) : ∃ i, x i = a := by
    obtain ⟨i,hi⟩ := Finset.card_pos.mp h
    exact ⟨i,(Finset.mem_filter.mp hi).2⟩
  have hlow (y : Fin n → ℝ) {a : ℝ} (ha : ∀ i, a ≤ y i) (hi : ∃ i, y i = a) :
      SS3HeldShapeSd.low y hn = a := by
    obtain ⟨i,hi⟩ := hi
    unfold SS3HeldShapeSd.low
    apply le_antisymm
    · exact Finset.min'_le _ _ (hi ▸ Finset.mem_image_of_mem y (Finset.mem_univ i))
    · apply Finset.le_min'
      intro p hp
      obtain ⟨j,_,rfl⟩ := Finset.mem_image.mp hp
      exact ha j
  have hlo : SS3HeldShapeSd.low x hn = l :=
    hlow x (fun i ↦ (hx i).elim (fun e ↦ e.ge) (fun e ↦ hlr.le.trans_eq e.symm)) (hatom l hL)
  have hhi : SS3HeldShapeSd.low (fun i ↦ -x i) hn = -r := by
    apply hlow
    · intro i
      exact neg_le_neg ((hx i).elim (fun e ↦ e.le.trans hlr.le) (fun e ↦ e.le))
    · obtain ⟨i,hi⟩ := hatom r hR
      exact ⟨i,congrArg Neg.neg hi⟩
  unfold SS3VariableHalf.halfHeight SS3VariableHalf.broadAt SS3VariableHalf.broad
    TDist.likelihood TDist.logLik
  cases left
  · change exp (n*log 2) * exp (∑ i, (TDist.logNormalizer q-log s-(q+1)/2*
        log (1+(x i-SS3HeldShapeSd.low x hn)^2/(q*s^2)))) =
        exp (n*(log 2+TDist.logNormalizer q-log s) -
          (q+1)/2*(TDist.multiplicity x r : ℝ)*log (1+(r-l)^2/(q*s^2)))
    rw [hlo,← exp_add]
    apply congrArg exp
    rw [sum_levels x hlr hx (fun y ↦ TDist.logNormalizer q-log s-
      (q+1)/2*log (1+(y-l)^2/(q*s^2)))]
    have hcounts := sum_levels x hlr hx (fun _ ↦ (1 : ℝ))
    simp at hcounts
    simp only [sub_self,zero_pow (by decide : 2 ≠ 0),zero_div,add_zero,
      log_one,mul_zero,sub_zero]
    rw [hcounts]
    ring
  · change exp (n*log 2) * exp (∑ i, (TDist.logNormalizer q-log s-(q+1)/2*
        log (1+(-x i-SS3HeldShapeSd.low (fun i ↦ -x i) hn)^2/(q*s^2)))) =
        exp (n*(log 2+TDist.logNormalizer q-log s) -
          (q+1)/2*(TDist.multiplicity x l : ℝ)*log (1+(r-l)^2/(q*s^2)))
    rw [hhi,← exp_add]
    apply congrArg exp
    rw [show (∑ i, (TDist.logNormalizer q-log s-(q+1)/2*
          log (1+(-x i - -r)^2/(q*s^2)))) =
        ∑ i, (TDist.logNormalizer q-log s-(q+1)/2*
          log (1+(r-x i)^2/(q*s^2))) from
      Finset.sum_congr rfl fun i _ ↦ by rw [show -x i - -r=r-x i by ring],
      sum_levels x hlr hx (fun y ↦ TDist.logNormalizer q-log s-
        (q+1)/2*log (1+(r-y)^2/(q*s^2)))]
    have hcounts := sum_levels x hlr hx (fun _ ↦ (1 : ℝ))
    simp at hcounts
    simp only [sub_self,zero_pow (by decide : 2 ≠ 0),zero_div,add_zero,
      log_one,mul_zero,sub_zero]
    rw [hcounts]
    ring

private theorem half_reachable {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {s q : ℝ} (hs : 0 < s) (hq : 2 < q) (left : Bool) {M : ℝ}
    (hM : ∀ p ∈ domain, objective x p ≤ M) :
    SS3VariableHalf.halfHeight x hn s (some q) left ≤ M := by
  let a : ℝ := if left then 1 else 0
  let L := 𝓝[Ioo (0 : ℝ) 1] a
  have ha : a ∈ closure (Ioo (0 : ℝ) 1) := by
    rw [closure_Ioo (by norm_num : (0 : ℝ) ≠ 1)]
    cases left <;> norm_num [a]
  haveI : L.NeBot := mem_closure_iff_nhdsWithin_neBot.mp ha
  obtain ⟨e,_,he⟩ := (SS3VariableHalf.extreme_half_envelope x hn
    (l := L) (b := some q) (c := fun _ ↦ (0 : ℝ)) (s := fun _ ↦ s) (q := fun _ ↦ q) (w := id)
    hs tendsto_const_nhds tendsto_const_nhds (.of_forall fun _ ↦ hq)
    ⟨hq.le,tendsto_const_nhds⟩ left tendsto_id).2
  have hmem : ∀ᶠ w in L, w ∈ Ioo (0 : ℝ) 1 := self_mem_nhdsWithin
  exact le_of_tendsto he (hmem.mono fun w hw ↦ hM (e,s,q,w) ⟨mem_univ _,hs,hq,hw⟩)

/-- Every two-level sample fails to attain, including the zero-count
constant branches. It is unbounded exactly below minority mass one third. -/
theorem two_level_nonattainment {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r) :
    ((¬ BddAbove (objective x '' domain)) ↔
      3 * min (TDist.multiplicity x l) (TDist.multiplicity x r) < n) ∧
    ¬ ∃ p ∈ domain, IsMaxOn (objective x) domain p := by
  have hdiv := two_level_divergence x hn hlr.ne hx
  refine ⟨hdiv,?_⟩
  rintro ⟨⟨c,s,q,w⟩,hp,hm⟩
  have hL : 0 < TDist.multiplicity x l := by
    by_contra! h
    have hzero := Nat.eq_zero_of_le_zero h
    have hu := hdiv.mpr (by rw [hzero,min_eq_left (Nat.zero_le _)]; simpa using hn)
    exact hu ⟨objective x (c,s,q,w),by rintro _ ⟨p,hp,rfl⟩; exact hm hp⟩
  have hR : 0 < TDist.multiplicity x r := by
    by_contra! h
    have hzero := Nat.eq_zero_of_le_zero h
    have hu := hdiv.mpr (by rw [hzero,min_eq_right (Nat.zero_le _)]; simpa using hn)
    exact hu ⟨objective x (c,s,q,w),by rintro _ ⟨p,hp,rfl⟩; exact hm hp⟩
  have hq : 2 < q := hp.2.2.1
  have h := finite_dominated x hlr hx hL hR (c := c) hp.2.1
    (by linarith : 0 < q) hp.2.2.2
  by_cases hc : TDist.multiplicity x l ≤ TDist.multiplicity x r
  · have hr := half_reachable hn x hp.2.1 hq true (fun _ hp ↦ hm hp)
    rw [half_value hn x hlr hx hL hR] at hr
    dsimp only at hr
    rw [min_eq_left (by exact_mod_cast hc)] at h
    exact h.not_ge hr
  · have hr := half_reachable hn x hp.2.1 hq false (fun _ hp ↦ hm hp)
    rw [half_value hn x hlr hx hL hR] at hr
    dsimp only at hr
    rw [min_eq_right (by exact_mod_cast (le_of_not_ge hc))] at h
    exact h.not_ge hr


/-- At exact minority mass one third every finite two-level fit is
strictly below the reciprocal-gap collapse height in product units. -/
theorem critical_two_level_upper {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hmass : 3 * min (TDist.multiplicity x l) (TDist.multiplicity x r) = n)
    {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain) :
    objective x p < (r-l)⁻¹^n := by
  rcases p with ⟨c,s,q,w⟩
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hs : 0 < s := hp.2.1
  have hq : 2 < q := hp.2.2.1
  have hq' : 0 < q := by linarith
  have hM : 0 < min (TDist.multiplicity x l) (TDist.multiplicity x r) := by omega
  have hL := hM.trans_le (min_le_left _ _)
  have hR := hM.trans_le (min_le_right _ _)
  have h := finite_dominated x hlr hx hL hR (c := c) hs hq' hp.2.2.2
  have hc : min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ) = n/3 := by
    have hr : (3 : ℝ)*(min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℕ) = n := by
      exact_mod_cast hmass
    rw [← Nat.cast_min]
    linarith only [hr]
  have hd : 0 < r-l := sub_pos.mpr hlr
  let a := sqrt q*s
  have ha : a ∈ Ioi (0 : ℝ) := mul_pos (sqrt_pos.mpr hq') hs
  have ha' : 0 < (1/3 : ℝ)*(q+1)-1 := by linarith
  have hA : ((r-l)/a)^2 = (r-l)^2/(q*s^2) := by
    dsimp [a]
    rw [div_pow,mul_pow,sq_sqrt hq'.le]
  have hC : logPeak q-log a = log 2+TDist.logNormalizer q-log s := by
    unfold logPeak a
    rw [log_mul (sqrt_pos.mpr hq').ne' hs.ne',log_sqrt hq'.le]
    ring
  obtain ⟨_,hm,hv⟩ := AF3StudentEndpoints.student_width_profile
    (C := logPeak q) hd ha'
  have hP : AF3StudentEndpoints.half (logPeak q) (1/3) (r-l) q a ≤
      AF3StudentCritical.profiledHalf (1/3) (r-l) q := by
    exact (hm ha).trans_eq (by
      unfold AF3StudentCritical.profiledHalf
      rw [hv]
      simp only [add_comm (1 : ℝ)])
  have hEq : (n : ℝ)*AF3StudentEndpoints.half (logPeak q) (1/3) (r-l) q a =
      n*(log 2+TDist.logNormalizer q-log s) -
        (q+1)/2*(n/3)*log (1+(r-l)^2/(q*s^2)) := by
    unfold AF3StudentEndpoints.half
    rw [hC,hA]
    ring
  rw [hc, ← hEq] at h
  rw [← exp_log (inv_pos.mpr hd), ← exp_nat_mul, log_inv]
  exact h.trans (exp_lt_exp.mpr (mul_lt_mul_of_pos_left
    (hP.trans_lt (AF3StudentCritical.critical_profile hq)) hN))


private theorem half_log_expression (n : ℕ) {h d q s : ℝ} (hq : 0 < q) (hs : 0 < s) :
    (n : ℝ)*AF3StudentEndpoints.half (logPeak q) h d q (sqrt q*s) =
      n*(log 2+TDist.logNormalizer q-log s) -
        (q+1)/2*((n : ℝ)*h)*log (1+d^2/(q*s^2)) := by
  unfold AF3StudentEndpoints.half logPeak
  rw [log_mul (sqrt_pos.mpr hq).ne' hs.ne',log_sqrt hq.le,div_pow,mul_pow,sq_sqrt hq.le]
  ring

private theorem profiled_width_eq {h d q : ℝ} (hd : 0 < d) (hr : 0 < h*(q+1)-1) :
    let a := d*sqrt (h*(q+1)-1)
    a ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (AF3StudentEndpoints.half (logPeak q) h d q) (Ioi 0) a ∧
      AF3StudentEndpoints.half (logPeak q) h d q a =
        AF3StudentCritical.profiledHalf h d q := by
  obtain ⟨ha,hm,he⟩ := AF3StudentEndpoints.student_width_profile (C := logPeak q) hd hr
  refine ⟨ha,hm,he.trans ?_⟩
  unfold AF3StudentCritical.profiledHalf
  dsimp only
  rw [add_comm (1:ℝ)]

/-- For either orientation with the minority level away from the join,
the optimized half-height at a finite shape is the profiled value. The
claim applies in both orientations at equal counts. -/
theorem oriented_half_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hL : 0 < TDist.multiplicity x l) (hR : 0 < TDist.multiplicity x r)
    (left : Bool)
    (hor : (if left then TDist.multiplicity x l else TDist.multiplicity x r) =
      min (TDist.multiplicity x l) (TDist.multiplicity x r))
    {q : ℝ} (hq : 0 < q) :
    let h := (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)/n
    0 < h*(q+1)-1 →
    let s := (r-l)*sqrt (h*(q+1)-1)/sqrt q
    0 < s ∧ SS3VariableHalf.halfHeight x hn s (some q) left =
      exp ((n : ℝ)*AF3StudentCritical.profiledHalf h (r-l) q) := by
  intro h hr s
  let a := (r-l)*sqrt (h*(q+1)-1)
  have hd := sub_pos.mpr hlr
  obtain ⟨ha,_,he⟩ := profiled_width_eq hd hr
  have hs : 0 < s := div_pos ha (sqrt_pos.mpr hq)
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hc : (if left then (TDist.multiplicity x l : ℝ) else TDist.multiplicity x r) =
      (n : ℝ)*h := by
    have hh : (n : ℝ)*h = (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ) := by
      dsimp [h]
      field_simp
    rw [hh]
    cases left
    · change (TDist.multiplicity x r : ℝ) =
        (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)
      exact_mod_cast hor
    · change (TDist.multiplicity x l : ℝ) =
        (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)
      exact_mod_cast hor
  have hS : sqrt q*s=a := by dsimp [s,a]; field_simp [(sqrt_pos.mpr hq).ne']
  rw [half_value hn x hlr hx hL hR, hc,← half_log_expression n hq hs,hS,he]
  exact ⟨hs,rfl⟩

/-- Above one third the two-level supremum is the larger of the
optimized shape-two and normal half heights. The final two equivalences
retain both corner labels when the heights are equal. -/
theorem above_one_third {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hm : n < 3*min (TDist.multiplicity x l) (TDist.multiplicity x r)) :
    let h := (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)/n
    let d := r-l
    let B₂ := exp ((n : ℝ)*AF3StudentCritical.profiledHalf h d 2)
    let Bn := exp ((n : ℝ)*(log 2-log (2*π)/2-log d-(log h+1)/2))
    let V := objective x '' domain
    IsLUB V (max B₂ Bn) ∧
      (∀ p ∈ domain, objective x p < max B₂ Bn) ∧
      (IsLUB V B₂ ↔ Bn ≤ B₂) ∧ (IsLUB V Bn ↔ B₂ ≤ Bn) := by
  intro h d B₂ Bn V
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hm₀ : 0 < min (TDist.multiplicity x l) (TDist.multiplicity x r) := by omega
  have hL := hm₀.trans_le (min_le_left _ _)
  have hR := hm₀.trans_le (min_le_right _ _)
  have hh : 1/3 < h := by
    have hM : (n : ℝ) < 3*(min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ) := by
      exact_mod_cast hm
    apply (lt_div_iff₀ hN).mpr
    linarith
  have hh₀ : 0 < h := by linarith
  have hd : 0 < d := sub_pos.mpr hlr
  have hprod : (n : ℝ)*h = min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ) := by
    dsimp [h]
    field_simp
  have hr (q : ℝ) (hq : 2 < q) : 0 < h*(q+1)-1 := by
    nlinarith only [hh,mul_lt_mul_of_pos_left (show (3:ℝ)<q+1 by linarith) hh₀]
  have hupper (p : ℝ × ℝ × ℝ × ℝ) (hp : p ∈ domain) : objective x p < max B₂ Bn := by
    rcases p with ⟨c,s,q,w⟩
    have hs : 0 < s := hp.2.1
    have hq : 2 < q := hp.2.2.1
    have hq₀ : 0 < q := by linarith
    have hdom := finite_dominated x hlr hx hL hR (c := c) hs hq₀ hp.2.2.2
    rw [← hprod,← half_log_expression n hq₀ hs] at hdom
    obtain ⟨_,hm,he⟩ := profiled_width_eq hd (hr q hq)
    have hhf : AF3StudentEndpoints.half (logPeak q) h d q (sqrt q*s) ≤
        AF3StudentCritical.profiledHalf h d q :=
      (hm (mul_pos (sqrt_pos.mpr hq₀) hs)).trans_eq he
    have hstrict := AF3StudentShape.finite_profile_below_corners (d := d) hh hq
    have hmax : exp ((n : ℝ)*AF3StudentCritical.profiledHalf h d q) < max B₂ Bn := by
      rcases le_total Bn B₂ with hcmp | hcmp
      · have hc := exp_le_exp.mp hcmp
        have hc' : log 2-log (2*π)/2-log d-(log h+1)/2 ≤
            AF3StudentCritical.profiledHalf h d 2 := le_of_mul_le_mul_left hc hN
        rw [max_eq_left hc'] at hstrict
        exact (exp_lt_exp.mpr (mul_lt_mul_of_pos_left hstrict hN)).trans_le (le_max_left _ _)
      · have hc := exp_le_exp.mp hcmp
        have hc' : AF3StudentCritical.profiledHalf h d 2 ≤
            log 2-log (2*π)/2-log d-(log h+1)/2 := le_of_mul_le_mul_left hc hN
        rw [max_eq_right hc'] at hstrict
        exact (exp_lt_exp.mpr (mul_lt_mul_of_pos_left hstrict hN)).trans_le (le_max_right _ _)
    exact hdom.trans_le ((exp_le_exp.mpr (mul_le_mul_of_nonneg_left hhf hN.le)).trans hmax.le)
  have lower (M : ℝ) (hM : M ∈ upperBounds V) (q : ℝ) (hq : 2 < q) :
      exp ((n : ℝ)*AF3StudentCritical.profiledHalf h d q) ≤ M := by
    have hq₀ : 0 < q := by linarith
    by_cases hc : TDist.multiplicity x l ≤ TDist.multiplicity x r
    · obtain ⟨hs,he⟩ := oriented_half_profile hn x hlr hx hL hR true (min_eq_left hc).symm hq₀ (hr q hq)
      rw [← he]
      exact half_reachable hn x hs hq true (fun p hp ↦ hM ⟨p,hp,rfl⟩)
    · obtain ⟨hs,he⟩ := oriented_half_profile hn x hlr hx hL hR false
        (min_eq_right (le_of_not_ge hc)).symm hq₀ (hr q hq)
      rw [← he]
      exact half_reachable hn x hs hq false (fun p hp ↦ hM ⟨p,hp,rfl⟩)
  have hLUB : IsLUB V (max B₂ Bn) := by
    refine ⟨?_,?_⟩
    · rintro _ ⟨p,hp,rfl⟩
      exact (hupper p hp).le
    · intro M hM
      have h₀ := (AF3StudentShape.profile_continuous (h := h) (d := d) 2
        (show (2 : ℝ) ∈ Ici 2 from le_rfl)).tendsto
      have h₂ := h₀.mono_left (nhdsWithin_mono _ (Ioi_subset_Ici_self : Ioi (2:ℝ) ⊆ Ici 2))
      have hNrm := AF3StudentShape.profile_limit (d := d) hh₀
      refine max_le ?_ ?_
      · exact le_of_tendsto ((h₂.const_mul (n : ℝ)).rexp) (eventually_nhdsWithin_iff.mpr
          (.of_forall fun q hq ↦ lower M hM q hq))
      · exact le_of_tendsto ((hNrm.const_mul (n : ℝ)).rexp)
          ((eventually_gt_atTop (2:ℝ)).mono fun q hq ↦ lower M hM q hq)
  refine ⟨hLUB,hupper,?_ ,?_⟩
  · exact ⟨fun h ↦ (le_max_right B₂ Bn).trans_eq (hLUB.unique h),fun h ↦ max_eq_left h ▸ hLUB⟩
  · exact ⟨fun h ↦ (le_max_left B₂ Bn).trans_eq (hLUB.unique h),fun h ↦ max_eq_right h ▸ hLUB⟩

end
end UnivariateML.AF3StudentTwoLevel
end
