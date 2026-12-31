module

public import UnivariateML.Family.SS3AllFree
public import UnivariateML.Generic.AF3Bounds
public import UnivariateML.Generic.AF3HalfWidth
public import UnivariateML.Family.AF3StudentGamma

/-! Bounds on the two positive-width faces in the all-free Student envelope.
The exact twenty-observation certificate also needs a certified half-profile
cover and the rational interval comparisons, which are supplied for
`CT1StudentWitness.exact_sample_attains`. -/

@[expose] public section

namespace UnivariateML.AF3StudentBounds

open Real Set TwoPieceStudent SS3Normal SS3AllFree AF3Bounds

noncomputable section

private def retained {n : ℕ} (x : Fin n → ℝ) (l r : ℝ) (i : Fin n) : ℝ :=
  if x i < l then l-x i else max (x i-r) 0

private theorem widths_pos {s w : ℝ} (hs : 0 < s) (hw : w ∈ Ioo 0 1) :
    0 < s*w ∧ 0 < s*(1-w) := ⟨mul_pos hs hw.1, mul_pos hs (sub_pos.mpr hw.2)⟩

private theorem retained_square {y l c r s w A : ℝ}
    (hl : l ≤ c) (hr : c ≤ r) (hs : 0 < s) (hw : w ∈ Ioo 0 1) (hA : 0 < A) :
    (retained (fun _ : Fin 1 ↦ y) l r 0 / (if y < l then s*w else s*(1-w)))^2 ≤
      ((y-c) / (s*side w ((y-c)*A)))^2 := by
  obtain ⟨hu,hv⟩ := widths_pos hs hw
  unfold retained
  by_cases h : y < l
  · have hc := h.trans_le hl
    rw [if_pos h, if_pos h, side, if_pos (mul_neg_of_neg_of_pos (sub_neg.mpr hc) hA),
      show y-c = -(c-y) by ring, neg_div, neg_sq]
    exact pow_le_pow_left₀ (div_nonneg (sub_nonneg.mpr h.le) hu.le)
      (div_le_div_of_nonneg_right (sub_le_sub_right hl _) hu.le) _
  · rw [if_neg h, if_neg h]
    by_cases hy : r < y
    · rw [max_eq_left (sub_nonneg.mpr hy.le), side,
        if_neg (not_lt_of_ge (mul_nonneg (sub_nonneg.mpr (hr.trans hy.le)) hA.le))]
      exact pow_le_pow_left₀ (div_nonneg (sub_nonneg.mpr hy.le) hv.le)
        (div_le_div_of_nonneg_right (sub_le_sub_left hr _) hv.le) _
    · rw [max_eq_right (sub_nonpos.mpr (le_of_not_gt hy)), zero_div]
      simpa using sq_nonneg ((y-c) / (s*side w ((y-c)*A)))

/-- The shape-two face is bounded over a join cell by any feasible
entropy dual vector supported on the retained, strictly positive distances. -/
theorem shape_two_cell {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l c r s w : ℝ} (hl : l ≤ c) (hr : c ≤ r) (hs : 0 < s) (hw : w ∈ Ioo 0 1)
    (p : Fin n → ℝ) (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1)
    (hz : ∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → p i = 0)
    (hm : ∑ i, p i = (n : ℝ)/3) :
    let d := fun i ↦ if x i < l then l-x i else max (x i-r) 0
    let ω := 3 / (n : ℝ) * ∑ i, if x i < l then p i else 0
    objective x (c,s,2,w) ≤ exp ((n : ℝ) *
      (log 2+TDist.logNormalizer 2-binEntropy ω) -
      (3/2) * ∑ i, (p i * log ((d i)^2/2)+binEntropy (p i))) := by
  classical
  intro d ω
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  let A := SS3HeldSkew.denominatorInverse s 2
  have hA : 0 < A := one_div_pos.mpr (mul_pos (sqrt_pos.mpr (by norm_num)) hs)
  let sideFlag : Fin n → Bool := fun i ↦ decide (x i < l)
  obtain ⟨hu,hv⟩ := widths_pos hs hw
  have hd (i : Fin n) : 0 ≤ d i := by
    dsimp [d]
    split
    · linarith
    · exact le_max_right _ _
  have hdual := dual_bound hn sideFlag d p hu hv hd hp hz hm
  simp only [sideFlag, decide_eq_true_eq, show s*w+s*(1-w)=s by ring] at hdual
  have hpen : (∑ i, log (1+(d i)^2/(2*(if x i < l then s*w else s*(1-w))^2))) ≤
      ∑ i, SS3HeldShapeSkew.loss w ((x i-c)*A) := by
    apply Finset.sum_le_sum
    intro i _
    have hh := retained_square (y := x i) hl hr hs hw hA
    have he : (((x i-c)*A) / side w ((x i-c)*A))^2 =
        ((x i-c)/(s*side w ((x i-c)*A)))^2 / 2 := by
      generalize side w ((x i-c)*A) = b
      dsimp [A, SS3HeldSkew.denominatorInverse]
      simp only [div_pow, mul_pow, one_pow, sq_sqrt (by norm_num : (0:ℝ) ≤ 2)]
      ring
    unfold SS3HeldShapeSkew.loss
    rw [he, show ∀ a b : ℝ, a^2/(2*b^2)=(a/b)^2/2 by
      intro a b; rw [div_pow]; ring]
    exact log_le_log (by positivity) (by dsimp [retained] at hh; dsimp [d]; linarith)
  have hpeak : logPeak 2 + log A = log 2+TDist.logNormalizer 2-log s := by
    unfold logPeak A SS3HeldSkew.denominatorInverse
    rw [log_div one_ne_zero (mul_pos (sqrt_pos.mpr (by norm_num)) hs).ne',
      log_one, log_mul (sqrt_pos.mpr (by norm_num)).ne' hs.ne', log_sqrt (by norm_num)]
    ring
  unfold objective SS3HeldSkew.objective SS3HeldShapeSkew.value SS3HeldShapeSkew.logLik
  change exp (n*(logPeak 2+log A)-(2+1)/2*∑ i, SS3HeldShapeSkew.loss w ((x i-c)*A)) ≤ _
  rw [hpeak]
  apply exp_le_exp.mpr
  let P := ∑ i, log (1+(d i)^2/(2*(if x i < l then s*w else s*(1-w))^2))
  let E := ∑ i, (p i*log ((d i)^2/2)+binEntropy (p i))
  change -log s-3/(2*(n : ℝ))*P ≤ -binEntropy ω-3/(2*(n : ℝ))*E at hdual
  change P ≤ _ at hpen
  have hdual' := mul_le_mul_of_nonneg_left hdual hN.le
  have he : (n : ℝ) * (3/(2*(n : ℝ))) = 3/2 := by field_simp
  have hc (a b : ℝ) : (n : ℝ)*(a-3/(2*(n : ℝ))*b) = n*a-(3/2)*b := by
    rw [mul_sub,← mul_assoc,he]
  rw [hc,hc] at hdual'
  change n*(log 2+TDist.logNormalizer 2-log s)-(2+1)/2*∑ i,
    SS3HeldShapeSkew.loss w ((x i-c)*A) ≤
    n*(log 2+TDist.logNormalizer 2-binEntropy ω)-(3/2)*E
  linarith only [hdual', hpen]

/-- The normal face is bounded over the join cell by the profiled loss
formed from the left endpoint's left squares and right endpoint's right squares. -/
theorem normal_cell {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l c r s w : ℝ} (hl : l ≤ c) (hr : c ≤ r) (hs : 0 < s) (hw : w ∈ Ioo 0 1)
    (hsep : (∃ i, x i < l) ∨ (∃ i, r < x i)) :
    let a := ((∑ i, (max (l-x i) 0)^2)/(n : ℝ))^(1/3 : ℝ)
    let b := ((∑ i, (max (x i-r) 0)^2)/(n : ℝ))^(1/3 : ℝ)
    normalValue x w c (1/s) ≤ exp ((n : ℝ) *
      (log 2 - log (2*π)/2 - 1/2 - (3/2)*log (a+b))) := by
  intro a b
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  let L (i : Fin n) := max (l-x i) 0
  let R (i : Fin n) := max (x i-r) 0
  let A := (∑ i, (L i)^2)/(n : ℝ)
  let B := (∑ i, (R i)^2)/(n : ℝ)
  have hA : 0 ≤ A := div_nonneg (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hN.le
  have hB : 0 ≤ B := div_nonneg (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) hN.le
  have ha : 0 ≤ a := rpow_nonneg hA _
  have hb : 0 ≤ b := rpow_nonneg hB _
  have hab : 0 < a+b := by
    rcases hsep with ⟨i, hi⟩ | ⟨i, hi⟩
    · have hp : 0 < (L i)^2 := pow_pos (lt_max_of_lt_left (sub_pos.mpr hi)) _
      have hsum : 0 < ∑ j, (L j)^2 := hp.trans_le
        (Finset.single_le_sum (fun j _ ↦ sq_nonneg (L j)) (Finset.mem_univ i))
      exact add_pos_of_pos_of_nonneg (rpow_pos_of_pos (div_pos hsum hN) _) hb
    · have hp : 0 < (R i)^2 := pow_pos (lt_max_of_lt_left (sub_pos.mpr hi)) _
      have hsum : 0 < ∑ j, (R j)^2 := hp.trans_le
        (Finset.single_le_sum (fun j _ ↦ sq_nonneg (R j)) (Finset.mem_univ i))
      exact add_pos_of_nonneg_of_pos ha (rpow_pos_of_pos (div_pos hsum hN) _)
  have cube (t : ℝ) (ht : 0 ≤ t) : (t^(1/3 : ℝ))^3 = t := by
    rw [← rpow_natCast, ← rpow_mul ht]
    norm_num
  obtain ⟨hu,hv⟩ := widths_pos hs hw
  have hsplit := normal_split ha hb hu hv
  change (a+b)^3/(s*w+s*(1-w))^2 ≤ (A^(1/3 : ℝ))^3/(s*w)^2 +
    (B^(1/3 : ℝ))^3/(s*(1-w))^2 at hsplit
  rw [cube A hA,cube B hB,show s*w+s*(1-w)=s by ring] at hsplit
  have hsum : (∑ i, ((L i / (s*w))^2 + (R i / (s*(1-w)))^2)) ≤
      ∑ i, (((x i-c)*(1/s)) / side w ((x i-c)*(1/s)))^2 := by
    apply Finset.sum_le_sum
    intro i _
    have h := retained_square (y := x i) hl hr hs hw (one_div_pos.mpr hs)
    have h' : ((x i-c)/(s*side w ((x i-c)*(1/s)))) =
        ((x i-c)*(1/s))/side w ((x i-c)*(1/s)) := by rw [div_mul_eq_div_div, mul_one_div]
    rw [h'] at h
    dsimp [retained] at h
    dsimp [L,R]
    by_cases hi : x i < l
    · rw [if_pos hi, if_pos hi] at h
      simpa [max_eq_left (sub_nonneg.mpr hi.le),
        max_eq_right (sub_nonpos.mpr (hi.le.trans (hl.trans hr)))] using h
    · rw [if_neg hi, if_neg hi] at h
      simpa [max_eq_right (sub_nonpos.mpr (le_of_not_gt hi))] using h
  simp_rw [div_pow] at hsum
  rw [Finset.sum_add_distrib, ← Finset.sum_div, ← Finset.sum_div] at hsum
  have hs' := mul_le_mul_of_nonneg_left hsplit hN.le
  have he : (n : ℝ) * (A/(s*w)^2 + B/(s*(1-w))^2) =
      (∑ i, (L i)^2)/(s*w)^2 + (∑ i, (R i)^2)/(s*(1-w))^2 := by
    dsimp [A,B]
    ring_nf
    field_simp
  rw [he] at hs'
  have hprof := normal_width (pow_pos hab 3) hs
  rw [log_pow, show (a+b)^3/(2*s^2)=(a+b)^3/s^2/2 by ring] at hprof
  have hscaled := mul_le_mul_of_nonneg_left hprof hN.le
  unfold normalValue
  rw [log_div one_ne_zero hs.ne', log_one, zero_sub]
  apply exp_le_exp.mpr
  simp_rw [div_pow]
  push_cast at hscaled
  linarith only [hs', hsum, hscaled]


/-- Distances from the supporting data extreme in the selected orientation. -/
def halfDistances {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (left : Bool) (i : Fin n) : ℝ :=
  let y := if left then fun j ↦ -x j else x
  y i-SS3HeldShapeSd.low y hn

/-- A log-height upper bound from a shape cell and a broad-width bracket. -/
def halfCellLogBound {n : ℕ} (d : Fin n → ℝ) (a k C L U : ℝ) : ℝ :=
  n*(C-log L)-k*∑ i, log (1+(d i)^2/(a*U^2))

private theorem half_eq {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (s q : ℝ) (left : Bool) :
    SS3VariableHalf.halfHeight x hn s (some q) left =
      exp (n*(log 2+TDist.logNormalizer q-log s) -
        (q+1)/2*∑ i, log (1+(halfDistances x hn left i)^2/(q*s^2))) := by
  unfold SS3VariableHalf.halfHeight SS3VariableHalf.broadAt SS3VariableHalf.broad
    TDist.likelihood TDist.logLik halfDistances
  dsimp only
  rw [← exp_add]
  congr 1
  simp only [Finset.sum_sub_distrib, Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  ring

private theorem half_normal_eq {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (s : ℝ) (left : Bool) :
    SS3VariableHalf.halfHeight x hn s none left =
      exp (n*(log 2-log (2*π)/2-log s) -
        (1/2)*∑ i, (halfDistances x hn left i)^2/s^2) := by
  unfold SS3VariableHalf.halfHeight SS3VariableHalf.broadAt SS3VariableHalf.broadNormal
    TDist.normalDensity halfDistances
  dsimp only
  rw [← exp_sum,← exp_add]
  congr 1
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  have h (d : Fin n → ℝ) : (∑ i, d i / 2) = (1/2)*∑ i, d i := by
    simp_rw [Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦ by ring
  rw [h]
  ring

/-- The finite shape-cell half profile has the written upper bound from
the upper-end peak, common residual penalty and broad-width bracket. -/
theorem finite_half_cell {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (left : Bool) {a b q L U s : ℝ} (ha : 2 ≤ a) (haq : a ≤ q) (hqb : q ≤ b)
    (hs : 0 < s) (hL : 0 < L) (hLU : L ≤ U)
    (hpos : 0 ≤ AF3HalfWidth.widthScore (halfDistances x hn left)
      a (a*(1+1/b)/2) L)
    (hneg : AF3HalfWidth.widthScore (halfDistances x hn left)
      a (a*(1+1/b)/2) U ≤ 0) :
    SS3VariableHalf.halfHeight x hn s (some q) left ≤
      exp (halfCellLogBound (halfDistances x hn left)
        a (a*(1+1/b)/2) (log 2+TDist.logNormalizer b) L U) := by
  let d := halfDistances x hn left
  let k := a*(1+1/b)/2
  have ha' : 0 < a := by linarith
  have hb : 0 < b := (ha'.trans_le haq).trans_le hqb
  have hk : 0 ≤ k := by dsimp [k]; positivity
  have hnorm := AF3StudentGamma.normalizer_mono_bound.1 (ha'.trans_le haq) hb hqb
  have hp : k*(∑ i, log (1+(d i)^2/(a*s^2))) ≤
      (q+1)/2*∑ i, log (1+(d i)^2/(q*s^2)) := by
    rw [Finset.mul_sum,Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    simpa only [k,div_mul_eq_div_div_swap] using
      student_shape_penalty ha' haq hqb (z := (d i)^2/s^2) (by positivity)
  rw [half_eq]
  apply exp_le_exp.mpr
  apply le_trans _ (AF3HalfWidth.bracket_upper d ha' hk hL hLU hpos hneg hs)
  exact sub_le_sub (mul_le_mul_of_nonneg_left (by linarith only [hnorm]) (by positivity)) hp

/-- The terminal half cell uses the normal peak and covers all finite
shapes above its lower endpoint as well as the normal corner. -/
theorem terminal_half_cell {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (left : Bool) {a L U s : ℝ} (ha : 2 ≤ a) (hs : 0 < s) (hL : 0 < L) (hLU : L ≤ U)
    (hpos : 0 ≤ AF3HalfWidth.widthScore (halfDistances x hn left) a (a/2) L)
    (hneg : AF3HalfWidth.widthScore (halfDistances x hn left) a (a/2) U ≤ 0)
    (q : Option ℝ) (hq : ∀ b, q = some b → a ≤ b) :
    SS3VariableHalf.halfHeight x hn s q left ≤
      exp (halfCellLogBound (halfDistances x hn left) a (a/2) (log 2-log (2*π)/2) L U) := by
  let d := halfDistances x hn left
  have ha' : 0 < a := by linarith
  have hbr := AF3HalfWidth.bracket_upper (C := log 2-log (2*π)/2) d ha'
    (by positivity) hL hLU hpos hneg hs
  cases q with
  | none =>
    rw [half_normal_eq]
    apply exp_le_exp.mpr
    apply le_trans _ hbr
    apply sub_le_sub le_rfl
    rw [Finset.mul_sum,Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    have hz : 0 ≤ (d i)^2/(a*s^2) := by positivity
    have h := mul_le_mul_of_nonneg_left
      (log_le_sub_one_of_pos (show 0 < 1+(d i)^2/(a*s^2) by positivity)) ha'.le
    have he : a*((1+(d i)^2/(a*s^2))-1) = (d i)^2/s^2 := by
      field_simp [ha'.ne',hs.ne'] <;> ring
    rw [he] at h
    linarith only [h]
  | some b =>
    have hab := hq b rfl
    have hb := ha'.trans_le hab
    have hnorm := AF3StudentGamma.normalizer_mono_bound.2 b hb
    rw [half_eq]
    apply exp_le_exp.mpr
    apply le_trans _ hbr
    apply sub_le_sub (mul_le_mul_of_nonneg_left (by linarith only [hnorm]) (by positivity))
    rw [Finset.mul_sum,Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    simpa only [d,div_mul_eq_div_div_swap] using
      student_terminal_penalty ha' hab (z := (halfDistances x hn left i)^2/s^2) (by positivity)


end
end UnivariateML.AF3StudentBounds
end
