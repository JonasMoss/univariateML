module

public import UnivariateML.Family.AF3StudentBounds
public import Mathlib.Data.Fin.VecNotation

/-! Joined envelope criterion and strict-mass cell screen. The exact
twenty-observation interval replay is `CT1StudentWitness.exact_sample_attains`. -/

@[expose] public section

namespace UnivariateML.AF3StudentCriterion

open Real Set TwoPieceStudent SS3Normal SS3AllFree AF3StudentBounds

noncomputable section

/-- The normal profile upper bound over a join cell. -/
def normalCellUpper {n : ℕ} (x : Fin n → ℝ) (l r : ℝ) : ℝ :=
  let a := ((∑ i, (max (l-x i) 0)^2)/(n : ℝ))^(1/3 : ℝ)
  let b := ((∑ i, (max (x i-r) 0)^2)/(n : ℝ))^(1/3 : ℝ)
  exp ((n : ℝ)*(log 2 - log (2*π)/2 - 1/2 - (3/2)*log (a+b)))

/-- The shape-two entropy bound over a join cell. -/
def dualCellUpper {n : ℕ} (x : Fin n → ℝ) (l r : ℝ) (p : Fin n → ℝ) : ℝ :=
  let d := fun i ↦ if x i < l then l-x i else max (x i-r) 0
  let ω := (3 / (n : ℝ))*∑ i, if x i < l then p i else 0
  exp (n*(log 2+TDist.logNormalizer 2-binEntropy ω) -
    (3/2)*∑ i, (p i*log ((d i)^2/2)+binEntropy (p i)))

/-- A half-cell bracket with its certified bound. An absent upper shape
stands for the terminal cell and gives the normal peak. -/
def halfCellCertified {n : ℕ} (d : Fin n → ℝ) (a : ℝ) (b : Option ℝ)
    (L U H : ℝ) : Prop :=
  let k := a*(1+1/(b.getD 0))/2
  let C := log 2 + (b.elim (-(log (2*π)/2)) TDist.logNormalizer)
  2 ≤ a ∧ 0 < L ∧ L ≤ U ∧
    0 ≤ AF3HalfWidth.widthScore d a k L ∧ AF3HalfWidth.widthScore d a k U ≤ 0 ∧
    exp (halfCellLogBound d a k C L U) ≤ H

/-- The requested shape belongs to a finite cell or to the terminal
cell. Only the latter covers the normal corner. -/
def inHalfCell (q : Option ℝ) (a : ℝ) (b : Option ℝ) : Prop :=
  match q,b with
  | some q,some b => a ≤ q ∧ q ≤ b
  | some q,none => a ≤ q
  | none,some _ => False
  | none,none => True

private theorem projected_penalty {l r x c w A : ℝ} (hx : x ∈ Icc l r)
    (hw : w ∈ Ioo 0 1) (hA : 0 < A) :
    let c' := max l (min r c)
    (((x-c')*A)/side w ((x-c')*A))^2 ≤ (((x-c)*A)/side w ((x-c)*A))^2 := by
  by_cases hl : c < l
  · have hr : c ≤ r := hl.le.trans (hx.1.trans hx.2)
    simp only [min_eq_right hr,max_eq_left hl.le]
    have hres : 0 ≤ (x-l)*A := mul_nonneg (sub_nonneg.mpr hx.1) hA.le
    have hres' : 0 ≤ (x-c)*A := mul_nonneg (sub_nonneg.mpr (hl.le.trans hx.1)) hA.le
    rw [side,if_neg hres.not_gt,side,if_neg hres'.not_gt]
    exact pow_le_pow_left₀ (div_nonneg hres (by linarith [hw.2]))
      (div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_right (sub_le_sub_left hl.le _) hA.le) (by linarith [hw.2])) _
  by_cases hr : r < c
  · simp only [min_eq_left hr.le,max_eq_right (hx.1.trans hx.2)]
    have hneg : (x-c)*A < 0 := mul_neg_of_neg_of_pos (sub_neg.mpr (hx.2.trans_lt hr)) hA
    rcases hx.2.eq_or_lt with h | h
    · rw [h]
      simp only [sub_self,zero_mul,zero_div,zero_pow (by decide : 2 ≠ 0)]
      exact sq_nonneg _
    · have hneg' : (x-r)*A < 0 := mul_neg_of_neg_of_pos (sub_neg.mpr h) hA
      rw [side,if_pos hneg',side,if_pos hneg]
      rw [← neg_sq (((x-r)*A)/w),← neg_sq (((x-c)*A)/w)]
      simp only [← neg_div, ← neg_mul, neg_sub]
      exact pow_le_pow_left₀ (div_nonneg (mul_nonneg (sub_nonneg.mpr h.le) hA.le) hw.1.le)
        (div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_right (sub_le_sub_right hr.le _) hA.le) hw.1.le) _
  · simp only [min_eq_right (le_of_not_gt hr),max_eq_right (le_of_not_gt hl),le_refl]

/-- A strict-mass sample attains when the finite witness exceeds the
normal join-cell, entropy dual and oriented half-cell covers. -/
private theorem strict_mass_cell_witness {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (hmass : ∀ y, 0 < TDist.exponent x y 2)
    {lo hi : ℝ} (hx : ∀ i, x i ∈ Icc lo hi)
    {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain) {N D H : ℝ}
    (h : max N (max D H) < objective x p)
    (hN : ∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧
      ((∃ i, x i < l) ∨ (∃ i, r < x i)) ∧ normalCellUpper x l r ≤ N)
    (hD : ∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧ ∃ v : Fin n → ℝ,
      (∀ i, v i ∈ Icc 0 1) ∧
      (∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → v i = 0) ∧
      (∑ i, v i) = (n : ℝ)/3 ∧ dualCellUpper x l r v ≤ D)
    (hH : ∀ (q : Option ℝ), (∀ q₀, q = some q₀ → 2 ≤ q₀) → ∀ left : Bool,
      ∃ a b L U, inHalfCell q a b ∧ halfCellCertified (halfDistances x hn left) a b L U H) :
    ∃ z ∈ domain, IsMaxOn (objective x) domain z := by
  have hle : lo ≤ hi := (hx ⟨0,hn⟩).1.trans (hx ⟨0,hn⟩).2
  have hproj (c : ℝ) : max lo (min hi c) ∈ Icc lo hi :=
    ⟨le_max_left _ _, max_le hle (min_le_left _ _)⟩
  apply strict_mass_witness x hn hmass hp h
  · intro c s w hs hw
    let c' := max lo (min hi c)
    obtain ⟨l,r,hc,hsep,hB⟩ := hN c' (hproj c)
    have hcomp : normalValue x w c (1/s) ≤ normalValue x w c' (1/s) := by
      unfold normalValue
      apply exp_le_exp.mpr
      apply sub_le_sub le_rfl
      apply mul_le_mul_of_nonneg_left _ (by norm_num)
      exact Finset.sum_le_sum fun i _ ↦ projected_penalty (hx i) hw (one_div_pos.mpr hs)
    exact hcomp.trans ((normal_cell hn x hc.1 hc.2 hs hw hsep).trans hB)
  · intro c s w hs hw
    let c' := max lo (min hi c)
    obtain ⟨l,r,hc,v,hv,hz,hM,hB⟩ := hD c' (hproj c)
    have hcomp : objective x (c,s,2,w) ≤ objective x (c',s,2,w) := by
      unfold objective SS3HeldSkew.objective SS3HeldShapeSkew.value SS3HeldShapeSkew.logLik
      apply exp_le_exp.mpr
      apply sub_le_sub le_rfl
      apply mul_le_mul_of_nonneg_left _ (by norm_num)
      apply Finset.sum_le_sum
      intro i _
      unfold SS3HeldShapeSkew.loss
      apply log_le_log (by positivity)
      exact add_le_add_right (projected_penalty (hx i) hw
        (one_div_pos.mpr (mul_pos (sqrt_pos.mpr (by norm_num : (0:ℝ) < 2)) hs))) 1
    exact hcomp.trans ((shape_two_cell hn x hc.1 hc.2 hs hw v hv hz hM).trans hB)
  · intro s hs q hq left
    obtain ⟨a,b,L,U,hcell,ha,hL,hLU,hpos,hneg,hupper⟩ := hH q hq left
    cases b with
    | none =>
      simp only [Option.getD,div_zero,add_zero,mul_one,Option.elim] at hpos hneg hupper
      rw [show log 2 + -(log (2*π)/2)=log 2-log (2*π)/2 by ring] at hupper
      exact (terminal_half_cell x hn left ha hs hL hLU hpos hneg q (by
        intro b h
        subst q
        exact hcell)).trans hupper
    | some b =>
      cases q with
      | none => exact hcell.elim
      | some q =>
        exact (finite_half_cell x hn left ha hcell.1 hcell.2 hs hL hLU hpos hneg).trans hupper

/-- Exact envelope comparison, together with the strict-mass screen
using the normal, shape-two and oriented half-cell certificates. -/
theorem allFree_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    ((∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p) ∧
    (∀ (lo hi : ℝ), (∀ i, x i ∈ Icc lo hi) →
      (∀ y, 0 < TDist.exponent x y 2) →
      ∀ p ∈ domain, ∀ N D H : ℝ, max N (max D H) < objective x p →
      (∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧
        ((∃ i, x i < l) ∨ (∃ i, r < x i)) ∧ normalCellUpper x l r ≤ N) →
      (∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧ ∃ v : Fin n → ℝ,
        (∀ i, v i ∈ Icc 0 1) ∧
        (∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → v i = 0) ∧
        (∑ i, v i) = (n : ℝ)/3 ∧ dualCellUpper x l r v ≤ D) →
      (∀ (q : Option ℝ), (∀ q₀, q = some q₀ → 2 ≤ q₀) → ∀ left : Bool,
        ∃ a b L U, inHalfCell q a b ∧ halfCellCertified (halfDistances x hn left) a b L U H) →
      ∃ z ∈ domain, IsMaxOn (objective x) domain z) :=
  ⟨envelope_criterion x hn,
    fun _ _ hx hmass _ hp _ _ _ h hN hD hH ↦ strict_mass_cell_witness x hn hmass hx hp h hN hD hH⟩

private def rawSample : Fin 20 → ℤ :=
  ![-67,-47,-38,-27,-20,-19,-8,-8,-8,-7,-6,-6,-5,0,15,17,22,27,74,85]

/-- The written integer sample, translated and divided by its range. -/
@[no_expose] def normalizedSample (i : Fin 20) : ℝ := ((rawSample i : ℝ)+67)/152

/-- The written witness in the join, total-width, shape and left-width
fraction chart. -/
def sampleWitness : ℝ × ℝ × ℝ × ℝ :=
  (77/200, (111713+143348)/10^6, 41/20, 111713/(111713+143348))

private theorem raw_counts (i : Fin 20) :
    (Finset.univ.filter fun j ↦ rawSample j = rawSample i).card ≤ 3 := by
  revert i
  decide

/-- The normalized twenty-point sample has strict subcritical mass and the
prescribed witness lies in the finite chart. The boundary comparisons are
separate from these exact feasibility checks. -/
theorem exact_sample_feasible :
    (∀ y, 0 < TDist.exponent normalizedSample y 2) ∧ sampleWitness ∈ domain := by
  classical
  have hc (y : ℝ) : TDist.multiplicity normalizedSample y ≤ 3 := by
    by_cases h : ∃ i, normalizedSample i = y
    · obtain ⟨i,rfl⟩ := h
      have he :
          (Finset.univ.filter fun j ↦ normalizedSample j = normalizedSample i) =
          (Finset.univ.filter fun j ↦ rawSample j = rawSample i) := by
        ext j
        simp only [Finset.mem_filter,Finset.mem_univ,true_and]
        change ((rawSample j : ℝ)+67)/152 = ((rawSample i : ℝ)+67)/152 ↔ _
        constructor
        · intro h
          have he' : (rawSample j : ℝ) = (rawSample i : ℝ) := by linarith
          exact_mod_cast he'
        · intro h
          rw [h]
      unfold TDist.multiplicity
      rw [he]
      exact raw_counts i
    · have he : (Finset.univ.filter fun j ↦ normalizedSample j = y) = ∅ := by
        ext j
        simp only [Finset.mem_filter,Finset.mem_univ,true_and,Finset.notMem_empty,iff_false]
        exact fun hj ↦ h ⟨j,hj⟩
      unfold TDist.multiplicity
      rw [he, Finset.card_empty]
      decide
  refine ⟨?_,by norm_num [sampleWitness,domain]⟩
  intro y
  have hy : (TDist.multiplicity normalizedSample y : ℝ) ≤ 3 := by exact_mod_cast hc y
  unfold TDist.exponent
  norm_num
  linarith only [hy]


end
end UnivariateML.AF3StudentCriterion
end
