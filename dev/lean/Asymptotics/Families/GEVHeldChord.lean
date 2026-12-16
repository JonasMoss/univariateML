module

public import Asymptotics.Families.GEVHeldShapeOracle
import all Asymptotics.Families.GEVHeldShapeOracle
import Mathlib.LinearAlgebra.Matrix.PosDef
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-!
# GEV local comparison under curved restrictions

## Deviations

The exact global fit assumption starts at sample size two. When location
and scale are free, even a fixed shape permits arbitrarily large density
at a single observation. Measurable maximizing sequences on the stated
sample sizes are hypotheses. The restricted information, cancellation
and Gaussian projection lemmas include exponent one.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix

namespace Asymptotics.Endpoint.GEV

/-! Chord localization applies to curved parameter holds: the score
condition is required only along the chord, not on an entire tangent plane.
The likelihood curvature is ambient, so the interpolation need not
remain in the held slice. -/

theorem heldChord_fractional_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hmin : ∃ j < n, r*(h.1+d j) ≤ R)
    (hscore : ∀ t : ℝ, 0 ≤ t → |∑ i ∈ Finset.range n,lineScore (d i) h (t • (η0-h)) 0| ≤
      η*mixedNorm r (Real.sqrt n) (t • (η0-h)))
    (hsmall : η*ε < c*ε^2/(2*max 1 ((R+ε)^2))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  let L := max 1 ((R+ε)^2)
  have hL : 0 < L := zero_lt_one.trans_le (le_max_left _ _)
  have hL1 : 1 ≤ L := le_max_left _ _
  have hLE : (R+ε)^2 ≤ L := le_max_right _ _
  let κ := c*ε^2/L
  obtain ⟨j,hj,hjR⟩ := hmin
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hjpos : 0 < q.1+d j := (hfeas q hq).2 j hj
    have hgap : r*(q.1+d j) ≤ R+ε := by
      have hu' : u*p.1 ≤ |p.1| := by
        calc
          _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
          _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
      have hmul := mul_le_mul_of_nonneg_left hu' hr.le
      change r*(h.1+u*p.1+d j) ≤ _
      nlinarith only [hjR,hcoords.1,hmul]
    have hInv : r/(R+ε) ≤ (q.1+d j)⁻¹ := by
      rw [← one_div]
      exact (div_le_div_iff₀ (by positivity : 0 < R+ε) hjpos).mpr (by simpa using hgap)
    have hQ : r^2/L ≤ Q := by
      have hQj : ((q.1+d j)⁻¹)^2 ≤ Q :=
        Finset.single_le_sum (f:=fun i ↦ ((q.1+d i)⁻¹)^2) (fun i _ ↦ sq_nonneg _) (Finset.mem_range.mpr hj)
      have hh := pow_le_pow_left₀ (show 0 ≤ r/(R+ε) by positivity) hInv 2
      rw [div_pow] at hh
      exact (div_le_div_of_nonneg_left (sq_nonneg r) (by positivity) hLE).trans (hh.trans hQj)
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore t ht.le
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']


theorem heldChord_critical_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η k : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hk : 0 < k)
    (hhR : r*|h.1| ≤ R)
    (hclear : ∀ i < n, (R+ε)/r ≤ d i)
    (hcrit : k*r^2/2 ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hscore : ∀ t : ℝ, 0 ≤ t → |∑ i ∈ Finset.range n,lineScore (d i) h (t • (η0-h)) 0| ≤
      η*mixedNorm r (Real.sqrt n) (t • (η0-h)))
    (hsmall : η*ε < c*ε^2/(2*max 1 (8/k))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  let L := max 1 (8/k)
  have hL : 0 < L := zero_lt_one.trans_le (le_max_left _ _)
  have hL1 : 1 ≤ L := le_max_left _ _
  have hLE : 8/k ≤ L := le_max_right _ _
  let κ := c*ε^2/L
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hQ : r^2/L ≤ Q := by
      have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤ 4*Q := by
        rw [Finset.mul_sum]
        apply Finset.sum_le_sum
        intro i hi
        have hi' := Finset.mem_range.mp hi
        have hd : 0<d i := (div_pos (by positivity : 0<R+ε) hr).trans_le (hclear i hi')
        have hqpos := (hfeas q hq).2 i hi'
        have hp' : u*p.1 ≤ |p.1| := by
          calc
            _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
            _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
        have hgap : q.1≤d i := by
          have h₁ := mul_le_mul_of_nonneg_left (le_abs_self h.1) hr.le
          have h₂ := mul_le_mul_of_nonneg_left hp' hr.le
          have h₃ := (div_le_iff₀ hr).mp (hclear i hi')
          apply le_of_mul_le_mul_left (a:=r) _ hr
          change r*(h.1+u*p.1)≤r*d i
          nlinarith only [h₁,h₂,h₃,hhR,hcoords.1]
        have hinv := (inv_le_inv₀ (show 0<2*d i by positivity) hqpos).mpr (by linarith only [hgap])
        have hs := pow_le_pow_left₀ (inv_nonneg.mpr (show 0≤2*d i by positivity)) hinv 2
        have he : 4*((2*d i)⁻¹)^2=(d i)⁻¹^2 := by field_simp [hd.ne']; ring
        rw [← he]
        exact mul_le_mul_of_nonneg_left hs (by norm_num)
      have hQ' : k*r^2/8≤Q := by linarith only [hcrit,hsum]
      have hh' : 1/L≤k/8 := by
        have h := (div_le_iff₀ hk).mp hLE
        apply (div_le_iff₀ hL).mpr
        nlinarith only [h]
      have hh := mul_le_mul_of_nonneg_right hh' (sq_nonneg r)
      calc
        _ = (1/L)*r^2 := by ring
        _ ≤ _ := by nlinarith only [hh,hQ']
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore t ht.le
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']



variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- True-endpoint tangent in the (physical Weibull scale, alpha) chart:
location hold is v=0, scale hold is v=a/alpha. -/
def heldChordTangent (v : ℝ) : Fin 2 → ℝ := ![v,1]

noncomputable def heldChordInformation (a α v : ℝ) : ℝ :=
  heldChordTangent v ⬝ᵥ (information a α *ᵥ heldChordTangent v)

theorem heldChordInformation_pos_one_le {a α : ℝ} (ha : 0<a) (hα : 1 ≤ α) (v : ℝ) :
    0 < heldChordInformation a α v := by
  have hn : heldChordTangent v ≠ 0 := by
    intro h
    have he := congrFun h 1
    simpa [heldChordTangent] using he
  simpa [heldChordInformation] using (nuisance_score_moments_one_le ha hα).posDef.dotProduct_mulVec_pos hn

theorem heldChordInformation_pos {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ) :
    0 < heldChordInformation a α v :=
  heldChordInformation_pos_one_le ha hα.le v

/-- Scalar information projection of the unrestricted inverse-score oracle
onto the indicated held-coordinate tangent. -/
noncomputable def heldChordInfluence (a α v : ℝ) (z : Nuisance) : ℝ :=
  (v * (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α) z) 0 +
    (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α) z) 1) / heldChordInformation a α v

theorem heldChordInfluence_continuous (a α v : ℝ) :
    Continuous (heldChordInfluence a α v) := by
  unfold heldChordInfluence
  fun_prop

theorem heldChordInfluence_cancel_one_le {a α : ℝ} (ha : 0<a) (hα : 1 ≤ α) (v : ℝ) (z : Nuisance) :
    heldChordInfluence a α v (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹ z) =
      (v*z 0+z 1)/heldChordInformation a α v := by
  unfold heldChordInfluence
  have hi := (nuisance_score_moments_one_le ha hα).posDef.isUnit
  rw [← mul_apply_eq_comp,← map_mul,
    Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hi),map_one]
  rfl

theorem heldChordInfluence_cancel {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ) (z : Nuisance) :
    heldChordInfluence a α v (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹ z) =
      (v*z 0+z 1)/heldChordInformation a α v :=
  heldChordInfluence_cancel_one_le ha hα.le v z

/-- Joint limit for the exact mixed score experiment with the scalar
restricted nuisance information projection. The endpoint coordinate is
unchanged, and the projected nuisance remains independent of it. -/
theorem heldChord_project_joint {a α : ℝ} (v : ℝ)
    (s : IIDSample P (distanceLaw a α))
    {R : Measure ℝ} [IsProbabilityMeasure R] {Y : ℕ→Ω→ℝ}
    (h : TendstoInDistribution (fun n ω ↦ (Y n ω,
      Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω))) atTop id (fun _ ↦ P)
        (R.prod (multivariateGaussian 0 (information a α)⁻¹))) :
    TendstoInDistribution (fun n ω ↦ (Y n ω,heldChordInfluence a α v
      (Matrix.toEuclideanCLM (𝕜:=ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)))) atTop id (fun _ ↦ P)
        (R.prod ((multivariateGaussian 0 (information a α)⁻¹).map
          (heldChordInfluence a α v))) := by
  let f := heldChordInfluence a α v
  let g : ℝ×Nuisance→ℝ×ℝ := Prod.map id f
  have hg : Continuous g := continuous_id.prodMap (heldChordInfluence_continuous a α v)
  have H := h.continuous_comp hg
  have hmap : (R.prod (multivariateGaussian 0 (information a α)⁻¹)).map g =
      R.prod ((multivariateGaussian 0 (information a α)⁻¹).map f) := by
    unfold g
    rw [← Measure.map_prod_map _ _ measurable_id (heldChordInfluence_continuous a α v).measurable,
      Measure.map_id]
  let : IsProbabilityMeasure ((multivariateGaussian 0 (information a α)⁻¹).map f) :=
    (Measure.isProbabilityMeasure_map_iff (heldChordInfluence_continuous a α v).measurable.aemeasurable).mpr inferInstance
  refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := H.tendsto
  have eq : (⟨(R.prod (multivariateGaussian 0 (information a α)⁻¹)).map (g ∘ id),
      inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=
      ⟨R.prod ((multivariateGaussian 0 (information a α)⁻¹).map f),inferInstance⟩ :=
    Subtype.ext (by simpa only [Function.comp_id] using hmap)
  rw [eq] at hh
  simp only [Measure.map_id]
  apply hh.congr'
  exact Eventually.of_forall fun n ↦ Subtype.ext rfl


/-- Log-scale candidate satisfying the reported location hold identically. -/
noncomputable def heldLocationCandidate (a e β : ℝ) : Param :=
  (e, Real.log (a+e), β)

/-- Log-scale candidate satisfying the reported scale hold identically. -/
noncomputable def heldScaleCandidate (a α e β : ℝ) : Param :=
  (e, Real.log ((a/α)*β), β)

theorem heldLocationCandidate_feasible {a e β : ℝ} (ha : 0<a+e) (hβ : 1<β) :
    logUnchart (heldLocationCandidate a e β) ∈ fitDomain ∧
    (logUnchart (heldLocationCandidate a e β)).1 = -a := by
  unfold heldLocationCandidate logUnchart unchart fitDomain
  simp only [Real.exp_log ha,Set.mem_setOf_eq,Prod.fst,Prod.snd]
  refine ⟨⟨div_pos ha (by linarith),?_,?_⟩,by ring⟩
  · apply (le_div_iff₀ (show 0<β by linarith)).mpr
    linarith
  · exact (div_nonpos_of_nonpos_of_nonneg (by norm_num) (by linarith : 0≤β)).trans (by norm_num)

theorem heldScaleCandidate_feasible {a α e β : ℝ} (ha : 0<a) (hα : 0<α) (hβ : 1<β) :
    logUnchart (heldScaleCandidate a α e β) ∈ fitDomain ∧
    (logUnchart (heldScaleCandidate a α e β)).2.1 = a/α := by
  have hp : 0<a/α*β := mul_pos (div_pos ha hα) (by linarith)
  unfold heldScaleCandidate logUnchart unchart fitDomain
  simp only [Real.exp_log hp,Set.mem_setOf_eq,Prod.fst,Prod.snd]
  refine ⟨⟨div_pos hp (by linarith),?_,?_⟩,?_⟩
  · apply (le_div_iff₀ (show 0<β by linarith)).mpr
    linarith
  · exact (div_nonpos_of_nonpos_of_nonneg (by norm_num) (by linarith : 0≤β)).trans (by norm_num)
  · field_simp

/-- Log chord error relative to the tangent at a positive base point.
Both directions of the log secant are bounded by the log inequality. -/
theorem heldChord_log_remainder {x y : ℝ} (hx : 0<x) (hy : 0<y) :
    |Real.log y-Real.log x-(y-x)/x| ≤ (y-x)^2/(x*y) := by
  have h₁ := Real.log_le_sub_one_of_pos (div_pos hy hx)
  have h₂ := Real.log_le_sub_one_of_pos (div_pos hx hy)
  rw [Real.log_div hy.ne' hx.ne'] at h₁
  rw [Real.log_div hx.ne' hy.ne'] at h₂
  have hnon : Real.log y-Real.log x-(y-x)/x ≤ 0 := by
    rw [sub_div,div_self hx.ne']
    linarith only [h₁]
  rw [abs_of_nonpos hnon]
  have he : (y-x)/x+(x/y-1)=(y-x)^2/(x*y) := by
    field_simp
    ring
  rw [← he]
  linarith only [h₂]

theorem heldLocationCandidate_chord {a e e' β β' : ℝ}
    (he : 0<a+e) (he' : 0<a+e') :
    |(heldLocationCandidate a e' β').2.1-(heldLocationCandidate a e β).2.1-
      (e'-e)/(a+e)| ≤ (e'-e)^2/((a+e)*(a+e')) := by
  have h := heldChord_log_remainder he he'
  have hdiff : a+e'-(a+e)=e'-e := by ring
  rw [hdiff] at h
  exact h

theorem heldScaleCandidate_chord {a α e e' β β' : ℝ}
    (ha : 0<a) (hα : 0<α) (hβ : 0<β) (hβ' : 0<β') :
    |(heldScaleCandidate a α e' β').2.1-(heldScaleCandidate a α e β).2.1-
      (β'-β)/β| ≤ (β'-β)^2/(β*β') := by
  unfold heldScaleCandidate
  dsimp only
  rw [Real.log_mul (div_pos ha hα).ne' hβ'.ne',
    Real.log_mul (div_pos ha hα).ne' hβ.ne',
    show Real.log (a/α)+Real.log β'-(Real.log (a/α)+Real.log β)=
      Real.log β'-Real.log β by ring]
  exact heldChord_log_remainder hβ hβ'


/-- Restricted score oracle in the fractional regime. Setting v=0 or
v=a/alpha selects the physical location or scale hold respectively. -/
theorem heldChord_fractional_score_joint {a α : ℝ} (ha : 0<a) (h1 : 1<α) (h2 : α<2)
    (v : ℝ) (s : IIDSample P (distanceLaw a α))
    (b : EstimatorSequence Ω ℝ) (hb : EndpointOracle s b) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ (Edge.scale (coefficient a α) α n*b.estimate n ω,
      (v*normalizedScore s (nuisanceScore a α) n ω 0+
        normalizedScore s (nuisanceScore a α) n ω 1)/heldChordInformation a α v))
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod
        ((multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v))) := by
  let := poissonLaw_probability α
  have H := heldChord_project_joint v s (endpoint_score_joint ha h1 h2 s b hb)
  simpa only [heldChordInfluence_cancel ha h1] using H

/-- Restricted score oracle in the critical regime. -/
theorem heldChord_critical_score_joint {a : ℝ} (ha : 0<a)
    (v : ℝ) (s : IIDSample P (distanceLaw a 2)) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2,
       (v*normalizedScore s (nuisanceScore a 2) n ω 0+
        normalizedScore s (nuisanceScore a 2) n ω 1)/heldChordInformation a 2 v))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod
        ((multivariateGaussian 0 (information a 2)⁻¹).map (heldChordInfluence a 2 v))) := by
  have H := heldChord_project_joint v s (critical_inverse_score_joint ha s)
  simpa only [heldChordInfluence_cancel ha (show (1:ℝ)<2 by norm_num)] using H


/-- The projected nuisance limit has scalar variance exactly the inverse
of restricted information. -/
theorem heldChordInfluence_law_one_le {a α : ℝ} (ha : 0<a) (hα : 1 ≤ α) (v : ℝ) :
    (multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v) =
      gaussianReal 0 (1/heldChordInformation a α v).toNNReal := by
  let I := information a α
  let J := heldChordInformation a α v
  let t : Nuisance := WithLp.toLp 2 (heldChordTangent v)
  let op := Matrix.toEuclideanCLM (n:=Fin 2) (𝕜:=ℝ)
  let w : Nuisance := J⁻¹ • op I t
  let L := innerSL ℝ w
  let Q := multivariateGaussian (0:Nuisance) I⁻¹
  have hI := (nuisance_score_moments_one_le ha hα).posDef
  have hJ : 0<J := heldChordInformation_pos_one_le ha hα v
  have heJ : ⟪t,op I t⟫=J := by
    rw [Matrix.inner_toEuclideanCLM]
    rfl
  have hL : heldChordInfluence a α v = (L : Nuisance→ℝ) := by
    funext z
    unfold heldChordInfluence
    change (v*(op I z) 0+(op I z) 1)/J=⟪w,z⟫
    rw [show w=J⁻¹ • op I t from rfl,real_inner_smul_left,
      information_inner_comm hI.isHermitian]
    have hh : ⟪t,op I z⟫=v*(op I z) 0+(op I z) 1 := by
      simp [t,heldChordTangent,PiLp.inner_apply,Fin.sum_univ_two,mul_comm]
    rw [hh,div_eq_mul_inv,mul_comm]
  change Q.map (heldChordInfluence a α v)=_
  rw [hL,IsGaussian.map_eq_gaussianReal L]
  have hmean : ∫ x,L x ∂Q=0 := by
    calc
      _ = L (∫ x : Nuisance, id x ∂Q) := L.integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  rw [hmean]
  have hvar : Var[L; Q]=1/J := by
    change Var[fun x : Nuisance ↦ ⟪w,x⟫;Q]=_
    rw [← covarianceBilin_self IsGaussian.memLp_two_id,
      covarianceBilin_multivariateGaussian (Matrix.posDef_inv_iff.mpr hI).posSemidef,
      ← Matrix.inner_toEuclideanCLM]
    have hi (x : Nuisance) : op I⁻¹ (op I x)=x := by
      rw [← mul_apply_eq_comp,← map_mul,
        Matrix.nonsing_inv_mul I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
      rfl
    dsimp only [w]
    rw [map_smul,hi,real_inner_smul_left,real_inner_smul_right,
      information_inner_comm hI.isHermitian,heJ]
    field_simp [hJ.ne']
  rw [hvar]

theorem heldChordInfluence_law {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ) :
    (multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v) =
      gaussianReal 0 (1/heldChordInformation a α v).toNNReal :=
  heldChordInfluence_law_one_le ha hα.le v


def heldLocationDomain (a : ℝ) : Set Param := {p | p∈fitDomain ∧ p.1 = -a}
def heldScaleDomain (a α : ℝ) : Set Param := {p | p∈fitDomain ∧ p.2.1=a/α}

def HeldChordFits {a α : ℝ} (S : Set Param) (s : IIDSample P (distanceLaw a α))
    (m : EstimatorSequence Ω Param) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, m.estimate n ω ∈ S ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω)

theorem heldLocation_consistency {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldChordFits (heldLocationDomain a) s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop
      (fun _ ↦ (0,Real.log a,α)) := by
  have hc := held_consistency ha hα s m (heldLocationDomain a) (fun _ h ↦ h.1)
    ⟨truth_mem ha hα,by simp [unchart]⟩ hm
  have h := consistent_map hc (logChart_continuousAt_truth ha hα)
  rwa [logChart_truth ha hα] at h

theorem heldScale_consistencyGEV {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : HeldChordFits (heldScaleDomain a α) s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop
      (fun _ ↦ (0,Real.log a,α)) := by
  have hc := held_consistency ha hα s m (heldScaleDomain a α) (fun _ h ↦ h.1)
    ⟨truth_mem ha hα,rfl⟩ hm
  have h := consistent_map hc (logChart_continuousAt_truth ha hα)
  rwa [logChart_truth ha hα] at h

theorem heldChord_fit_feasible {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    {n : ℕ} (d : ℕ → ℝ) (hd : ∀ i < n, 0 < d i) (p : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβ : 1 < (logChart p).2.2)
    (S : Set Param) (htruthS : unchart (0,a,α) ∈ S)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) S p) :
    ∀ i < n, 0 < (logChart p).1+d i := by
  have htruth : 0 < fitLikelihood (fun i : Fin n ↦ d i) (unchart (0,a,α)) := by
    refine Finset.prod_pos fun i _ ↦ ?_
    rw [density_chart ha hα (by simpa using hd i i.isLt),zero_add,distanceDensity,ite_eq_left (hd i i.isLt)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr ha) _) (by linarith)) (Real.rpow_pos_of_pos (hd i i.isLt) _)) (Real.exp_pos _)
  have hpos := htruth.trans_le (hm htruthS)
  intro i hi
  by_contra! hf
  have hzero : density (d i) p = 0 := by
    rw [← logUnchart_logChart hp.1 hξ,logUnchart_density hβ,distanceDensity,ite_eq_right (not_lt.mpr hf)]
  exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ (⟨i,hi⟩ : Fin n)) hzero)

/-- Log likelihood comparison with every feasible interior-chart point. -/
theorem heldChord_fit_log_compare {n : ℕ} (d : ℕ → ℝ) (p q : Param)
    (hp : p ∈ fitDomain) (hξ : p.2.2 < 0) (hβp : 1 < (logChart p).2.2)
    (hfp : ∀ i < n, 0 < (logChart p).1+d i)
    (hβq : 1 < q.2.2) (hfq : ∀ i < n, 0 < q.1+d i)
    (S : Set Param) (hq : logUnchart q ∈ S)
    (hm : IsMaxOn (fitLikelihood (fun i : Fin n ↦ d i)) S p) :
    (∑ i ∈ Finset.range n,localLog (d i) q) ≤ ∑ i ∈ Finset.range n,localLog (d i) (logChart p) := by
  have he : logUnchart (logChart p) = p := logUnchart_logChart hp.1 hξ
  have hp' (i : Fin n) : 0 < density (d i) p := he ▸ local_density_pos hβp (hfp i i.isLt)
  have hq' (i : Fin n) : 0 < density (d i) (logUnchart q) := local_density_pos hβq (hfq i i.isLt)
  have h := Real.strictMonoOn_log.monotoneOn (Finset.prod_pos fun i _ ↦ hq' i)
    (Finset.prod_pos fun i _ ↦ hp' i) (hm hq)
  unfold fitLikelihood at h
  rw [Real.log_prod (fun i _ ↦ (hq' i).ne'),Real.log_prod (fun i _ ↦ (hp' i).ne')] at h
  rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
  simp_rw [localLog_eq_log_density hβq (hfq _ (Fin.isLt _)),localLog_eq_log_density hβp (hfp _ (Fin.isLt _)),he]
  exact h



end Asymptotics.Endpoint.GEV
end
