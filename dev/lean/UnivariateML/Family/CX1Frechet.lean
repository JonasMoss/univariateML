module

public import UnivariateML.Family.AE15Frechet
public import UnivariateML.Generic.CX1Intervals
import Mathlib.Tactic

/-!
# The held-scale Fréchet crossing

The three comparisons use exact dyadic rectangle tests for the physical
likelihood. A failed value bound can be replaced by a nonzero location
score, because a conditional location maximum is interior in the full
positive-gap chart.
-/

@[expose] public section

namespace UnivariateML.CX1Frechet

open Real Set MeasureTheory
open Inclusion Inclusion.IntervalDyadicReal
open CX1Intervals (Box width verify verify_sound lt_of_isTrue)

noncomputable section

private def value (r k d : ℝ) : ℝ :=
  let A := log d
  let B := log (d+1/20)
  let C := log (d+r)
  8*log k-(1+k)*(3*A+4*B+C) -
    (3*Real.exp (-k*A)+4*Real.exp (-k*B)+Real.exp (-k*C))

private def scoreNum (r k d : ℝ) : ℝ :=
  let u := d+1/20
  let v := d+r
  let p := k*Real.exp (-k*log d)-(1+k)
  let q := k*Real.exp (-k*log u)-(1+k)
  let h := k*Real.exp (-k*log v)-(1+k)
  3*p*u*v+4*q*d*v+h*d*u

private def shapeNum (r k d : ℝ) : ℝ :=
  let A := log d
  let B := log (d+1/20)
  let C := log (d+r)
  8+k*(3*(Real.exp (-k*A)-1)*A+4*(Real.exp (-k*B)-1)*B+
    (Real.exp (-k*C)-1)*C)

private theorem value_eq {r k d : ℝ} (hr : 0 ≤ r) (hd : 0 < d) :
    value r k d = Frechet.logLik (W1Frechet.sample r) k d 1 := by
  have h₁ : 0 < (1/20 : ℝ)+d := by positivity
  have hr' : 0 < r+d := add_pos_of_nonneg_of_pos hr hd
  simp only [value, Frechet.logLik, Frechet.logDensity, Fin.sum_univ_succ,
    W1Frechet.sample, Fin.val_zero, Fin.val_succ, Finset.univ_eq_empty,
    Finset.sum_empty]
  norm_num [Real.rpow_def_of_pos hd, Real.rpow_def_of_pos h₁, Real.rpow_def_of_pos hr']
  rw [add_comm d (1/20), add_comm d r]
  ring

private theorem max_gap_score {r k d : ℝ} (hr : 0 ≤ r) (hd : 0 < d)
    (hm : IsMaxOn (fun u ↦ Frechet.logLik (W1Frechet.sample r) k u 1) (Ioi 0) d) :
    scoreNum r k d = 0 := by
  let F := fun u : ℝ ↦ (1+k)*log u + Real.exp (-k*log u)
  let G := fun u : ℝ ↦ (1+k-k*Real.exp (-k*log u))/u
  have hF (u : ℝ) (hu : 0 < u) : HasDerivAt F (G u) u := by
    have hD := (hasDerivAt_id u).log hu.ne'
    convert (hD.const_mul (1+k)).add ((hD.const_mul (-k)).exp) using 1
    · rfl
    · simp only [G, id_eq]
      ring
  have hmid : 0 < d+1/20 := by positivity
  have hout : 0 < d+r := add_pos_of_pos_of_nonneg hd hr
  have hD : HasDerivAt (value r k) (-(3*G d+4*G (d+1/20)+G (d+r))) d := by
    have ha := (hF _ hmid).comp d ((hasDerivAt_id d).add_const (1/20))
    have hb := (hF _ hout).comp d ((hasDerivAt_id d).add_const r)
    convert (hasDerivAt_const d (8*log k)).sub
      ((((hF d hd).const_mul 3).add (ha.const_mul 4)).add hb) using 1
    · funext u
      unfold value F
      dsimp
      ring
    · ring
  have hv : IsMaxOn (value r k) (Ioi 0) d := by
    intro u hu
    change value r k u ≤ value r k d
    rw [value_eq hr hu, value_eq hr hd]
    exact hm hu
  have hzero := (hv.isLocalMax (Ioi_mem_nhds hd)).hasDerivAt_eq_zero hD
  have he : scoreNum r k d = (d*(d+1/20)*(d+r)) * (-(3*G d+4*G (d+1/20)+G (d+r))) := by
    dsimp [scoreNum, G]
    field_simp [hd.ne', hmid.ne', hout.ne']
    ring
  rw [he, hzero, mul_zero]

private theorem max_shape_score {r k d a c : ℝ} (hk : 0 < k)
    (ha : a < k) (hc : k < c)
    (hm : IsMaxOn (fun u ↦ value r u d) (Icc a c) k) : shapeNum r k d = 0 := by
  let A := log d
  let B := log (d+1/20)
  let C := log (d+r)
  let J := fun u : ℝ ↦ 8/u-(3*A+4*B+C) +
    (3*A*Real.exp (-u*A)+4*B*Real.exp (-u*B)+C*Real.exp (-u*C))
  have hE (z : ℝ) : HasDerivAt (fun u : ℝ ↦ Real.exp (-u*z))
      (-z*Real.exp (-k*z)) k := by
    convert ((hasDerivAt_id k).neg.mul_const z).exp using 1
    · rfl
    · change -z*Real.exp (-k*z) = Real.exp (-k*z)*(-1*z)
      ring
  have hD : HasDerivAt (fun u ↦ value r u d) (J k) k := by
    convert (((hasDerivAt_id k).log hk.ne').const_mul 8).sub
      (((hasDerivAt_id k).const_add 1).mul_const (3*A+4*B+C)) |>.sub
        ((((hE A).const_mul 3).add ((hE B).const_mul 4)).add (hE C)) using 1
    · rfl
    · dsimp [J]
      ring
  have hN : Icc a c ∈ nhds k := Icc_mem_nhds ha hc
  have hz := (hm.isLocalMax hN).hasDerivAt_eq_zero hD
  have he : shapeNum r k d = k * (J k) := by
    dsimp [shapeNum,J,A,B,C]
    field_simp
    ring
  rw [he,hz,mul_zero]

private def precision : ℕ := 40

private def constant (q : ℚ) : Interval Dyadic := rat q precision

private theorem constant_mem (q : ℚ) : (q : ℝ) ∈ constant q :=
  ratCast_mem q precision

private def intervalLog (I : Interval Dyadic) : Interval Dyadic :=
  CX1Intervals.log I precision

private def intervalExp (I : Interval Dyadic) : Interval Dyadic :=
  CX1Intervals.quickExp I precision

private def intervals (K D R : Interval Dyadic) : Interval Dyadic × Interval Dyadic × Interval Dyadic :=
  let U := D.add (constant (1/20))
  let V := D.add R
  let A := intervalLog D
  let B := intervalLog U
  let C := intervalLog V
  let v₀ := intervalExp (K.neg.mul A)
  let v₁ := intervalExp (K.neg.mul B)
  let v₂ := intervalExp (K.neg.mul C)
  let p₀ := (K.mul v₀).sub ((constant 1).add K)
  let p₁ := (K.mul v₁).sub ((constant 1).add K)
  let p₂ := (K.mul v₂).sub ((constant 1).add K)
  ((((constant 8).mul (intervalLog K)).sub
    (((constant 1).add K).mul ((((constant 3).mul A).add ((constant 4).mul B)).add C))).sub
    ((((constant 3).mul v₀).add ((constant 4).mul v₁)).add v₂),
   (((((constant 3).mul p₀).mul U).mul V).add ((((constant 4).mul p₁).mul D).mul V)).add
     ((p₂.mul D).mul U),
   (constant 8).add (K.mul (((((constant 3).mul (v₀.sub (constant 1))).mul A).add
     (((constant 4).mul (v₁.sub (constant 1))).mul B)).add ((v₂.sub (constant 1)).mul C))))

set_option maxHeartbeats 1000000 in
-- Check membership in each component of the interval expression.
private theorem intervals_sound {k d r : ℝ} {K D R : Interval Dyadic}
    (hk : k ∈ K) (hd : d ∈ D) (hr : r ∈ R)
    (hk' : 0 < k) (hd' : 0 < d) (hr' : 0 ≤ r) :
    value r k d ∈ (intervals K D R).1 ∧ scoreNum r k d ∈ (intervals K D R).2.1 ∧
      shapeNum r k d ∈ (intervals K D R).2.2 := by
  have h1 : (1 : ℝ) ∈ constant 1 := by simpa using constant_mem 1
  have h3 : (3 : ℝ) ∈ constant 3 := by simpa using constant_mem 3
  have h4 : (4 : ℝ) ∈ constant 4 := by simpa using constant_mem 4
  have h8 : (8 : ℝ) ∈ constant 8 := by simpa using constant_mem 8
  have hc : (1/20 : ℝ) ∈ constant (1/20) := by simpa using constant_mem (1/20)
  have hu := add_mem hd hc
  have hv := add_mem hd hr
  have ha := CX1Intervals.log_mem hd hd' precision
  have hb := CX1Intervals.log_mem hu (by positivity) precision
  have hx := CX1Intervals.log_mem hv (add_pos_of_pos_of_nonneg hd' hr') precision
  have he₀ := CX1Intervals.quickExp_mem (mul_mem (neg_mem hk) ha) precision
  have he₁ := CX1Intervals.quickExp_mem (mul_mem (neg_mem hk) hb) precision
  have he₂ := CX1Intervals.quickExp_mem (mul_mem (neg_mem hk) hx) precision
  have hp := add_mem h1 hk
  have h₀ := sub_mem (mul_mem hk he₀) hp
  have h₁ := sub_mem (mul_mem hk he₁) hp
  have h₂ := sub_mem (mul_mem hk he₂) hp
  refine ⟨sub_mem
    (sub_mem (mul_mem h8 (CX1Intervals.log_mem hk hk' precision))
      (mul_mem hp (add_mem (add_mem (mul_mem h3 ha) (mul_mem h4 hb)) hx)))
    (add_mem (add_mem (mul_mem h3 he₀) (mul_mem h4 he₁)) he₂), ?_, ?_⟩
  · exact add_mem (add_mem (mul_mem (mul_mem (mul_mem h3 h₀) hu) hv)
      (mul_mem (mul_mem (mul_mem h4 h₁) hd) hv)) (mul_mem (mul_mem h₂ hd) hu)
  · exact add_mem h8 (mul_mem hk (add_mem
      (add_mem (mul_mem (mul_mem h3 (sub_mem he₀ h1)) ha)
        (mul_mem (mul_mem h4 (sub_mem he₁ h1)) hb))
      (mul_mem (sub_mem he₂ h1) hx)))

private def splitAxis (B : Box) : Fin 3 :=
  let k := width (B 0)
  let d := 4 * width (B 1)
  let r := width (B 2) * Dyadic.ofIntWithPrec 1 4
  if d ≤ k ∧ r ≤ k then 0 else if r ≤ d then 1 else 2

private def check (K D A C : Interval Dyadic) (B : Box) : Bool :=
  let F := intervals (B 0) (B 1) (B 2)
  let G := intervals K D (B 2)
  let Z := constant 0
  ((F.2.1.lt Z).isTrue || (Z.lt F.2.1).isTrue ||
    ((A.lt (B 0)).isTrue && ((B 0).lt C).isTrue &&
      ((F.2.2.lt Z).isTrue || (Z.lt F.2.2).isTrue))) || (F.1.lt G.1).isTrue

private theorem check_sound {K D A C : Interval Dyadic} {k d a c : ℝ}
    (hk : k ∈ K) (hd : d ∈ D) (ha : a ∈ A) (hc : c ∈ C) (hk' : 0 < k) (hd' : 0 < d)
    (B : Box) (hcheck : check K D A C B = true)
    (x : Fin 3 → ℝ) (hx : ∀ i, x i ∈ B i)
    (h₀ : 0 < x 0) (h₁ : 0 < x 1) (h₂ : 0 ≤ x 2)
    (hs : scoreNum (x 2) (x 0) (x 1) = 0)
    (ht : a < x 0 → x 0 < c → shapeNum (x 2) (x 0) (x 1) = 0) :
    value (x 2) (x 0) (x 1) < value (x 2) k d := by
  have hF := intervals_sound (hx 0) (hx 1) (hx 2) h₀ h₁ h₂
  have hG := intervals_sound hk hd (hx 2) hk' hd' h₂
  have hz : (0 : ℝ) ∈ constant 0 := by simpa using constant_mem 0
  simp only [check, Bool.or_eq_true, Bool.and_eq_true] at hcheck
  rcases hcheck with ((h | h) | ⟨⟨hl,hu⟩,ht'⟩) | h
  · exact ((lt_of_isTrue hF.2.1 hz h).ne hs).elim
  · exact ((lt_of_isTrue hz hF.2.1 h).ne' hs).elim
  · have h0 := ht (lt_of_isTrue ha (hx 0) hl) (lt_of_isTrue (hx 0) hc hu)
    rcases ht' with h | h
    · exact ((lt_of_isTrue hF.2.2 hz h).ne h0).elim
    · exact ((lt_of_isTrue hz hF.2.2 h).ne' h0).elim
  · exact lt_of_isTrue hF.1 hG.1 h

private def box (K R : Interval Dyadic) : Box :=
  ![K, ⟨Dyadic.ofIntWithPrec 1 4, 1⟩, R]

private def lowBand : Interval Dyadic := ⟨1, (constant (6/5)).ub⟩
private def highBand : Interval Dyadic := ⟨(constant (6/5)).lb, 10⟩
private def outlierBand : Interval Dyadic := ⟨39,40⟩

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1000000 in
-- Allow the kernel to replay this subdivision certificate.
private theorem left_checked :
    verify splitAxis (check (constant (63/40)) (constant (88/125)) (constant 1) (constant (6/5))) 48
      (box lowBand (constant 39)) = true := by
  decide +kernel

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1000000 in
-- Allow the kernel to replay this subdivision certificate.
private theorem right_checked :
    verify splitAxis (check (constant 1) (constant (237/500)) (constant (6/5)) (constant 10)) 48
      (box highBand (constant 40)) = true := by
  decide +kernel

set_option maxRecDepth 100000 in
set_option maxHeartbeats 1000000 in
-- Allow the kernel to replay this subdivision certificate.
private theorem barrier_checked :
    verify splitAxis (check (constant 1) (constant (237/500)) (constant (6/5)) (constant (6/5))) 48
      (box (constant (6/5)) outlierBand) = true := by
  decide +kernel

private theorem dyadic_one : (1 : Dyadic).toReal = 1 := by
  simp only [Dyadic.toReal, show (1 : Dyadic).toRat = 1 by decide, Rat.cast_one]

private theorem box_mem {k d r : ℝ} {K R : Interval Dyadic}
    (hk : k ∈ K) (hd : d ∈ Icc (1/16) 1) (hr : r ∈ R) :
    ∀ i : Fin 3, (![k,d,r] : Fin 3 → ℝ) i ∈ box K R i := by
  intro i
  fin_cases i
  · exact hk
  · have he : (Dyadic.ofIntWithPrec 1 4).toReal = 1/16 := by
      norm_num [Dyadic.toReal, Dyadic.toRat_ofIntWithPrec_eq_mul_two_pow]
    change d ∈ (⟨Dyadic.ofIntWithPrec 1 4, 1⟩ : Interval Dyadic)
    rw [mem_iff_mem_map, Interval.mem_map_iff]
    refine ⟨?_,?_⟩
    · intro l hl
      obtain rfl : Dyadic.ofIntWithPrec 1 4 = l := by simpa using hl
      exact he.symm ▸ hd.1
    · intro u hu
      obtain rfl : (1 : Dyadic) = u := by simpa [eq_comm] using hu
      exact dyadic_one.symm ▸ hd.2
  · exact hr

private theorem low_mem {k : ℝ} (hk : k ∈ Icc (1 : ℝ) (6/5)) : k ∈ lowBand := by
  have h : (6/5 : ℝ) ∈ constant (6/5) := by simpa using constant_mem (6/5)
  rw [mem_iff_mem_map, Interval.mem_map_iff] at h ⊢
  refine ⟨?_,fun u hu ↦ hk.2.trans (h.2 u hu)⟩
  intro l hl
  have he : l = 1 := by simpa [lowBand,eq_comm] using hl
  subst l
  simpa [dyadic_one] using hk.1

private theorem high_mem {k : ℝ} (hk : k ∈ Icc (6/5 : ℝ) 10) : k ∈ highBand := by
  have h : (6/5 : ℝ) ∈ constant (6/5) := by simpa using constant_mem (6/5)
  rw [mem_iff_mem_map, Interval.mem_map_iff] at h ⊢
  refine ⟨fun l hl ↦ (h.1 l hl).trans hk.1,?_⟩
  intro u hu
  have he : u = 10 := by simpa [highBand,eq_comm] using hu
  subst u
  simpa [Dyadic.toReal_ofNat] using hk.2

private theorem outlier_mem {r : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) : r ∈ outlierBand := by
  rw [mem_iff_mem_map, Interval.mem_map_iff]
  refine ⟨?_,?_⟩
  · intro l hl
    obtain rfl : (39 : Dyadic) = l := by simpa [outlierBand] using hl
    simpa [Dyadic.toReal_ofNat] using hr.1
  · intro u hu
    obtain rfl : (40 : Dyadic) = u := by simpa [outlierBand] using hu
    simpa [Dyadic.toReal_ofNat] using hr.2

private def bandHeight (r k : ℝ) : ℝ :=
  sSup ((fun d ↦ Frechet.logLik (W1Frechet.sample r) k d 1) '' Icc (1/16) 1)

private theorem profile_data :
    ContinuousOn (fun p : ℝ × ℝ ↦ bandHeight p.1 p.2) (Icc 39 40 ×ˢ Ici 1) ∧
    (∀ r ∈ Icc 39 40, ∀ k ≥ 1, ∃ d ∈ Icc (1/16) 1,
      Frechet.logLik (W1Frechet.sample r) k d 1 = bandHeight r k ∧
      IsMaxOn (fun d ↦ Frechet.logLik (W1Frechet.sample r) k d 1) (Ioi 0) d) ∧
    ∀ r ∈ Icc 39 40, ∀ k ≥ 10, bandHeight r k < bandHeight r 1 := by
  let counts : Fin 1 → ℕ := fun _ ↦ 1
  have hn : 0 < Fintype.card (AE11Occupied.Occupied counts) :=
    Fintype.card_pos_iff.mpr ⟨⟨0,by decide⟩⟩
  exact (AE15Frechet.held_sigma counts hn one_pos).2.2

private theorem profile_compare {k d a c : ℝ} {K D A C S T : Interval Dyadic}
    (hk : k ∈ K) (hd : d ∈ D) (hk' : 1 ≤ k) (hd' : 0 < d)
    (ha : a ∈ A) (hc : c ∈ C) (ha' : 1 ≤ a)
    (hcheck : verify splitAxis (check K D A C) 48 (box S T) = true)
    {r b : ℝ} (hr : r ∈ Icc (39 : ℝ) 40) (hb : b ∈ Icc a c)
    (hb' : b ∈ S) (hr' : r ∈ T) (hmaxB : IsMaxOn (bandHeight r) (Icc a c) b) :
    bandHeight r b < bandHeight r k := by
  have hr0 : 0 ≤ r := (by norm_num : (0 : ℝ) ≤ 39).trans hr.1
  have hB : 1 ≤ b := ha'.trans hb.1
  obtain ⟨e,he,hE,hmax⟩ := profile_data.2.1 r hr b hB
  have he' : 0 < e := (by norm_num : (0 : ℝ) < 1/16).trans_le he.1
  have hscore := max_gap_score hr0 he' hmax
  have hshape (hL : a < b) (hR : b < c) : shapeNum r b e = 0 := by
    refine max_shape_score (zero_lt_one.trans_le (ha'.trans hb.1)) hL hR ?_
    intro u hu
    change value r u e ≤ value r b e
    rw [value_eq hr0 he',value_eq hr0 he',hE]
    obtain ⟨v,_,hv,hm⟩ := profile_data.2.1 r hr u (ha'.trans hu.1)
    have hh := hm he'
    change Frechet.logLik (W1Frechet.sample r) u e 1 ≤
      Frechet.logLik (W1Frechet.sample r) u v 1 at hh
    exact hh.trans (hv ▸ hmaxB hu)
  let P := fun x : Fin 3 → ℝ ↦
    0 < x 0 → 0 < x 1 → 0 ≤ x 2 → scoreNum (x 2) (x 0) (x 1) = 0 →
      (a < x 0 → x 0 < c → shapeNum (x 2) (x 0) (x 1) = 0) →
      value (x 2) (x 0) (x 1) < value (x 2) k d
  have h := verify_sound splitAxis (check K D A C) (P := P)
    (check_sound hk hd ha hc (zero_lt_one.trans_le hk') hd') hcheck (box_mem hb' he hr')
  have hlt := h (zero_lt_one.trans_le (ha'.trans hb.1)) he' hr0 hscore hshape
  change value r b e < value r k d at hlt
  rw [value_eq hr0 he', hE, value_eq hr0 hd'] at hlt
  obtain ⟨u,hu,hU,huopt⟩ := profile_data.2.1 r hr k hk'
  have hh := huopt hd'
  change Frechet.logLik (W1Frechet.sample r) k d 1 ≤
    Frechet.logLik (W1Frechet.sample r) k u 1 at hh
  exact hlt.trans_le (hh.trans_eq hU)

private def lower : Set ℝ := Icc 1 (6/5)
private def upper : Set ℝ := Icc (6/5) 10

private theorem height_on_interval (r : ℝ) (hr : r ∈ Icc 39 40) :
    ContinuousOn (bandHeight r) (Ici 1) :=
  ContinuousOn.comp (f := fun k : ℝ ↦ (r,k)) profile_data.1
    (continuous_const.prodMk continuous_id).continuousOn (fun _ h ↦ ⟨hr,h⟩)

private theorem band_bounded {r : ℝ} (hr : r ∈ Icc 39 40) {U : Set ℝ}
    (hU : IsCompact U) (hsub : U ⊆ Ici 1) :
    BddAbove (bandHeight r '' U) :=
  (hU.image_of_continuousOn ((height_on_interval r hr).mono hsub)).bddAbove

private theorem lower_sub : lower ⊆ Ici 1 := fun _ h ↦ h.1
private theorem upper_sub : upper ⊆ Ici 1 := fun _ h ↦ (by norm_num : (1 : ℝ) ≤ 6/5).trans h.1
private theorem lower_ne : lower.Nonempty := ⟨1,by norm_num [lower]⟩
private theorem upper_ne : upper.Nonempty := ⟨6/5,by norm_num [upper]⟩

private theorem left_order :
    sSup (bandHeight 39 '' lower) < sSup (bandHeight 39 '' upper) := by
  have hr : (39 : ℝ) ∈ Icc 39 40 := by norm_num [mem_Icc]
  obtain ⟨b,hb,hm⟩ := (show IsCompact lower from isCompact_Icc).exists_isMaxOn (f := bandHeight 39) lower_ne
    ((height_on_interval 39 hr).mono lower_sub)
  have heq : sSup (bandHeight 39 '' lower) = bandHeight 39 b :=
    (hm.isLUB hb).csSup_eq (lower_ne.image _)
  rw [heq]
  have hlt := profile_compare (k := 63/40) (d := 88/125) (a := 1) (c := 6/5)
    (by simpa using constant_mem (63/40))
    (by simpa using constant_mem (88/125)) (by norm_num) (by norm_num)
    (by simpa using constant_mem 1) (by simpa using constant_mem (6/5)) le_rfl left_checked
    hr hb (low_mem hb) (by simpa using constant_mem 39) hm
  exact hlt.trans_le (le_csSup (band_bounded hr (show IsCompact upper from isCompact_Icc) upper_sub)
    ⟨63/40,by norm_num [upper],rfl⟩)

private theorem right_order :
    sSup (bandHeight 40 '' upper) < sSup (bandHeight 40 '' lower) := by
  have hr : (40 : ℝ) ∈ Icc 39 40 := by norm_num [mem_Icc]
  obtain ⟨b,hb,hm⟩ := (show IsCompact upper from isCompact_Icc).exists_isMaxOn (f := bandHeight 40) upper_ne
    ((height_on_interval 40 hr).mono upper_sub)
  have heq : sSup (bandHeight 40 '' upper) = bandHeight 40 b :=
    (hm.isLUB hb).csSup_eq (upper_ne.image _)
  rw [heq]
  have hlt := profile_compare (k := 1) (d := 237/500) (a := 6/5) (c := 10)
    (by simpa using constant_mem 1)
    (by simpa using constant_mem (237/500)) le_rfl (by norm_num)
    (by simpa using constant_mem (6/5)) (by simpa using constant_mem 10) (by norm_num) right_checked
    hr hb (high_mem hb) (by simpa using constant_mem 40) hm
  exact hlt.trans_le (le_csSup (band_bounded hr (show IsCompact lower from isCompact_Icc) lower_sub)
    ⟨1,by norm_num [lower],rfl⟩)

private theorem barrier_loses {r : ℝ} (hr : r ∈ Icc 39 40) :
    bandHeight r (6/5) < bandHeight r 1 :=
  profile_compare (k := 1) (d := 237/500) (a := 6/5) (c := 6/5)
    (by simpa using constant_mem 1)
    (by simpa using constant_mem (237/500)) le_rfl (by norm_num)
    (by simpa using constant_mem (6/5)) (by simpa using constant_mem (6/5)) (by norm_num)
    barrier_checked hr ⟨le_rfl,le_rfl⟩ (by simpa using constant_mem (6/5)) (outlier_mem hr)
    (fun u hu ↦ (congrArg (bandHeight r) (le_antisymm hu.2 hu.1)).le)

/-- The least equality of the compact shape-band maxima on the written
eight-observation path is interior to the outlier bracket. It gives
a finite global maximizing pair on each strict side of the separator. -/
theorem held_sigma_crossing :
    let L := fun r (p : ℝ × ℝ) ↦ Frechet.logLik (W1Frechet.sample r) p.1 p.2 1
    let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
    let H := fun r k ↦ sSup ((fun d ↦ L r (k,d)) '' Icc (1/16) 1)
    ∃ rS ∈ Ioo (39 : ℝ) 40,
      IsLeast {r ∈ Icc (39 : ℝ) 40 | sSup (H r '' Icc 1 (6/5)) =
        sSup (H r '' Icc (6/5) 10)} rS ∧
      ∃ p ∈ D, ∃ q ∈ D, p.1 < 6/5 ∧ 6/5 < q.1 ∧
        IsMaxOn (L rS) D p ∧ IsMaxOn (L rS) D q := by
  intro L D H
  have hloss : ∀ r ∈ Icc (39 : ℝ) 40, ∀ b ∈ (Ici 1 \ (upper ∪ lower)) ∪ (upper ∩ lower),
      bandHeight r b < max (sSup (bandHeight r '' upper)) (sSup (bandHeight r '' lower)) := by
    intro r hr b hb
    suffices h : bandHeight r b < bandHeight r 1 by
      exact h.trans_le ((le_csSup (band_bounded hr (show IsCompact lower from isCompact_Icc) lower_sub)
        (show bandHeight r 1 ∈ bandHeight r '' lower from ⟨1,by norm_num [lower],rfl⟩)).trans
        (le_max_right _ _))
    rcases hb with ⟨hb,hex⟩ | ⟨hu,hl⟩
    · have h₁ : 1 ≤ b := hb
      have h₁₀ : 10 ≤ b := by
        by_contra! h
        apply hex
        rcases le_total b (6/5) with hh | hh
        · exact Or.inr ⟨h₁,hh⟩
        · exact Or.inl ⟨hh,h.le⟩
      exact profile_data.2.2 r hr b h₁₀
    · have h : b = 6/5 := le_antisymm hl.2 hu.1
      rw [h]
      exact barrier_loses hr
  obtain ⟨r,hr,hleast,⟨b,hb,a,ha,hbm,ham⟩,_⟩ := W1Crossing.first_crossing bandHeight
    (L := upper) (R := lower) (D := Ici (1 : ℝ))
    (by norm_num : (39 : ℝ) < 40) (show IsCompact upper from isCompact_Icc)
    (show IsCompact lower from isCompact_Icc) upper_ne lower_ne upper_sub lower_sub
    (profile_data.1.mono (Set.prod_mono Subset.rfl upper_sub))
    (profile_data.1.mono (Set.prod_mono Subset.rfl lower_sub)) left_order right_order hloss
  have hr' : r ∈ Icc (39 : ℝ) 40 := ⟨hr.1.le,hr.2.le⟩
  have hsep₁ : a < 6/5 := lt_of_le_of_ne ha.1.2 (fun h ↦ ha.2 (h.symm ▸ (by norm_num [upper] : (6/5 : ℝ) ∈ upper)))
  have hsep₂ : 6/5 < b := lt_of_le_of_ne hb.1.1 (fun h ↦ hb.2 (h ▸ (by norm_num [lower] : (6/5 : ℝ) ∈ lower)))
  obtain ⟨e,he,hE,hem⟩ := profile_data.2.1 r hr' a (lower_sub ha.1)
  obtain ⟨d,hd,hD,hdm⟩ := profile_data.2.1 r hr' b (upper_sub hb.1)
  have he' : 0 < e := (by norm_num : (0 : ℝ) < 1/16).trans_le he.1
  have hd' : 0 < d := (by norm_num : (0 : ℝ) < 1/16).trans_le hd.1
  refine ⟨r,hr,⟨⟨hleast.1.1,hleast.1.2.symm⟩,fun t ht ↦ hleast.2 ⟨ht.1,ht.2.symm⟩⟩,
    (a,e),⟨lower_sub ha.1,he'⟩,(b,d),⟨upper_sub hb.1,hd'⟩,hsep₁,hsep₂,?_⟩
  have hheight (p : ℝ × ℝ) (hp : p ∈ D) : L r p ≤ bandHeight r p.1 := by
    obtain ⟨u,_,hu,hum⟩ := profile_data.2.1 r hr' p.1 hp.1
    exact (hum hp.2).trans_eq hu
  exact ⟨fun p hp ↦ (hheight p hp).trans ((ham hp.1).trans_eq hE.symm),
    fun p hp ↦ (hheight p hp).trans ((hbm hp.1).trans_eq hD.symm)⟩

/-- The five-level a.e. uniqueness at positive held scale and the exact
exception at scale one, for every fixed positive occupied-count pattern. -/
theorem held_sigma {k : ℕ} (counts : Fin k → ℕ)
    (hn : 0 < Fintype.card (AE11Occupied.Occupied counts)) {s : ℝ} (hs : 0 < s) :
    (let n := Fintype.card (AE11Occupied.Occupied counts)
     let w := AE11Occupied.counts counts
     let L := fun (x : Fin n → ℝ) (m : ℝ) (p : ℝ × ℝ) ↦
       Frechet.logLik (AE5Lomax.expanded w (fun i ↦ x i-m)) p.1 p.2 s
     let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
     5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
       ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
       ((∃! p, p ∈ D ∧ IsMaxOn (L x m) D p) ↔ ∃ i, m < x i)) ∧
    (let L := fun r (p : ℝ × ℝ) ↦ Frechet.logLik (W1Frechet.sample r) p.1 p.2 1
     let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
     let H := fun r k ↦ sSup ((fun d ↦ L r (k,d)) '' Icc (1/16) 1)
     ∃ rS ∈ Ioo (39 : ℝ) 40,
       IsLeast {r ∈ Icc (39 : ℝ) 40 | sSup (H r '' Icc 1 (6/5)) =
         sSup (H r '' Icc (6/5) 10)} rS ∧
       ∃ p ∈ D, ∃ q ∈ D, p.1 < 6/5 ∧ 6/5 < q.1 ∧
         IsMaxOn (L rS) D p ∧ IsMaxOn (L rS) D q) :=
  ⟨(AE15Frechet.held_sigma counts hn hs).2.1,held_sigma_crossing⟩

end

end UnivariateML.CX1Frechet

end
