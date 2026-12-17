module

public import Asymptotics.Families.SgedUsc
public import Asymptotics.Families.GedPhysicalClosure

set_option linter.style.header false

/-! # The free SGED closed optimum is the ordinary supremum

At finite shape keep the join and total kernel width fixed and perturb
the skew fraction into the open interval. This preserves zero penalty
on a previously absent side, including observations at the join.
For a uniform fit the symmetric subfamily already recovers the value.

## Deviations

The sample size is positive. The ordinary family uses kernel parameters
and shape at least one. No attainment of the ordinary supremum is assumed.
-/

@[expose] public section

open Real Set Filter Topology
namespace Asymptotics.SgedData
open SgedFree Rate2EndpointCriterion
open UnivariateML.TwoPiece2SGED (freeShapeLogLik)

variable {n : ℕ} {y : Fin n → ℝ} {x : Trial}

def ordinary (y : Fin n → ℝ) : Set ℝ :=
  {z | ∃ r v c W : ℝ, r ∈ Ioo (0 : ℝ) 1 ∧ 1 ≤ v ∧ 0 < W ∧
    z = freeShapeLogLik y r v c W}

theorem ll_finite (hn : 0 < n) (y : Fin n → ℝ)
    (hr : x.2.1 ∈ Ioo (0 : ℝ) 1) (ht : 0 < x.2.2) (hW : 0 < width n x) :
    ll y x = freeShapeLogLik y x.2.1 (n / x.2.2)
      (Rate2EndpointCriterion.join n x.1.1 x.1.2 x.2.1) (width n x) := by
  unfold width
  rw [likelihood_exact hn _ hr ht hW]
  simp only [ll, charge, ite_eq_right (mul_pos hr.1 ht).ne',
    ite_eq_right (mul_pos (sub_pos.mpr hr.2) ht).ne', depth, Bool.false_eq_true, ↓reduceIte,
    height_eq, width, Finset.sum_add_distrib]

theorem ordinary_iff (hn : 0 < n) {z : ℝ} :
    z ∈ ordinary y ↔ ∃ x, feasible y x ∧ x.2.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < x.2.2 ∧ z = ll y x := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  constructor
  · rintro ⟨r,v,c,W,hr,hv,hW,rfl⟩
    let x : Trial := ((n*(r*W-c),n*(c+(1-r)*W-1)),r,n/v)
    have he : width n x = W := by
      simp only [width, totalWidth, x]
      field_simp
      ring
    have hc : Rate2EndpointCriterion.join n x.1.1 x.1.2 r = c := by
      change -x.1.1/n + r * width n x = c
      rw [he]
      simp only [x]
      field_simp
      ring
    have ht : 0 < x.2.2 := div_pos hn' (zero_lt_one.trans_le hv)
    have hp : feasible y x :=
      ⟨⟨⟨hr.1.le,hr.2.le⟩,⟨ht.le,div_le_self hn'.le hv⟩,he.symm ▸ hW⟩,
       fun h ↦ ((mul_pos hr.1 ht).ne' h).elim, fun h ↦
         ((mul_pos (sub_pos.mpr hr.2) ht).ne' h).elim⟩
    refine ⟨x,hp,hr,ht,?_⟩
    rw [ll_finite hn y hr ht hp.1.2.2, he, show x.2.1 = r from rfl, hc,
      show (n : ℝ) / x.2.2 = v by exact div_div_cancel₀ hn'.ne']
  · rintro ⟨x,hx,hr,ht,rfl⟩
    exact ⟨_,_,_,_,hr,(one_le_div ht).mpr hx.1.2.1.2,hx.1.2.2,
      ll_finite hn y hr ht hx.1.2.2⟩

private theorem side_limit (hn : 0 < n) {b : Bool} {r d W t : ℝ} (hr : 0 ≤ r)
    (hW : 0 < W) (ht : 0 < t) (hc : covered y b r d t)
    {u : ℝ → ℝ} (hu : Tendsto u (𝓝[>] 0) (𝓝 r))
    (hp : ∀ᶠ s in 𝓝[>] 0, 0 < u s) :
    Tendsto (fun s ↦ charge y b (u s) W (d + n*((u s-r)*W)) t)
      (𝓝[>] 0) (𝓝 (charge y b r W d t)) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rcases hr.eq_or_lt with h|h
  · subst r
    simp only [charge,zero_mul,ite_true,sub_zero]
    apply tendsto_const_nhds.congr'
    filter_upwards [hp] with s hs
    rw [ite_eq_right (mul_pos hs ht).ne']
    symm
    apply Finset.sum_eq_zero
    intro i _
    have he : 1 - (depth b n (y i) + (d+n*(u s*W))) / (n*(u s*W)) ≤ 0 := by
      rw [sub_nonpos,le_div_iff₀ (mul_pos hn' (mul_pos hs hW))]
      linarith only [hc (zero_mul _) i]
    rw [edgePower,max_eq_right he,Real.zero_rpow (div_pos hn' ht).ne']
  · rw [charge, ite_eq_right (mul_pos h ht).ne']
    have hd := (((hu.sub_const r).mul_const W).const_mul (n : ℝ)).const_add d
    rw [sub_self,zero_mul,mul_zero,add_zero] at hd
    have ha := (hu.mul_const W).const_mul (n : ℝ)
    have hf (i : Fin n) := (((hd.const_add (depth b n (y i))).div ha
      (mul_pos hn' (mul_pos h hW)).ne').const_sub 1).max (tendsto_const_nhds (x := 0))
    apply (tendsto_finsetSum Finset.univ fun i _ ↦
      (hf i).rpow_const (Or.inr (div_pos hn' ht).le)).congr'
    filter_upwards [hp] with s hs
    exact (ite_eq_right (mul_pos hs ht).ne').symm

theorem closure_le (hn : 0 < n) (hx : feasible y x) {L : ℝ}
    (hu : L ∈ upperBounds (ordinary y)) : ll y x ≤ L := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let W := width n x
  have hW : 0 < W := hx.1.2.2
  rcases hx.1.2.1.1.eq_or_lt with h|h
  · let m := -x.1.1/n + W/2
    have hf : GedPhysical.feasible false y ((m,W),0) := by
      refine ⟨⟨hW,le_rfl,zero_le_one,by simp⟩,?_⟩
      intro _ i
      have hl : 0 ≤ (n : ℝ) * y i + x.1.1 := hx.2.1 (by rw [← h,mul_zero]) i
      have hr : 0 ≤ (n : ℝ) * (1-y i) + x.1.2 := hx.2.2 (by rw [← h,mul_zero]) i
      change |y i - m| ≤ W / 2
      unfold m W width totalWidth
      rw [abs_le]
      constructor <;> field_simp <;> linarith only [hl,hr]
    have hr : (1 : ℝ)/2 ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
    have hh : L ∈ upperBounds (GedPhysical.ordinary (1/2) false y) := by
      rintro z ⟨v,c,b,hv,hb,_,he⟩
      exact hu ⟨1/2,v,c,b,hr,hv,hb,he⟩
    have hv := GedPhysical.closure_le hr hf hh
    simpa [ll, height_eq, charge, ← h, Twopiece4GedProfilePath.gammaTerm, Gamma_one,
      GedPhysical.score, W] using hv
  · let r := x.2.1
    let u (s : ℝ) := (1-s)*r+s/2
    have hr : 0 ≤ r := hx.1.1.1
    have hr' : 0 ≤ 1-r := sub_nonneg.mpr hx.1.1.2
    have ht : Tendsto u (𝓝[>] 0) (𝓝 r) := by
      simpa [u,ContinuousWithinAt] using
        (show Continuous u by unfold u; fun_prop).continuousWithinAt
        (x := 0) (s := Ioi 0)
    have hp : ∀ᶠ s in 𝓝[>] 0, u s ∈ Ioo (0 : ℝ) 1 := by
      filter_upwards [self_mem_nhdsWithin,mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds one_pos)]
        with s hs hs'
      have he : 0 ≤ 1-s := sub_nonneg.mpr (le_of_lt hs')
      have hz : 0 < s := hs
      unfold u
      constructor
      · positivity
      · linarith only [hz, mul_nonneg he hr']
    have hl := side_limit hn hr hW h hx.2.1 ht (hp.mono fun _ hs ↦ hs.1)
    have hg := side_limit hn hr' hW h hx.2.2 (ht.const_sub 1)
      (hp.mono fun _ hs ↦ sub_pos.mpr hs.2)
    apply le_of_tendsto ((hl.add hg).const_sub (height n x))
    filter_upwards [hp] with s hs
    let z : Trial := ((x.1.1+n*((u s-r)*W),x.1.2+n*((1-u s-(1-r))*W)),u s,x.2.2)
    have he : width n z = W := by
      change 1 + ((x.1.1+n*((u s-r)*W)) + (x.1.2+n*((1-u s-(1-r))*W))) / n = W
      rw [show (x.1.1+n*((u s-r)*W)) + (x.1.2+n*((1-u s-(1-r))*W)) =
        x.1.1 + x.1.2 by ring]
      rfl
    have hf : feasible y z := ⟨⟨⟨hs.1.le,hs.2.le⟩,hx.1.2.1,by rw [he]; exact hW⟩,
      fun he ↦ ((mul_pos hs.1 h).ne' he).elim,
      fun he ↦ ((mul_pos (sub_pos.mpr hs.2) h).ne' he).elim⟩
    have hv : ll y z ≤ L := hu ((ordinary_iff hn).mpr ⟨z,hf,hs,h,rfl⟩)
    rw [ll,height_eq,he] at hv
    rw [height_eq]
    exact hv

/-- A closed global optimizer recovers the supremum over finite shapes
and two strictly positive side widths. -/
theorem optimal_value (hn : 0 < n) (hw : win y x) : IsLUB (ordinary y) (ll y x) := by
  refine ⟨?_,fun _ h ↦ closure_le hn hw.1 h⟩
  intro a ha
  obtain ⟨z,hz,_,_,rfl⟩ := (ordinary_iff hn).mp ha
  have hv : value y z ≤ value y x := hw.2 hz.1
  simpa only [value,ite_eq_left hz,ite_eq_left hw.1,EReal.coe_le_coe_iff] using hv

/-- Ordinary attainment is equivalent to the existence of a closed
winner on the interior branch. This includes ties with boundary fits. -/
theorem finite_iff (hn : 0 < n) :
    (∃ a, IsGreatest (ordinary y) a) ↔
      ∃ x, win y x ∧ x.2.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < x.2.2 := by
  constructor
  · rintro ⟨a,ha,hmax⟩
    obtain ⟨x,hx,hr,ht,rfl⟩ := (ordinary_iff hn).mp ha
    refine ⟨x,⟨hx,?_⟩,hr,ht⟩
    intro z _
    change value y z ≤ value y x
    rw [value, value, ite_eq_left hx]
    split
    · next hz => exact EReal.coe_le_coe_iff.mpr (closure_le hn hz hmax)
    · exact bot_le
  · rintro ⟨x,hx,hr,ht⟩
    exact ⟨ll y x,(ordinary_iff hn).mpr ⟨x,hx.1,hr,ht,rfl⟩,(optimal_value hn hx).1⟩

end Asymptotics.SgedData
