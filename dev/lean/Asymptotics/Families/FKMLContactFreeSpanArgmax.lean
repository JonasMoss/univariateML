module

public import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization at the contact shape constraint, issue #142

If the fit is far from the constrained quadratic optimum, moving halfway
towards that optimum gains more than the allowed objective error.
-/

public section
open Set
namespace Asymptotics.FKMLContact

private theorem slope_bounds {G : ℝ → ℝ} {r d Z η I c : ℝ} (hr : 0 < r)
    (hc : c ∈ Ioo (1-d) 1) (hg : ContinuousOn G (Icc (1-d) 1))
    (hz : |G 1/r - Z| ≤ η)
    (hD : ∀ y ∈ Ioo (1-d) 1, ∃ D, HasDerivAt G D y ∧ |D/r^2+I| ≤ η) :
    Z-η+(I-η)*(r*(1-c)) ≤ G c/r ∧ G c/r ≤ Z+η+(I+η)*(r*(1-c)) := by
  have hd (y : ℝ) (hy : y ∈ Ioo (1-d) 1) :
      HasDerivAt G (deriv G y) y ∧ |deriv G y/r^2+I| ≤ η := by
    obtain ⟨D,h,h'⟩ := hD y hy
    rw [h.deriv]
    exact ⟨h,h'⟩
  obtain ⟨y,hy,he⟩ := exists_hasDerivAt_eq_slope G (deriv G) hc.2
    (hg.mono (Icc_subset_Icc hc.1.le le_rfl))
    (fun y hy ↦ (hd y ⟨hc.1.trans hy.1, hy.2⟩).1)
  have hu := (hd y ⟨hc.1.trans hy.1,hy.2⟩).2
  have hid : G c/r = G 1/r - deriv G y/r^2 * (r*(1-c)) := by
    rw [he]
    have h := sub_pos.mpr hc.2
    field_simp
    ring
  rw [hid]
  have hn := (mul_pos hr (sub_pos.mpr hc.2)).le
  constructor <;> linarith only [(abs_le.mp hz).1,(abs_le.mp hz).2,
    mul_le_mul_of_nonneg_right (abs_le.mp hu).1 hn,
    mul_le_mul_of_nonneg_right (abs_le.mp hu).2 hn]

theorem span_argmax {I R ε : ℝ} (hI : 0 < I) (hR : 0 < R) (hε : 0 < ε) :
    ∃ η > (0:ℝ), ∀ {F G : ℝ → ℝ} {r d x Z cost : ℝ},
      0 < r → 0 < d → R/I ≤ r*d → |Z| ≤ R → cost ≤ η → x ∈ Icc (1-d) 1 →
      (∀ y ∈ Icc (1-d) 1, F y ≤ F x + cost) →
      (∀ y ∈ Icc (1-d) 1, HasDerivAt F (G y) y) →
      ContinuousOn G (Icc (1-d) 1) → |G 1/r-Z| ≤ η →
      (∀ y ∈ Ioo (1-d) 1, ∃ D, HasDerivAt G D y ∧ |D/r^2+I| ≤ η) →
      |r*(x-1)-min 0 (Z/I)| < ε := by
  let η := min (I/2) (min (I*ε/8/(1+R/I)) (I*ε^2/32))
  have hη : 0 < η := by unfold η; positivity
  refine ⟨η,hη,?_⟩
  intro F G r d x Z cost hr hd hR' hZ hcost hx hmax hF hG h1 hD
  have hη₁ : η ≤ I/2 := min_le_left _ _
  have hη₂ : η*(1+R/I) ≤ I*ε/8 :=
    (le_div_iff₀ (by positivity : 0 < 1+R/I)).mp
      ((min_le_right _ _).trans (min_le_left _ _))
  have hη₃ : cost ≤ I*ε^2/32 := hcost.trans ((min_le_right _ _).trans (min_le_right _ _))
  let u := min (0:ℝ) (Z/I)
  have hu : -(R/I) ≤ u := by
    apply le_min (neg_nonpos.mpr (by positivity))
    rw [← neg_div]
    exact div_le_div_of_nonneg_right (abs_le.mp hZ).1 hI.le
  have hu' : u ≤ 0 := min_le_left _ _
  have huZ : I*u ≤ Z := (le_div_iff₀' hI).mp (min_le_right _ _)
  let y := 1+u/r
  have hy : y ∈ Icc (1-d) 1 := by
    unfold y
    constructor
    · rw [← sub_le_iff_le_add',le_div_iff₀ hr]
      linarith
    exact add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg hu' hr.le)
  have hid : r*(y-1) = u := by unfold y; field_simp; ring
  let m := (x+y)/2
  have hm : m ∈ Icc (1-d) 1 := by
    unfold m
    constructor <;> linarith [hx.1,hx.2,hy.1,hy.2]
  have hstep := hmax m hm
  have hmvt (a b : ℝ) (ha : a ∈ Icc (1-d) 1) (hb : b ∈ Icc (1-d) 1) (hab : a < b) :
      ∃ c ∈ Ioo a b, G c/r * (r*(b-a)) = F b-F a := by
    have hs := Icc_subset_Icc ha.1 hb.2
    obtain ⟨c,hc,he⟩ := exists_hasDerivAt_eq_slope F G hab
      (fun z hz ↦ (hF z (hs hz)).continuousAt.continuousWithinAt)
      (fun z hz ↦ hF z (hs (Ioo_subset_Icc_self hz)))
    refine ⟨c,hc,?_⟩
    rw [he]
    have h := sub_pos.mpr hab
    field_simp
  have hbad : cost < I*ε/8 * (ε/2) := by linarith [mul_pos hI (sq_pos_of_pos hε)]
  change |r*(x-1)-u| < ε
  by_contra! hfar
  rcases le_abs.mp hfar with h|h
  · have hd' : ε/2 ≤ r*(x-m) := by unfold m; linarith
    have hmx : m < x := by nlinarith
    obtain ⟨c,hc,he⟩ := hmvt m x hm hx hmx
    have hcu : r*(1-c) ≤ -u-ε/2 := by
      have hc' := mul_lt_mul_of_pos_left hc.1 hr
      unfold m at hc'
      linarith
    have hneg : u < 0 := by linarith [mul_nonneg hr.le (sub_nonneg.mpr (hc.2.le.trans hx.2))]
    have hz : I*u = Z := by
      have hn : Z/I < 0 := lt_of_not_ge fun hg ↦ hneg.not_ge (le_min le_rfl hg)
      unfold u
      rw [min_eq_right hn.le,mul_div_cancel₀ _ hI.ne']
    have hg := (slope_bounds hr ⟨hm.1.trans_lt hc.1,hc.2.trans_le hx.2⟩ hG h1 hD).2
    have hs : I*ε/8 ≤ -(G c/r) := by
      linarith only [hg,hz,hη₂,mul_le_mul_of_nonneg_left hcu (add_pos hI hη).le,
        mul_le_mul_of_nonneg_left hu hη.le,mul_pos hη hε,mul_pos hI hε]
    linarith only [hbad,he,hstep,mul_le_mul hs hd' (by positivity) (le_trans (by positivity) hs)]
  · have hd' : ε/2 ≤ r*(m-x) := by unfold m; linarith
    have hxm : x < m := by nlinarith
    obtain ⟨c,hc,he⟩ := hmvt x m hx hm hxm
    have hcu : -u+ε/2 ≤ r*(1-c) := by
      have hc' := mul_lt_mul_of_pos_left hc.2 hr
      unfold m at hc'
      linarith
    have hg := (slope_bounds hr ⟨hx.1.trans_lt hc.1,hc.2.trans_le hm.2⟩ hG h1 hD).1
    have hs : I*ε/8 ≤ G c/r := by
      linarith only [hg,huZ,hη₂,mul_le_mul_of_nonneg_left hcu (show 0 ≤ I-η by linarith),
        mul_le_mul_of_nonneg_left hu hη.le,mul_le_mul_of_nonneg_right hη₁ hε.le]
    linarith only [hbad,he,hstep,mul_le_mul hs hd' (by positivity) (le_trans (by positivity) hs)]

end Asymptotics.FKMLContact
