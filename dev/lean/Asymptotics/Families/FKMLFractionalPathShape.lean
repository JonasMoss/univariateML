module

public import Asymptotics.Families.FKMLFractionalDerivative
public import Asymptotics.Families.FKMLFractionalRemainder
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform comparison of the FKML score times its gap

On every quantile interval bounded away from one, factor the product into
smooth functions of bounded variables. Compare quantiles by relative distance
to allow arbitrary ratios of very small gaps.

## Deviations
The comparison concerns the deterministic endpoint chart, with both shapes
in the open fractional interval.
-/

@[expose] public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLFractional
namespace Path

variable {x y z a b t r p u c : ℝ}

def rel (x y : ℝ) := |x - y| / max x y

theorem rel_comm (x y : ℝ) : rel x y = rel y x := by
  rw [rel, rel, abs_sub_comm, max_comm]

theorem rel_nn (hx : 0 < x) (y : ℝ) : 0 ≤ rel x y := by
  unfold rel
  positivity

private theorem rel_ordered (h : y ≤ x) : rel x y = (x - y) / x := by
  rw [rel, max_eq_left h, abs_of_nonneg (sub_nonneg.mpr h)]

private theorem rel_tri' (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) (h : y ≤ x) :
    rel x y ≤ rel x z + rel z y := by
  rw [rel_ordered h]
  rcases le_total x z with h1 | h1
  · rw [rel_ordered (h.trans h1)]
    refine le_add_of_nonneg_of_le (rel_nn hx _) ?_
    rw [div_le_div_iff₀ hx hz]
    nlinarith
  rw [rel_ordered h1]
  rcases le_total y z with h2 | h2
  · rw [rel_ordered h2]
    have hh := div_le_div_of_nonneg_left (sub_nonneg.mpr h2) hz h1
    rw [show (x-y)/x = (x-z)/x + (z-y)/x by ring]
    exact add_le_add le_rfl hh
  · exact le_add_of_le_of_nonneg (div_le_div_of_nonneg_right (by linarith) hx.le) (rel_nn hz _)

theorem rel_tri (hx : 0 < x) (hy : 0 < y) (hz : 0 < z) :
    rel x y ≤ rel x z + rel z y := by
  rcases le_total y x with h | h
  · exact rel_tri' hx hy hz h
  rw [rel_comm x y, rel_comm x z, rel_comm z y, add_comm]
  exact rel_tri' hy hx hz h

private theorem rel_log' (hx : 0 < x) (hy : 0 < y) (h : y ≤ x) :
    rel x y ≤ |log x - log y| := by
  have hh := log_le_sub_one_of_pos (div_pos hy hx)
  rw [log_div hy.ne' hx.ne'] at hh
  rw [rel_ordered h, sub_div, div_self hx.ne']
  exact le_trans (by linarith) (le_abs_self (log x - log y))

theorem rel_log (hx : 0 < x) (hy : 0 < y) : rel x y ≤ |log x - log y| := by
  rcases le_total y x with h | h
  · exact rel_log' hx hy h
  rw [rel_comm, abs_sub_comm]
  exact rel_log' hy hx h

private theorem shape_power (hp : p ∈ Ioc (0 : ℝ) 1) (ha : 0 ≤ a) (ht : 0 ≤ t) :
    |p ^ a - p ^ t| ≤ |a - t| * |log p| := by
  have h := rel_log (rpow_pos_of_pos hp.1 a) (rpow_pos_of_pos hp.1 t)
  rw [log_rpow hp.1, log_rpow hp.1, ← sub_mul, abs_mul] at h
  have h1 := rpow_pos_of_pos hp.1 a
  rw [rel, div_le_iff₀ (by positivity)] at h
  exact h.trans (mul_le_of_le_one_right (by positivity)
    (max_le (rpow_le_one hp.1.le hp.2 ha) (rpow_le_one hp.1.le hp.2 ht)))

def j (b p : ℝ) := (1 - (1 - p) ^ b) / p

private theorem j_mem (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    j b p ∈ Icc (0 : ℝ) 1 := by
  have h1 := sub_pos.mpr hp.2
  have h2 : 1 - p ≤ 1 := by linarith [hp.1]
  refine ⟨div_nonneg (sub_nonneg.mpr (rpow_le_one h1.le h2 (by linarith [hb.1]))) hp.1.le,
    (div_le_iff₀ hp.1).mpr ?_⟩
  linarith [self_le_rpow_of_le_one h1.le h2 hb.2.le]

private theorem shape_j (hc : c < 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) c) :
    |j b p - j r p| ≤ |b-r| * (1-c)⁻¹ := by
  have h1 := sub_pos.mpr (hp.2.trans_lt hc)
  have h2 : 1 - p ≤ 1 := by linarith [hp.1]
  have hlog : |log (1-p)| ≤ (1-c)⁻¹ * p := by
    have h := log_le_sub_one_of_pos (inv_pos.mpr h1)
    rw [log_inv] at h
    rw [abs_of_nonpos (log_nonpos h1.le h2)]
    refine h.trans ?_
    have h3 := sub_pos.mpr hc
    field_simp
    nlinarith [hp.1, hp.2]
  rw [j, j, ← sub_div, sub_sub_sub_cancel_left, abs_div, abs_of_pos hp.1,
    div_le_iff₀ hp.1, mul_assoc, abs_sub_comm]
  exact (shape_power ⟨h1,h2⟩ (by linarith [hb.1] : 0 ≤ b) (by linarith [hr.1] : 0 ≤ r)).trans
    (mul_le_mul_of_nonneg_left hlog (abs_nonneg _))

private theorem power_diff (hu : 0 < u) (h : u ≤ p) (ha : a ∈ Icc (0 : ℝ) 1) :
    0 ≤ p ^ a - u ^ a ∧ p ^ a - u ^ a ≤ p ^ a * ((p-u)/p) := by
  have hp := hu.trans_le h
  have he := self_le_rpow_of_le_one (div_pos hu hp).le ((div_le_one hp).mpr h) ha.2
  rw [div_rpow hu.le hp.le, le_div_iff₀ (rpow_pos_of_pos hp _)] at he
  refine ⟨sub_nonneg.mpr (rpow_le_rpow hu.le h ha.1), ?_⟩
  rw [sub_div, div_self hp.ne']
  linarith

private theorem quantile_j (hc : c < 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) c) (hu : u ∈ Ioc (0 : ℝ) c) (h : u ≤ p) :
    |j b p - j b u| ≤ (1 + (1-c)⁻¹) * rel p u := by
  have hc' := sub_pos.mpr hc
  have hp' := hp.1
  have hu' := hu.1
  obtain ⟨h1,h2⟩ := power_diff (sub_pos.mpr (hp.2.trans_lt hc))
    (sub_le_sub_left h 1) (show b ∈ Icc (0:ℝ) 1 from ⟨by linarith [hb.1],hb.2.le⟩)
  have h3 := sub_pos.mpr (hu.2.trans_lt hc)
  rw [show 1 - u - (1-p) = p-u by ring, div_eq_mul_inv] at h2
  have h4 : (1-u)^b - (1-p)^b ≤ (p-u) * (1-c)⁻¹ := by
    apply h2.trans
    have h5 := rpow_le_one h3.le (by linarith : 1-u ≤ 1) (by linarith [hb.1] : 0 ≤ b)
    have h6 := sub_nonneg.mpr h
    exact (mul_le_of_le_one_left (by positivity) h5).trans
      (mul_le_mul_of_nonneg_left ((inv_le_inv₀ h3 hc').mpr (by linarith [hu.2])) h6)
  have h5 := j_mem hb ⟨hu.1,hu.2.trans_lt hc⟩
  rw [rel_ordered h, ← mul_div_assoc, le_div_iff₀ hp', ← abs_of_pos hp', ← abs_mul,
    abs_of_pos hp', sub_mul, show j b p * p = 1 - (1-p)^b from div_mul_cancel₀ _ hp'.ne']
  have he : j b u * u = 1 - (1-u)^b := div_mul_cancel₀ _ hu'.ne'
  rw [abs_le]
  constructor <;> nlinarith [h5.1,h5.2]

abbrev Data := ℝ × ℝ × ℝ × ℝ × ℝ

def box (c : ℝ) : Set Data :=
  Icc (1/2) 1 ×ˢ Icc (1/2) 1 ×ˢ Icc 0 c ×ˢ Icc 0 1 ×ˢ Icc 0 1

def coords (a b p : ℝ) : Data := (a,b,p,p ^ (1-a),j b p)

def chart (x : Data) : ℝ × ℝ :=
  let a := x.1
  let b := x.2.1
  let p := x.2.2.1
  let k := x.2.2.2.1
  let j' := x.2.2.2.2
  let A := 1 + a * j' * k / b
  (A * ((1-a) - (1-b)*(1-p) ^ (b-2)*p*k) /
    (a * (1 + (1-p) ^ (b-1)*k)^2), log A)

private theorem chart_lip (hc : c < 1) : ∃ K, LipschitzOnWith K chart (box c) := by
  have h : ContDiffOn ℝ 1 chart (box c) := by
    rintro ⟨a,b,p,k,j'⟩ ⟨ha,hb,hp,hk,hj⟩
    change a ∈ Icc (1/2:ℝ) 1 at ha
    change b ∈ Icc (1/2:ℝ) 1 at hb
    change p ∈ Icc (0:ℝ) c at hp
    change k ∈ Icc (0:ℝ) 1 at hk
    change j' ∈ Icc (0:ℝ) 1 at hj
    have ha0 : 0 < a := by linarith [ha.1]
    have hb0 : 0 < b := by linarith [hb.1]
    have hp0 : 0 < 1-p := by linarith [hp.2]
    have hk0 := hk.1
    have hj0 := hj.1
    apply ContDiffAt.contDiffWithinAt
    unfold chart
    fun_prop (disch := (simp only; positivity))
  exact h.exists_lipschitzOnWith one_ne_zero
    ((convex_Icc _ _).prod ((convex_Icc _ _).prod ((convex_Icc _ _).prod
      ((convex_Icc _ _).prod (convex_Icc _ _)))))
    (isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod
      (isCompact_Icc.prod isCompact_Icc))))

private theorem coords_mem (hc : c < 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) c) : coords a b p ∈ box c :=
  ⟨Ioo_subset_Icc_self ha,Ioo_subset_Icc_self hb,Ioc_subset_Icc_self hp,
    ⟨rpow_nonneg hp.1.le _,rpow_le_one hp.1.le (hp.2.trans hc.le) (by linarith [ha.2])⟩,
    j_mem hb ⟨hp.1,hp.2.trans_lt hc⟩⟩

def H (a b p : ℝ) := gap a b p * FKMLFractionalDensity.score a b p

private theorem chart_eq (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    chart (coords a b p) = (H a b p,log (gap a b p) - a * log p) := by
  have hp0 := hp.1
  have hp1 := sub_pos.mpr hp.2
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hk : p ^ (1-a) = p / p ^ a := by rw [rpow_sub hp0,rpow_one]
  have hg : 0 < gap a b p := (rpow_pos_of_pos hp0 a).trans_le
    (power_le_gap ha0 ⟨by linarith,hb.2.le⟩ ⟨hp0.le,hp.2⟩)
  have he : 1 + a * j b p * p ^ (1-a) / b = gap a b p / p ^ a := by
    rw [gap,j,FKMLWindows.opposite,ite_eq_right hb0.ne',hk]
    field_simp
  apply Prod.ext
  · change _ = FKMLFractionalDensity.gap a b p * FKMLFractionalDensity.score a b p
    rw [FKMLFractionalDensity.score_factor hp0]
    simp only [chart,coords,hk,rpow_sub hp0 a 2,rpow_sub_one hp0.ne' a,rpow_two,
      j,FKMLWindows.opposite,ite_eq_right hb0.ne']
    field_simp
  · simp only [chart,coords,he,log_div hg.ne' (rpow_pos_of_pos hp0 a).ne',log_rpow hp0]

private theorem rel_inverse' (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) (h : u ≤ p) :
    rel p u ≤ 6 * rel (gap a b p) (gap a b u) := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hp0 := hp.1
  have hp1 := sub_pos.mpr hp.2
  have hpow := rpow_pos_of_pos hp0 a
  have hlo := power_le_gap ha0 (show b ∈ Icc (-1:ℝ) 1 from ⟨by linarith,hb.2.le⟩)
    (show p ∈ Ico (0:ℝ) 1 from ⟨hp0.le,hp.2⟩)
  have hhi : gap a b p ≤ 3 * p ^ a := by
    have h1 := self_le_rpow_of_le_one hp1.le (show 1-p ≤ 1 by linarith) hb.2.le
    have h2 := self_le_rpow_of_le_one hp0.le hp.2.le ha.2.le
    rw [gap,FKMLWindows.opposite,ite_eq_right hb0.ne',← mul_div_assoc,
      ← le_sub_iff_add_le',div_le_iff₀ hb0]
    nlinarith [ha.2,hb.1]
  have hdiff : p ^ a - u ^ a ≤ gap a b p - gap a b u := by
    have hh := rpow_le_rpow hp1.le (sub_le_sub_left h 1) hb0.le
    simp only [gap,FKMLWindows.opposite,ite_eq_right hb0.ne']
    linarith [mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right
      (sub_le_sub_left hh 1) hb0.le) ha0.le]
  have hpow' := rpow_le_rpow hu.1.le h ha0.le
  have hratio : (p-u)/p ≤ 2 * ((p^a - u^a)/p^a) := by
    have h1 := rpow_le_rpow_of_exponent_ge (div_pos hu.1 hp0) ((div_le_one hp0).mpr h)
      (show 1 ≤ a*2 by linarith [ha.1])
    rw [rpow_one, rpow_mul (div_pos hu.1 hp0).le, rpow_two, div_rpow hu.1.le hp0.le] at h1
    rw [sub_div,div_self hp0.ne',sub_div,div_self hpow.ne']
    nlinarith [sq_nonneg (1-u^a/p^a)]
  rw [rel_ordered h, rel_ordered (show gap a b u ≤ gap a b p by linarith)]
  refine hratio.trans ?_
  rw [← mul_div_assoc,← mul_div_assoc,div_le_div_iff₀ hpow (hpow.trans_le hlo)]
  nlinarith [mul_le_mul_of_nonneg_right hdiff hpow.le,
    mul_le_mul_of_nonneg_left hhi (sub_nonneg.mpr hpow')]

theorem rel_inverse (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    rel p u ≤ 6 * rel (gap a b p) (gap a b u) := by
  rcases le_total u p with h | h
  · exact rel_inverse' ha hb hp hu h
  rw [rel_comm p u,rel_comm (gap a b p)]
  exact rel_inverse' ha hb hu hp h

private theorem dist_quantile' (hc : c < 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) c)
    (hu : u ∈ Ioc (0 : ℝ) c) (h : u ≤ p) :
    dist (coords a b p) (coords a b u) ≤ (1 + (1-c)⁻¹) * rel p u := by
  have h1 := sub_pos.mpr hc
  have h2 := rel_nn hp.1 u
  have h3 : rel p u ≤ (1 + (1-c)⁻¹) * rel p u :=
    le_mul_of_one_le_left h2 (le_add_of_nonneg_right (by positivity))
  have h4 : p - u ≤ rel p u := by
    rw [rel_ordered h,le_div_iff₀ hp.1]
    exact mul_le_of_le_one_right (sub_nonneg.mpr h) (hp.2.trans hc.le)
  have he : 1-a ∈ Icc (0:ℝ) 1 := ⟨by linarith [ha.2],by linarith [ha.1]⟩
  obtain ⟨h5,h6⟩ := power_diff hu.1 h he
  rw [← rel_ordered h] at h6
  simp only [coords, Prod.dist_eq, Real.dist_eq, sub_self,abs_zero,max_le_iff]
  rw [abs_of_nonneg (sub_nonneg.mpr h),abs_of_nonneg h5]
  exact ⟨h2.trans h3,h2.trans h3,h4.trans h3,
    h6.trans ((mul_le_of_le_one_left h2 (rpow_le_one hp.1.le (hp.2.trans hc.le) he.1)).trans h3),
    quantile_j hc hb hp hu h⟩

private theorem dist_quantile (hc : c < 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) c)
    (hu : u ∈ Ioc (0 : ℝ) c) :
    dist (coords a b p) (coords a b u) ≤ (1 + (1-c)⁻¹) * rel p u := by
  rcases le_total u p with h | h
  · exact dist_quantile' hc ha hb hp hu h
  rw [dist_comm,rel_comm]
  exact dist_quantile' hc ha hb hu hp h

private theorem dist_shape (hc : c < 1) (ha : a ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hp : p ∈ Ioc (0 : ℝ) c)
    {D : ℝ} (h1 : |a - t| ≤ D) (h2 : |b - r| ≤ D) :
    dist (coords a b p) (coords t r p) ≤ (1 + (1-c)⁻¹) * (D * (1 + |log p|)) := by
  have h3 := (abs_nonneg _).trans h1
  have h4 := sub_pos.mpr hc
  have h5 : D ≤ D * (1 + |log p|) := le_mul_of_one_le_right h3
    (le_add_of_nonneg_right (abs_nonneg _))
  have h6 := le_mul_of_one_le_left (h3.trans h5)
    (show 1 ≤ 1 + (1-c)⁻¹ from le_add_of_nonneg_right (by positivity))
  have he := shape_power (show p ∈ Ioc (0:ℝ) 1 from ⟨hp.1,hp.2.trans hc.le⟩)
    (sub_nonneg.mpr ha.2.le) (sub_nonneg.mpr ht.2.le)
  rw [sub_sub_sub_cancel_left,abs_sub_comm t] at he
  simp only [coords, Prod.dist_eq, Real.dist_eq, sub_self,abs_zero,max_le_iff]
  refine ⟨h1.trans (h5.trans h6),h2.trans (h5.trans h6),h3.trans (h5.trans h6),
    he.trans (le_trans ?_ h6),(shape_j hc hb hr hp).trans ?_⟩
  · nlinarith [abs_nonneg (log p)]
  rw [mul_comm |b-r|]
  exact mul_le_mul (le_add_of_nonneg_left zero_le_one) (h2.trans h5)
    (abs_nonneg _) (by positivity)

theorem gap_pos' (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < gap a b p :=
  (rpow_pos_of_pos hp.1 a).trans_le (power_le_gap (by linarith [ha.1])
    ⟨by linarith [hb.1],hb.2.le⟩ ⟨hp.1.le,hp.2⟩)

/-- Uniform score comparison allowing arbitrary ratios of the fitted and true gaps. -/
theorem H_comparison (hc : c < 1) :
    ∃ C : ℝ, 0 < C ∧ ∀ {a b t r p u D : ℝ},
      a ∈ Ioo (1/2 : ℝ) 1 → b ∈ Ioo (1/2 : ℝ) 1 →
      t ∈ Ioo (1/2 : ℝ) 1 → r ∈ Ioo (1/2 : ℝ) 1 →
      p ∈ Ioc (0 : ℝ) c → u ∈ Ioc (0 : ℝ) c →
      |a-t| ≤ D → |b-r| ≤ D →
      |H a b u - H t r p| ≤
        C * (D * (1 + |log p|) + rel (gap a b u) (gap t r p)) := by
  obtain ⟨K,hK⟩ := chart_lip hc
  let L := (K : ℝ) * (1 + (1-c)⁻¹)
  have h0 := sub_pos.mpr hc
  have hL : 0 ≤ L := by unfold L; positivity
  refine ⟨6 * L * (L+1) + L + 1, by positivity, ?_⟩
  intro a b t r p u D ha hb ht hr hp hu h1 h2
  have hp' : p ∈ Ioo (0:ℝ) 1 := ⟨hp.1,hp.2.trans_lt hc⟩
  have hu' : u ∈ Ioo (0:ℝ) 1 := ⟨hu.1,hu.2.trans_lt hc⟩
  let E := D * (1 + |log p|)
  let d := rel (gap a b u) (gap t r p)
  have hE0 := (abs_nonneg _).trans h1
  have hE : 0 ≤ E := by unfold E; positivity
  have hd : 0 ≤ d := rel_nn (gap_pos' ha hb hu') _
  have hs := (hK.dist_le_mul _ (coords_mem hc ha hb hp) _ (coords_mem hc ht hr hp)).trans
    (mul_le_mul_of_nonneg_left (dist_shape hc ha hb ht hr hp h1 h2) K.coe_nonneg)
  rw [chart_eq ha hb hp',chart_eq ht hr hp',Prod.dist_eq,← mul_assoc] at hs
  simp only [Real.dist_eq,max_le_iff] at hs
  have hg : rel (gap a b p) (gap t r p) ≤ (L+1)*E := by
    apply (rel_log (gap_pos' ha hb hp') (gap_pos' ht hr hp')).trans
    have hlog : |(a-t) * log p| ≤ E := by
      rw [abs_mul]
      exact mul_le_mul h1 (le_add_of_nonneg_left zero_le_one) (abs_nonneg _) hE0
    have hs' : |log (gap a b p) - a * log p - (log (gap t r p) - t * log p)| ≤ L * E := hs.2
    rw [abs_le] at hs' hlog ⊢
    constructor <;> linarith
  have hq := (hK.dist_le_mul _ (coords_mem hc ha hb hu) _ (coords_mem hc ha hb hp)).trans
    (mul_le_mul_of_nonneg_left (dist_quantile hc ha hb hu hp) K.coe_nonneg)
  rw [chart_eq ha hb hu', chart_eq ha hb hp', Prod.dist_eq, ← mul_assoc] at hq
  simp only [Real.dist_eq,max_le_iff] at hq
  have hr' := rel_tri (gap_pos' ha hb hu') (gap_pos' ha hb hp') (gap_pos' ht hr hp')
  rw [rel_comm (gap t r p)] at hr'
  have hq' : |H a b u - H a b p| ≤ L * (6 * (d + (L+1)*E)) :=
    hq.1.trans (mul_le_mul_of_nonneg_left ((rel_inverse ha hb hu' hp').trans
      (mul_le_mul_of_nonneg_left (hr'.trans (add_le_add le_rfl hg)) (by norm_num))) hL)
  refine (abs_sub_le _ (H a b p) _).trans ((add_le_add hq' hs.1).trans ?_)
  change L * (6 * (d + (L + 1) * E)) + L * E ≤ (6 * L * (L + 1) + L + 1) * (E + d)
  linarith [mul_nonneg hL hd,mul_nonneg (sq_nonneg L) hd]

end Path
end Asymptotics.FKMLFractional
