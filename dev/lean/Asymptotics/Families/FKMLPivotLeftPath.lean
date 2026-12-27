module

public import Asymptotics.Families.FKMLPivotLeftLimit
public import Asymptotics.Families.FKMLPivotNet
public import Asymptotics.Families.FKMLPivotPath
import all Asymptotics.Families.FKMLPivotPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local Taylor estimate for the FKML shape at a reference endpoint

## Deviations
Issue #114. The endpoint stays fixed along the shape path. A positive
lower bound for the reference gap controls the Taylor error and the
change in the endpoint tangent.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed.PivotLeft

variable {t r p u a b m x g C d M : ℝ}

private theorem ratio {F : ℝ → ℝ} (ht : 0 < t) (hd : d < 1) (_hM : 0 < M)
    (hp : p ∈ Ioo (0 : ℝ) d) (hu : u ∈ Ioo (0 : ℝ) d)
    (hpg : M ≤ gap t r p) (hug : M ≤ gap t r u)
    (hF : ∀ v ∈ Ioo (0 : ℝ) d, ∃ y, HasDerivAt F y v ∧ |y| * gap t r v ≤ C * jac t r v) :
    |F u - F p| * M ≤ C * |gap t r u - gap t r p| := by
  have h (p u : ℝ) (hp : p ∈ Ioo (0 : ℝ) d) (hu : u ∈ Ioo (0 : ℝ) d)
      (hpg : M ≤ gap t r p) (hpu : p < u) :
      |F u - F p| * M ≤ C * |gap t r u - gap t r p| := by
    have hb (v : ℝ) (hv : v ∈ Icc p u) : v ∈ Ioo (0 : ℝ) d :=
      ⟨hp.1.trans_le hv.1, hv.2.trans_lt hu.2⟩
    have hv (v : ℝ) (h : v ∈ Icc p u) : v ∈ Ioo (0 : ℝ) 1 :=
      ⟨(hb v h).1, (hb v h).2.trans hd⟩
    choose y hy hy' using hF
    obtain ⟨v, h₀, he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope F (deriv F) hpu
      (fun v h ↦ (hy v (hb v h)).continuousAt.continuousWithinAt)
      (fun v h ↦ (hy v (hb v (Ioo_subset_Icc_self h))).differentiableAt.hasDerivAt)
      (gap t r) (jac t r)
      (fun v h ↦ (gap_deriv ht (hv v h)).continuousAt.continuousWithinAt)
      (fun v h ↦ gap_deriv ht (hv v (Ioo_subset_Icc_self h)))
    have h₁ := Ioo_subset_Icc_self h₀
    have hj := jac_pos (r := r) ht (hv v h₁)
    have hgv := hpg.trans ((gap_strictMonoOn ht r).monotoneOn
      (hv p (left_mem_Icc.mpr hpu.le)) (hv v h₁) h₁.1)
    have h' := congrArg abs he
    rw [(hy v (hb v h₁)).deriv, abs_mul, abs_mul, abs_of_pos hj] at h'
    rw [← mul_le_mul_iff_left₀ hj, mul_right_comm, ← h']
    rw [mul_assoc, mul_comm C, mul_assoc]
    exact mul_le_mul_of_nonneg_left
      ((mul_le_mul_of_nonneg_left hgv (abs_nonneg _)).trans (hy' v (hb v h₁))) (abs_nonneg _)
  rcases lt_trichotomy p u with hpu|hpu|hpu
  · exact h p u hp hu hpg hpu
  · simp [hpu]
  rw [abs_sub_comm, abs_sub_comm (gap t r u)]
  exact h u p hu hp hug hpu

private theorem mvt {F : ℝ → ℝ} (hM : 0 < M)
    (hF : ∀ a : ℝ, |a-t| ≤ |x| → ∃ y, HasDerivAt F y a ∧ |y| * M ≤ C) :
    |F (t+x) - F t| * M ≤ C * |x| := by
  let s := Icc (t - |x|) (t + |x|)
  have h (a : ℝ) (ha : a ∈ s) : |a-t| ≤ |x| := by
    rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  have h₁ (a : ℝ) (ha : a ∈ s) : DifferentiableAt ℝ F a := by
    obtain ⟨_,hy,_⟩ := hF a (h a ha)
    exact hy.differentiableAt
  have h₂ (a : ℝ) (ha : a ∈ s) : ‖deriv F a‖ ≤ C / M := by
    obtain ⟨_,hy,hy'⟩ := hF a (h a ha)
    rwa [hy.deriv, norm_eq_abs, le_div_iff₀ hM]
  have h₀ : t ∈ s := ⟨by linarith [abs_nonneg x], by linarith [abs_nonneg x]⟩
  have hx : t + x ∈ s := ⟨by linarith [neg_abs_le x], by linarith [le_abs_self x]⟩
  rw [← le_div_iff₀ hM, mul_div_right_comm]
  simpa only [Real.norm_eq_abs, add_sub_cancel_left] using
    Convex.norm_image_sub_le_of_norm_deriv_le h₁ h₂ (convex_Icc _ _) h₀ hx

private theorem ref_diff (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (ha : 0 < a)
    (hg : g ∈ Ioo (0 : ℝ) 1) (_hM : 0 < M) (hMg : M ≤ g)
    (hu : gap t r u = g) (hp : gap a r p = (if k then 1 else a / t) * g) :
    |pivotRef k a r p - pivotRef k t r u| * M ≤
      |scaledLocation a r p - scaledLocation t r u| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hg0 := hg.1
  apply (mul_le_mul_of_nonneg_left hMg (abs_nonneg _)).trans
  cases k
  · simp only [scaledLocation, hp, hu, pivotRef, Bool.false_eq_true, ↓reduceIte]
    rw [show a / t * g / a * locationScore a r p - g / t * locationScore t r u =
      (locationScore a r p - locationScore t r u) * g / t by field_simp,
      abs_div, abs_mul, abs_of_pos ht0, abs_of_pos hg0]
    rw [le_div_iff₀ ht0]
    exact mul_le_of_le_one_right (by positivity) ht.2.le
  have htq : 1 + t * quantile t r u = g := by
    rw [← hu, ← true_gap ht0]
    rfl
  have haq : 1 + a * quantile a r p = g := by
    simp only [↓reduceIte, one_mul] at hp
    rw [← hp, ← true_gap ha]
    rfl
  have he : (pivotRef true a r p - pivotRef true t r u) * g =
      (g-1) * (scaledLocation a r p - scaledLocation t r u) := by
    simp only [pivotRef, ↓reduceIte, scaleScore, scaledLocation, hp, hu, one_mul,
      show quantile a r p = (g-1)/a from (eq_div_iff ha.ne').mpr (by linarith),
      show quantile t r u = (g-1)/t from (eq_div_iff ht0.ne').mpr (by linarith)]
    ring
  rw [← abs_of_pos hg0, ← abs_mul, he, abs_mul]
  exact mul_le_of_le_one_left (abs_nonneg _) (abs_le.mpr ⟨by linarith, by linarith [hg.2]⟩)

private theorem gap_bounds (k : Bool) {c : ℝ} (hc : c ∈ Ioc (0 : ℝ) 1)
    (hg : g ∈ Ioo (0 : ℝ) (1 / 2)) (hb : |b| ≤ 1 / 4) (hclear : c * g ≤ g + b) :
    pivotGap k g b ∈ Ioo (0 : ℝ) 1 ∧ c * g / 2 ≤ pivotGap k g b ∧
      |pivotGap k g b - g| ≤ 2 * |b| := by
  have hg0 := hg.1
  have hg1 := hg.2
  have hp := mul_pos hc.1 hg.1
  cases k
  · simp only [pivotGap, Bool.false_eq_true, ↓reduceIte, mem_Ioo]
    rw [add_sub_cancel_left]
    exact ⟨⟨by linarith, by linarith [(abs_le.mp hb).2]⟩, by linarith, by linarith [abs_nonneg b]⟩
  have h : 0 < 1 + b := by linarith [(abs_le.mp hb).1]
  simp only [pivotGap, ↓reduceIte, mem_Ioo, div_lt_iff₀ h, le_div_iff₀ h]
  refine ⟨⟨div_pos (hp.trans_le hclear) h, by linarith⟩, ?_, ?_⟩
  · linarith only [hclear, hp, mul_le_mul_of_nonneg_left (abs_le.mp hb).2 hp.le]
  rw [show (g+b)/(1+b) - g = b * (1-g)/(1+b) by field_simp; ring,
    abs_div, abs_mul, abs_of_pos h, abs_of_pos (by linarith : 0 < 1-g), div_le_iff₀ h]
  nlinarith [mul_nonneg (abs_nonneg b) hg0.le, (abs_le.mp hb).1, abs_nonneg b]

private theorem log_bound {F S : ℝ → ℝ} (hM : 0 < M) (hC : 0 < C)
    (hF : ∀ a : ℝ, |a-t| ≤ |x| → HasDerivAt F (S a) a)
    (hS : ∀ a : ℝ, |a-t| ≤ |x| → ∃ y, HasDerivAt S y a ∧ |y| * M ≤ C)
    {S₀ : ℝ} (hb : |S t - S₀| * M ≤ C * (2 * |b|)) :
    |F (t+x) - F t - x * S₀| * M ≤ C * (|x| + 2 * |b|) * |x| := by
  have h : ∀ a : ℝ, |a-t| ≤ |x| → |S a - S₀| * M ≤ C * (|x| + 2 * |b|) := by
    intro a ha
    have h' := mvt (t := t) (x := a - t) (F := S) (C := C) hM
      (fun z hz ↦ hS z (hz.trans ha))
    rw [add_sub_cancel] at h'
    calc
      _ ≤ (|S a - S t| + |S t - S₀|) * M :=
        mul_le_mul_of_nonneg_right (abs_sub_le _ _ _) hM.le
      _ ≤ _ := by
        rw [add_mul, mul_add]
        exact add_le_add (h'.trans (mul_le_mul_of_nonneg_left ha hC.le)) hb
  have h' := mvt (t := t) (x := x) (F := fun z ↦ F z - z * S₀)
    (C := C * (|x| + 2 * |b|)) hM fun a ha ↦
      ⟨_, (hF a ha).sub ((hasDerivAt_id' a).mul_const S₀), by rw [one_mul]; exact h a ha⟩
  rwa [show F (t+x) - (t+x) * S₀ - (F t - t * S₀) = F (t+x) - F t - x * S₀ by ring] at h'

/-- Compare the fitted shape at the reference endpoint with its tangent
at the true law, and control the endpoint score at the same time. -/
theorem on_path (k : Bool) {q : Chart} (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (c : ℝ) (hc : c ∈ Ioc (0 : ℝ) 1) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ b x : ℝ, |b| ≤ d → |x| ≤ d →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      c * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      ∃ v ∈ Ioo (0 : ℝ) 1,
        gap (q.2.1 + x) q.2.2 v =
          (if k then 1 else (q.2.1 + x) / q.2.1) * pivotGap k (gap q.2.1 q.2.2 p) b ∧
        |pivotRef k (q.2.1 + x) q.2.2 v - pivotRef k q.2.1 q.2.2 u| *
          (c * gap q.2.1 q.2.2 p / 4) ≤ C * |x| ∧
        |pivotNet k q p u b b x| * (c * gap q.2.1 q.2.2 p / 4) ≤
          C * (|x| + 2 * |b|) * |x| := by
  let t := q.2.1
  let r := q.2.2
  have ht0 : 0 < t := by unfold t; linarith [ht.1]
  obtain ⟨C,hC,e,he,hU⟩ := uniform k ht hr
  obtain ⟨δ,hδ,hpath⟩ := pivot_path k hq ht hr e he
  obtain ⟨η,hη,_,hsmall⟩ := path_radius ht hr he
  let d := min η (min (δ/2) (1/4))
  have hd : 0 < d := lt_min hη.1 (lt_min (half_pos hδ) (by norm_num))
  have hde : d ≤ e := (min_le_left _ _).trans hη.2
  have hdδ : d < δ := ((min_le_right _ _).trans (min_le_left _ _)).trans_lt (half_lt_self hδ)
  have hd4 : d ≤ 1/4 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨C,hC,d,hd,fun p hp u hu b x hb hx hu' hclear ↦ ?_⟩
  let G := gap t r p
  let g := pivotGap k G b
  let M := c * G / 4
  have hp' : p ∈ Ioo (0:ℝ) e := ⟨hp.1,hp.2.trans_le hde⟩
  have hg0 : 0 < G := (rpow_pos_of_pos hp.1 t).trans_le
    (power_le_gap ht0 hq.2.2 ⟨hp.1.le,hp'.2.trans he.2⟩)
  have hg1 : G < 1/2 := by
    have h := (lt_min_iff.mp (hsmall p ⟨hp.1,hp.2.trans_le (min_le_left _ _)⟩)).2
    unfold G t r; linarith [hη.1]
  obtain ⟨hg,hg',hgb⟩ := gap_bounds k hc ⟨hg0,hg1⟩ (hb.trans hd4) hclear
  have hM : 0 < M := div_pos (mul_pos hc.1 hg0) (by norm_num)
  have hMg : M ≤ g := (show M ≤ c * G / 2 by unfold M; linarith [mul_pos hc.1 hg0]).trans hg'
  have hMG : M ≤ G := by unfold M; linarith [mul_le_mul_of_nonneg_right hc.2 hg0.le]
  obtain ⟨v,hv⟩ := hpath p ⟨hp.1,hp.2.trans hdδ⟩ b (hb.trans hdδ.le)
    ((mul_pos hc.1 hg0).trans_le hclear)
  have ht' := hv t (by rw [show t = q.2.1 from rfl,sub_self,abs_zero]; exact hδ.le)
  have hvt : v t = u := by
    apply (gap_strictMonoOn ht0 r).injOn (show v t ∈ Ioo (0:ℝ) 1 from
      ⟨ht'.1.1,ht'.1.2.trans he.2⟩) hu
    rw [ht'.2.1,hu',show q.2.1 = t from rfl,div_self ht0.ne',ite_self,one_mul]
  let S (a : ℝ) := pivotScore k a r (v a)
  let J (a : ℝ) := scaledLocation a r (v a)
  have hbase : |S t - pivotScore k t r p| * M ≤ C * (2 * |b|) := by
    have hh := ratio (F := pivotScore k t r) ht0 he.2 hM hp' ht'.1 hMG
      (show M ≤ gap t r (v t) by rw [hvt,hu']; exact hMg) (fun z hz ↦ (hU z hz).1)
    apply hh.trans
    apply mul_le_mul_of_nonneg_left _ hC.le
    rw [hvt,hu']
    exact hgb
  have hseg (a : ℝ) (ha : |a-t| ≤ |x|) :
      (∃ y, HasDerivAt S y a ∧ |y| * M ≤ C) ∧
      (∃ y, HasDerivAt J y a ∧ |y| * 1 ≤ C) := by
    have hax := ha.trans hx
    have hav := hv a (hax.trans hdδ.le)
    have hga : M ≤ gap a r (v a) := by
      rw [hav.2.1]
      have hq' : (1/2:ℝ) ≤ if k then 1 else a / q.2.1 := by
        split
        · norm_num
        rw [le_div_iff₀ ht0]
        unfold t at ha
        linarith [(abs_le.mp ha).1,hx,hd4,ht.1]
      exact le_trans (show M ≤ 1/2 * g by unfold M g; linarith [hg'])
        (mul_le_mul_of_nonneg_right hq' hg.1.le)
    have hev : ∀ᶠ z in 𝓝 a, gap z r (v z) = (if k then 1 else z/t) * g := by
      have hh : ContinuousAt (fun z : ℝ ↦ |z - t|) a := by fun_prop
      filter_upwards [hh.eventually (gt_mem_nhds (hax.trans_lt hdδ))] with z hz
      exact (hv z hz.le).2.1
    obtain ⟨A,B,hA,hB,hgA,hB'⟩ :=
      (hU _ hav.1).2 a (hax.trans hde) v g rfl hav.2.2.1 hev
    refine ⟨⟨A,hA,?_⟩,⟨B,hB,by rwa [mul_one]⟩⟩
    rw [abs_mul,abs_of_pos (hM.trans_le hga),mul_comm] at hgA
    exact (mul_le_mul_of_nonneg_left hga (abs_nonneg A)).trans hgA
  have hend := hv (t+x) (by
    rw [show q.2.1 = t from rfl, add_sub_cancel_left]
    exact hx.trans hdδ.le)
  refine ⟨v (t+x),⟨hend.1.1,hend.1.2.trans he.2⟩,hend.2.1,?_,?_⟩
  · have ha : 0 < t+x := by unfold t; linarith [ht.1, (abs_le.mp hx).1]
    have h := mvt (F := J) (C := C) (t := t) (x := x) one_pos (fun a ha ↦ (hseg a ha).2)
    unfold J at h
    rw [mul_one,hvt] at h
    exact (ref_diff k ht ha hg hM hMg hu' hend.2.1).trans h
  have h := log_bound (F := fun z ↦ logAt q p (pivotStep k t b (z - t)))
    (S := S) (x := x) hM hC (fun a ha ↦ (hv a ((ha.trans hx).trans hdδ.le)).2.2.2)
    (fun a ha ↦ (hseg a ha).1) hbase
  simpa [pivotNet,pivotFactor,t,r,M,G] using h

end Asymptotics.FKMLMixed.PivotLeft
