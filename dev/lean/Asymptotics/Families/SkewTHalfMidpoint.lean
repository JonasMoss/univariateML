module

public import Asymptotics.Families.SkewTHalfSegment
public import Asymptotics.Families.SkewTHalfCone
public import Asymptotics.Families.SkewTHalfGradient
public import Asymptotics.Basic.MidpointRegret

set_option linter.style.header false

/-! # Projected nuisance coordinates from hard likelihood regret

A smooth skew-t fit need not solve the hard score equations. Moving
halfway toward the quadratic projection gives a feasible competitor.
All along this segment the directional score retains at least half
the curvature of the limiting quadratic. This controls the estimation
error by the regret even when the projection is on the boundary.

## Deviations

This comparison uses an accurate local gradient and a bounded projected
score. The probabilistic estimates are separate. It does not turn small
distance from a boundary into equality.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SkewTHalfMidpoint
open Face.StudentT HalfTMin SkewTHalfCone SkewTHalfMoments

local notation "U" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)

private theorem direction (i j k l z w a b p q g h u δ : ℝ)
    (hv : 0 ≤ (z - (i * a + j * b)) * (a - p) + (w - (k * a + l * b)) * (b - q))
    (hg : g * (a - p) + h * (b - q) ≤ 2 * δ) :
    (1 - u) * ((i * (a - p) + j * (b - q)) * (a - p) + (k * (a - p) + l * (b - q)) * (b - q)) +
      (g - z + (i * (p + u * (a - p)) + j * (q + u * (b - q)))) * (a - p) +
      (h - w + (k * (p + u * (a - p)) + l * (q + u * (b - q)))) * (b - q) ≤ 2 * δ := by
  linarith only [hv,hg]

noncomputable def scale (L t : ℝ) (p : U) : ℝ × ℝ := (L * p 1, L * (p 2 - t))

noncomputable def trial (L t m : ℝ) (z : E) : U :=
  WithLp.toLp 2 ![m,(proj t z).1 / L,t + (proj t z).2 / L]

variable {t L B r : ℝ}

theorem scale_trial (hL : 0 < L) (t m : ℝ) (z : E) :
    scale L t (trial L t m z) = proj t z := by
  change (L * ((proj t z).1 / L),L * (t + (proj t z).2 / L - t)) = _
  rw [add_sub_cancel_left, mul_div_cancel₀ _ hL.ne', mul_div_cancel₀ _ hL.ne']

theorem trial_domain (ht : t ∈ Icc (0 : ℝ) 1) (_hB : 0 < B) :
    ∀ᶠ n : ℕ in atTop, ∀ (m : ℝ) (z : E), ‖proj t z‖ ≤ B →
      trial (sqrt n) t m z ∈ domain := by
  obtain ⟨d,hd,h0,h1⟩ : ∃ d > (0 : ℝ), (t ≠ 0 → d ≤ t) ∧ (t ≠ 1 → d ≤ 1 - t) := by
    rcases ht.1.eq_or_lt with h | h
    · exact ⟨1,one_pos,fun hn ↦ (hn h.symm).elim,by simp [← h]⟩
    rcases ht.2.eq_or_lt with h' | h'
    · exact ⟨1,one_pos,fun _ ↦ h'.ge,fun hn ↦ (hn h').elim⟩
    exact ⟨min t (1 - t),lt_min h (sub_pos.mpr h'),fun _ ↦ min_le_left _ _,
      fun _ ↦ min_le_right _ _⟩
  have hh := (tendsto_const_nhds (x := B)).div_atTop
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hh.eventually (gt_mem_nhds hd)] with n hn
  intro m z hz
  have ha := (max_le_iff.mp (show max ‖(proj t z).1‖ ‖(proj t z).2‖ ≤ B by
    rwa [← Prod.norm_def])).2
  rw [Real.norm_eq_abs] at ha
  have hle : |(proj t z).2 / sqrt n| ≤ d := by
    rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact (div_le_div_of_nonneg_right ha (sqrt_nonneg _)).trans (le_of_lt hn)
  change 0 ≤ t + (proj t z).2 / sqrt n ∧ t + (proj t z).2 / sqrt n ≤ 1
  constructor
  · by_cases he : t = 0
    · exact add_nonneg ht.1 (div_nonneg ((cone_mem ht z).1 he) (sqrt_nonneg _))
    linarith [(abs_le.mp hle).1, h0 he]
  · by_cases he : t = 1
    · exact (add_le_of_nonpos_right
        (div_nonpos_of_nonpos_of_nonneg ((cone_mem ht z).2 he) (sqrt_nonneg _))).trans ht.2
    linarith [(abs_le.mp hle).2,h1 he]

private theorem line_scale (p a : U) (u L t : ℝ) :
    scale L t (p + u • (a - p)) =
    (L * p 1 + u * (L * a 1 - L * p 1), L * (p 2 - t) + u * (L * (a 2 - t) - L * (p 2 - t))) := by
  simp only [scale, PiLp.add_apply, PiLp.sub_apply, PiLp.smul_apply, smul_eq_mul]
  congr 1 <;> ring

private theorem line_bound {g h δ : ℝ} {p a : U} (hL : 0 < L) (t : ℝ)
    (hg : 1 / 2 * (g * (a 1 - p 1) + h * (a 2 - p 2)) ≤ δ) :
    g / L * ((scale L t a).1 - (scale L t p).1) +
    h / L * ((scale L t a).2 - (scale L t p).2) ≤ 2 * δ := by
  simp only [scale]
  field_simp
  linarith only [hg]

open SkewTHalfGradient (θ)

theorem trial_bounds (hL : 0 < L) {m : ℝ} {z : E}
    (hm : L * |m| ≤ B) (hz : ‖proj t z‖ ≤ B) :
    let a := trial L t m z
    ∀ i, L * |a i - θ t i| ≤ B := by
  intro a i
  rw [Prod.norm_def, max_le_iff, norm_eq_abs, norm_eq_abs] at hz
  rw [← scale_trial hL t m z] at hz
  simp only [scale,abs_mul,abs_of_pos hL] at hz
  fin_cases i
  · change L * |m - 0| ≤ B
    rwa [sub_zero]
  · change L * |a 1 - 0| ≤ B
    rw [sub_zero]
    exact hz.1
  · exact hz.2

theorem local_segment {p a : U} (hp : ‖p - θ t‖ ≤ r)
    (hL : 0 < L) (ha : ∀ i, L * |a i - θ t i| ≤ B) (hr : 3 * B ≤ L * r)
    {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) : ‖p + u • (a - p) - θ t‖ ≤ r := by
  have hv := MidpointRegret.bound (p := a) (a := a) (θ := θ t)
    (left_mem_Icc.mpr zero_le_one) hL.le rfl (ha 0) (ha 1) (ha 2)
  have h : ‖a - θ t‖ ≤ r := by
    simp only [zero_smul, add_zero, sub_self, mul_zero, abs_zero] at hv
    exact le_of_mul_le_mul_left (hv.trans hr) hL
  rw [show p + u • (a - p) - θ t = (1 - u) • (p - θ t) + u • (a - θ t) by
    simp only [sub_smul, one_smul, smul_sub]; abel]
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul, norm_smul, norm_eq_abs, norm_eq_abs, abs_of_nonneg hu.1,
    abs_of_nonneg (sub_nonneg.mpr hu.2)]
  linarith only [mul_le_mul_of_nonneg_left hp (sub_nonneg.mpr hu.2),
    mul_le_mul_of_nonneg_left h hu.1]

def accurate (t δ r : ℝ) (n : ℕ) (x : ℕ → ℝ) (m : ℝ) (z : E) : Prop :=
  ∀ w : U, w ∈ domain → ‖w - θ t‖ ≤ r → w 0 = m → ∀ i : Fin 2,
    |gradSum n x w i.succ / sqrt n - z i +
      (info 1 t i 0 * (scale (sqrt n) t w).1 + info 1 t i 1 * (scale (sqrt n) t w).2)| ≤
      δ * (1 + sqrt n * ‖w - θ t‖)

theorem control (ht : t ∈ Icc (0 : ℝ) 1) (hB : 0 < B) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ {r : ℝ} {n : ℕ} {x : ℕ → ℝ} {z : E} {p : U},
    0 < n → 3 * B ≤ sqrt n * r → sqrt n * |p 0| ≤ B → ‖proj t z‖ ≤ B →
    p ∈ domain → ‖p - θ t‖ ≤ r → trial (sqrt n) t (p 0) z ∈ domain →
    accurate t δ r n x (p 0) z →
    (∀ w : U, w ∈ domain → w 0 = p 0 → objective n x w - objective n x p ≤ δ) →
    ‖scale (sqrt n) t p - proj t z‖ ≤ ε := by
  obtain ⟨c,hc,hcurv⟩ := curvature ht
  obtain ⟨δ,hd,hab⟩ := MidpointRegret.absorb hε hc (show 0 < 1 + 3 * B by positivity)
  refine ⟨δ,hd,?_⟩
  intro r n x z p hn hr hm hz hp hpr ha hg hreg
  let L := sqrt n
  have hL : 0 < L := by unfold L; positivity
  let a := trial L t (p 0) z
  have he : a 0 = p 0 := rfl
  have hmid := hreg _ (SkewTHalfSegment.mem_domain hp ha
    (show (1 / 2 : ℝ) ∈ Icc (0 : ℝ) 1 by norm_num)) (by
      simp only [PiLp.add_apply, PiLp.smul_apply, PiLp.sub_apply, smul_eq_mul]
      change p 0 + 1 / 2 * (a 0 - p 0) = _
      rw [he, sub_self, mul_zero, add_zero])
  obtain ⟨u,hu,heq⟩ := SkewTHalfSegment.segment n x hp ha he
  rw [heq] at hmid
  let w := p + u • (a - p)
  have hs : scale L t a = proj t z := scale_trial hL _ _ _
  have hv := variational ht z (scale L t p).1 (scale L t p).2
    (fun h ↦ mul_nonneg hL.le (sub_nonneg.mpr (h.symm ▸ hp.1)))
    (fun h ↦ mul_nonpos_of_nonneg_of_nonpos hL.le (sub_nonpos.mpr (h.symm ▸ hp.2)))
  dsimp only at hv
  rw [← hs] at hv
  have hdir := direction _ _ _ _ _ _ _ _ _ _ _ _ u _ hv (line_bound hL t hmid)
  have hu' : u ∈ Icc (0 : ℝ) 1 := ⟨hu.1,hu.2.trans (by norm_num)⟩
  have hat := trial_bounds hL hm hz
  have hloc := local_segment hpr hL hat hr hu'
  have hrow := hg w (SkewTHalfSegment.mem_domain hp ha hu') hloc (by
    simp only [w, PiLp.add_apply, PiLp.smul_apply, PiLp.sub_apply, he, sub_self,
      smul_zero, add_zero])
  have hnrm := MidpointRegret.bound hu' hL.le he.symm (hat 0) (hat 1) (hat 2)
  have herr (i : Fin 2) := (hrow i).trans
    (mul_le_mul_of_nonneg_left (add_le_add_right hnrm 1) hd.le)
  have hl : scale L t w =
      ((scale L t p).1 + u * ((scale L t a).1 - (scale L t p).1),
       (scale L t p).2 + u * ((scale L t a).2 - (scale L t p).2)) := line_scale p a u L t
  have hxy : L * (a 1 - p 1) = (scale L t a).1 - (scale L t p).1 := mul_sub _ _ _
  have hyy : L * (a 2 - p 2) = (scale L t a).2 - (scale L t p).2 := by simp [scale]; ring
  simp only [← show L = sqrt n from rfl, hl, hxy, hyy, ← add_assoc (1 : ℝ)] at herr
  have h := hab _ _ _ _ _ _ hu (hcurv _ _) (herr 0) (herr 1) hdir
  rw [← hs, norm_sub_rev, Prod.norm_def, max_le_iff, norm_eq_abs, norm_eq_abs]
  exact h

end Asymptotics.SkewTHalfMidpoint
