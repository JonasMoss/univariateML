module

public import Asymptotics.Families.TukeyAliasContrast
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two uniform bounds on the inward Tukey profile

## Deviations

The constants are deterministic. Only the sample gaps, edge moment,
shape expansion and the size of the quadratic optimizer are used.
The lower comparison allows a different trial for each tolerance.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {w X : ℕ → ℝ} {F : Prop} {μ b c h K a δ z m r s : ℝ}

def inflate (K a : ℝ) := 4 * (1 + 16*K/a)

def allowance (K a : ℝ) := 2*a*(2*K^2+K+4)

structure ProfileData (F : Prop) (w : ℕ → ℝ) (n : ℕ) (c h K a δ z : ℝ) : Prop where
  obs : ∀ i, |w i| < 1
  hull : Hull F w n c h
  pos : 0 < (n:ℝ)
  big : 1 ≤ K
  tol : 0 < a
  low : a ≤ 1 / 2
  localPos : 0 < δ
  localCap : δ ≤ 1 / 2
  gaps : 1 - K/n ≤ h
  size : K/n ≤ δ
  trial : peak z ≤ K
  rate : K/√(n:ℝ) ≤ δ
  moment : mass w n ≤ (n:ℝ) * K
  absorb : ∀ y ∈ Icc 0 (3*δ), small K (inflate K a) a y
  shape : ∀ s ∈ Icc (1 - δ) 1, |raw w n s - quadratic z (localShape n s)| ≤ a*(localShape n s)^2

theorem ProfileData.radius (H : ProfileData F w n c h K a δ z) : 1 / 2 ≤ h ∧ h ≤ 1 := by
  have ht := H.hull.least 0 1 (fun _ ↦ rfl) (fun i _ ↦ by simpa using (H.obs i).le)
  exact ⟨by linarith [H.gaps, H.size, H.localCap], by linarith [abs_nonneg (0-c)]⟩

theorem ProfileData.upper (H : ProfileData F w n c h K a δ z) (hs : s ∈ Ico (1 - δ) 1)
    (hm : ¬ F → m = 0) (hi : ∀ i < n, |w i - m| < r) (hr : r ≤ 1 + δ) :
    let v := localShape n s
    2*(part w n m r s - cost n h r) ≤ 2*(z+allowance K a)*v - (information-allowance K a)*v^2 := by
  intro v
  have he : encloses w n m r := fun i hi' ↦ (hi i hi').le
  have ht : 0 ≤ r-h := by linarith [H.hull.least m r hm he, abs_nonneg (m-c)]
  have hh := H.radius.1
  have hn := H.pos
  have hk : 0 < K := by linarith [H.big]
  have ha := H.tol
  have hb : 4 ≤ inflate K a := by
    unfold inflate
    linarith [show 0 < 16*K/a by positivity]
  have hy : 0 ≤ r-h+K/n := by positivity
  have hs' : s ∈ strip := ⟨by linarith [hs.1, H.localCap], hs.2.le⟩
  have hc := H.absorb (r-h+K/n) ⟨hy, by linarith [H.gaps, H.size]⟩
  have hd (i) (_ : i < n) := H.hull.motion (H.obs i).le
    (fun j ↦ (H.obs j).le) H.gaps hm he (by linarith)
  have hsp := (upper_error hs' hs.2 H.obs hi hd).trans
    (spatial_cost hn H.big ha (by linarith : 0 ≤ inflate K a) hs' ht H.moment
      (by positivity) (mul_le_mul_of_nonneg_right hb hy) hc)
  have hw := (cost_bounds hn hh (by linarith : h ≤ r) (by linarith [H.localCap])).1
  have hz := (abs_le.mp (H.shape s ⟨hs.1, hs.2.le⟩)).2
  have hv : 0 ≤ v := mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr hs.2.le)
  have hE : 4*a ≤ allowance K a := by
    unfold allowance
    nlinarith [mul_nonneg ha.le (sq_nonneg K), mul_pos ha hk]
  unfold quadratic at hz
  change part w n m r s - raw w n s ≤ a*(v+v^2+n*(r-h)) at hsp
  change raw w n s - (v*z-information*v^2/2) ≤ a*v^2 at hz
  linarith only [hsp, hw, hz, mul_le_mul_of_nonneg_right H.low (mul_nonneg hn.le ht),
    mul_le_mul_of_nonneg_right hE (sq_nonneg v), mul_le_mul_of_nonneg_right hE hv,
    mul_nonneg ha.le hv]

theorem optimizer (z : ℝ) : 0 ≤ peak z ∧ 2*quadratic z (peak z) = height z := by
  have hp := info_pos
  constructor
  · exact div_nonneg (le_max_right _ _) hp.le
  unfold peak quadratic height
  rcases le_total z 0 with h|h
  · simp [max_eq_right h]
  rw [max_eq_left h]
  field_simp
  ring

private theorem inflated_motion {N : ℝ} (hn : 0 < N) (hk : 1 ≤ K)
    (ha : 0 < a) (ha' : a ≤ 1 / 2) :
    let D := 4*(a/N+K/N)
    D*(1+D/(a/N/2)) ≤ inflate K a * (a/N+K/N) := by
  intro D
  have he : D/(a/N/2) = 8*(a+K)/a := by unfold D; field_simp; ring
  have hu : 8*(a+K)/a ≤ 16*K/a := (div_le_div_of_nonneg_right (by linarith) ha.le)
  have hp : 0 < K := by linarith
  rw [he]
  unfold inflate D
  rw [mul_right_comm 4]
  gcongr

/-- A trial at the quadratic peak, with clearance a/n on both sides. -/
theorem ProfileData.lower (H : ProfileData F w n c h K a δ z) :
    ∃ s ∈ strip, height z - allowance K a ≤
      2*(part w n c (h+a/n) s - cost n h (h+a/n)) := by
  have hn := H.pos
  have ha := H.tol
  have hk : 0 < K := by linarith [H.big]
  have ha' : a/n ≤ δ :=
    (div_le_div_of_nonneg_right (by linarith [H.low, H.big] : a ≤ K) hn.le).trans H.size
  have he : 0 < a/n := by positivity
  let v := peak z
  let s := 1-v/√(n:ℝ)
  have hv : 0 ≤ v := (optimizer z).1
  have hs : s ∈ Icc (1 - δ) 1 :=
    ⟨sub_le_sub_left ((div_le_div_of_nonneg_right H.trial (sqrt_nonneg _)).trans H.rate) _,
      sub_le_self _ (by positivity)⟩
  have hs' : s ∈ strip := ⟨by linarith [hs.1, H.localCap], hs.2⟩
  refine ⟨s, hs', ?_⟩
  have hv' : localShape n s = v := by
    rw [localShape, show 1-s = v/√(n:ℝ) by unfold s; ring, mul_div_cancel₀ _ (by positivity)]
  have hi (i) (h' : i < n) : |w i - c| < h+a/n := by linarith [H.hull.cover i h']
  have hh := H.radius.1
  have hr : h+a/n ≤ 2 := by linarith [H.radius.2, H.localCap]
  have hd (i) (_ : i < n) :
      |moved c (h+a/n) (w i) - (1+w i)| ≤ 4*(a/n+K/n) := by
    simpa only [add_sub_cancel_left] using H.hull.motion (r := h+a/n) (H.obs i).le
      (fun j ↦ (H.obs j).le) H.gaps H.hull.center (fun j hj ↦ (hi j hj).le) (by linarith)
  have hc := H.absorb (a/n+K/n) ⟨by positivity, by linarith [H.size, H.localPos]⟩
  have hsp := (lower_error hs' H.obs hi hd (half_pos he)
    (fun i h' ↦ moved_margin (H.hull.cover i h') he hr)).trans
    (spatial_cost hn H.big ha (by unfold inflate; positivity : 0 ≤ inflate K a)
      hs' he.le H.moment (by positivity) (inflated_motion hn H.big ha H.low) hc)
  have hw := (cost_bounds hn hh (by linarith : h ≤ h+a/n) hr).2
  have hz := (abs_le.mp (H.shape s hs)).1
  have heq : (n:ℝ)*(a/n) = a := mul_div_cancel₀ _ hn.ne'
  rw [hv', heq] at hsp
  rw [hv'] at hz
  rw [add_sub_cancel_left, mul_assoc, heq] at hw
  have hvk : v ≤ K := H.trial
  have hp : 2*quadratic z v = height z := (optimizer z).2
  unfold allowance
  linarith only [hp, hz, hw, hsp, mul_le_mul_of_nonneg_left hvk ha.le,
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hv hvk 2) ha.le,
    mul_le_mul_of_nonneg_left H.low ha.le, ha]

end Asymptotics.TukeyLambdaRegular.Alias
end
end
