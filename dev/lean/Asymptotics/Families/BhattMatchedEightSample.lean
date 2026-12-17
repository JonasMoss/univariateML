module

public import Asymptotics.Families.BhattMatchedEight
public import Asymptotics.Families.EMGNormalSampleDefs
public import Asymptotics.Families.EMGNormalMoments
public import Asymptotics.Families.NormalFaceComparison
import all Asymptotics.Families.Supp3BhattVarianceChart
import all Asymptotics.Families.BhattHeldNormalWidth

set_option linter.style.header false

/-! # Bhattacharjee versus normal at a common total mean and scale

The normalized log likelihood gain has a factor equal to the fourth
power of the Gaussian-relative half-width. The remainder after extracting
this factor controls even trials arbitrarily close to the normal fit.

## Deviations

Coordinates use standardized observations. The estimate is deterministic
on explicit moment events and the nuisance box. It applies also with the
mean held at zero. No localization or existence of a maximizer is assumed.
-/

@[expose] public section
namespace Asymptotics.BhattMatchedEight
open Supp3BhattVarianceChart
open Bhatt (fitLog)
open EMGNormalSample (avg avg_add avg_sub avg_mul avg_div avg_const bound box transformed)

variable {n : ℕ} {m s t r M : ℝ}

noncomputable def empirical (x : Fin n → ℝ) := avg fun i ↦ score (x i)

noncomputable def gain (x : Fin n → ℝ) (m s t : ℝ) :=
  avg fun i ↦ fitLog (x i) (s*width t,m,s*scale t) - fitLog (x i) (0,m,s)

private theorem gain_eq (x : Fin n → ℝ) (hs : 0 < s) (ht : 0 ≤ t) :
    gain x m s t = avg fun i ↦
      fitLog ((x i-m)/s) (width t,0,scale t) - fitLog ((x i-m)/s) (0,0,1) := by
  unfold gain
  apply congrArg avg
  funext i
  have hsc := scale_pos t
  have hw : 0 ≤ width t := mul_nonneg ht hsc.le
  rw [BhattHeldNormalWidth.standardize_log (mul_pos hs hsc) (mul_nonneg hs.le hw),
    BhattHeldNormalWidth.standardize_log hs (le_refl 0),
    BhattHeldNormalWidth.standardize_log hsc hw, Real.log_mul hs.ne' hsc.ne',
    mul_div_mul_left _ _ hs.ne', div_mul_eq_div_div, sub_zero, zero_div]
  change _ - _ - (_ - _) = _ - _ - BhattHeldNormalWidth.ℓ _ 0
  ring

private theorem quartic_bound (x : Fin n → ℝ)
    (h1 : |avg x| ≤ r) (h2 : |avg (fun i ↦ x i ^ 2) - 1| ≤ r)
    (h3 : |avg (fun i ↦ x i ^ 3)| ≤ r)
    (h4 : |avg (fun i ↦ x i ^ 4) - 3| ≤ r)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) :
    |avg (fun i ↦ score ((x i-m)/s)) - empirical x| ≤
      (|m|+|s-1|)*r + 4*(|m|+|s-1|)^2*M := by
  let z i := (x i - m) / s
  let L i := (m * (x i ^ 3 - 3*x i) + (s-1)*(x i ^ 4 - 3*x i ^ 2)) / (45*s)
  let Q i := ((6 - (z i)^2 - 2*z i*x i - 3*x i^2)/180) * (z i - x i)^2
  have hs' : 1/2 ≤ s := by linarith [(abs_le.mp hs).1]
  have hs0 : 0 < s := by linarith
  have hr := (abs_nonneg _).trans h1
  have hL : |avg L| ≤ (|m|+|s-1|)*r := by
    have eq : avg L = (m * (avg (fun i ↦ x i ^ 3) - 3*avg x) +
        (s-1) * (avg (fun i ↦ x i ^ 4) - 3*avg (fun i ↦ x i ^ 2))) / (45*s) := by
      unfold L
      simp only [avg_div, avg_mul, avg_add, avg_sub]
    rw [eq, abs_div, abs_of_pos (by positivity : 0 < 45*s)]
    apply (div_le_iff₀ (by positivity : 0 < 45*s)).mpr
    apply (abs_add_le ..).trans
    rw [abs_mul m, abs_mul (s-1)]
    have h31 : |avg (fun i ↦ x i ^ 3) - 3*avg x| ≤ 4*r := by
      apply abs_le.mpr
      constructor <;> linarith only [abs_le.mp h1,abs_le.mp h3]
    have h42 : |avg (fun i ↦ x i ^ 4) - 3*avg (fun i ↦ x i ^ 2)| ≤ 4*r := by
      apply abs_le.mpr
      constructor <;> linarith only [abs_le.mp h2,abs_le.mp h4]
    nlinarith only [mul_le_mul_of_nonneg_left h31 (abs_nonneg m),
      mul_le_mul_of_nonneg_left h42 (abs_nonneg (s-1)),
      show 0 ≤ (|m|+|s-1|)*r by positivity,
      mul_le_mul_of_nonneg_left hs' (show 0 ≤ (|m|+|s-1|)*r by positivity)]
  have hQ : |avg Q| ≤ 4*(|m|+|s-1|)^2*M := by
    apply bound x _ (by positivity) hM
    intro i
    obtain ⟨hz, hh⟩ := box hm hs (x i)
    have hB : 1 ≤ 1+|x i| := by simp
    have hx : |x i| ≤ 1+|x i| := by linarith
    have hlin : |(6 - (z i)^2 - 2*z i*x i - 3*x i^2)/180| ≤ (1+|x i|)^2 := by
      have hz2 := pow_le_pow_left₀ (abs_nonneg _) hz 2
      have hx2 := pow_le_pow_left₀ (abs_nonneg _) hx 2
      have hzx : |z i*x i| ≤ 2*(1+|x i|)*(1+|x i|) := by
        rw [abs_mul]
        exact mul_le_mul hz hx (abs_nonneg _) (by positivity)
      rw [sq_abs] at hz2 hx2
      change (z i)^2 ≤ _ at hz2
      apply abs_le.mpr
      constructor <;> linarith only [hz2,hx2,abs_le.mp hzx,sq_nonneg (z i),sq_nonneg (x i),
        one_le_pow₀ (n:=2) hB]
    unfold Q
    rw [abs_mul, abs_pow]
    apply (mul_le_mul hlin (pow_le_pow_left₀ (abs_nonneg _) hh 2) (by positivity)
      (by positivity)).trans
    rw [show (1+|x i|)^2*(2*(|m|+|s-1|)*(1+|x i|))^2 =
        4*(|m|+|s-1|)^2*(1+|x i|)^4 by ring]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hB (by decide)) (by positivity)
  have eq : (fun i ↦ score ((x i-m)/s) - score (x i)) = fun i ↦ L i + Q i := by
    funext i
    unfold L Q z score
    field_simp
    ring
  unfold empirical
  rw [← avg_sub, eq, avg_add]
  exact (abs_add_le ..).trans (add_le_add hL hQ)

private theorem avg_neg (x : Fin n → ℝ) :
    avg (fun i ↦ -x i) = -avg x := by simp [avg, neg_div]

private theorem higher (hn : 0 < n) (x : Fin n → ℝ)
    (hr : 0 ≤ r) (hM₀ : 0 ≤ M)
    (h2 : |avg (fun i ↦ x i ^ 2) - 1| ≤ r)
    (h4 : |avg (fun i ↦ x i ^ 4) - 3| ≤ r)
    (h6 : |avg (fun i ↦ x i ^ 6) - 15| ≤ r)
    (h8 : |avg (fun i ↦ x i ^ 8) - 105| ≤ r)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) :
    |avg (fun i ↦ sixth ((x i-m)/s))| ≤ 2048*(|m|+|s-1|)*M+r ∧
    |avg (fun i ↦ eighth ((x i-m)/s)) + 1/2700| ≤ 2048*(|m|+|s-1|)*M+r := by
  have a2 := abs_le.mp (transformed x hM hm hs 2 (by decide) 1 h2)
  have a4 := abs_le.mp (transformed x hM hm hs 4 (by decide) 3 h4)
  have a6 := abs_le.mp (transformed x hM hm hs 6 (by decide) 15 h6)
  have a8 := abs_le.mp (transformed x hM hm hs 8 (by decide) 105 h8)
  have hb : 0 ≤ 2048*(|m|+|s-1|)*M+r := by positivity
  constructor
  · unfold sixth
    simp only [avg_div, avg_add, avg_sub, avg_mul, avg_const hn]
    apply abs_le.mpr
    constructor <;> linarith only [a2,a4,a6,hb]
  · unfold eighth
    simp only [avg_neg, avg_div, avg_add, avg_sub, avg_mul, avg_const hn]
    apply abs_le.mpr
    constructor <;> linarith only [a2,a4,a6,a8,hb]

private theorem uniform_error (x : Fin n → ℝ)
    (hM : avg (fun i ↦ (1 + |x i|) ^ 13) ≤ M)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) (ht : t ∈ Set.Icc (0 : ℝ) 1) :
    |gain x m s t - avg (fun i ↦ series ((x i-m)/s) t)| ≤
      2000000000000000*t^9*M := by
  have hs0 : 0<s := by linarith [(abs_le.mp hs).1]
  have ht0 := ht.1
  rw [gain_eq x hs0 ht0, ← avg_sub]
  apply bound x _ (by positivity) hM
  intro i
  have ha : 1+|(x i-m)/s| ≤ 3*(1+|x i|) := by
    linarith only [(box hm hs (x i)).1, abs_nonneg (x i)]
  have hb : 1 ≤ 1 + |x i| := by simp
  refine (pointwise ht _).trans ?_
  refine (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (by positivity) ha 9) (by norm_num)) (pow_nonneg ht0 9)).trans ?_
  rw [mul_pow]
  linarith only [mul_le_mul_of_nonneg_right
    (pow_le_pow_right₀ hb (by decide : 9 ≤ 13)) (pow_nonneg ht0 9),
    show 0 ≤ (1+|x i|)^9*t^9 by positivity]

private theorem combine {A B D E G d : ℝ}
    (hr : 0 ≤ r) (hd : 0 ≤ d) (hM : 0 ≤ M) (ht : t ∈ Set.Icc (0 : ℝ) 1)
    (hA : |A - E| ≤ d * r + 4 * d ^ 2 * M)
    (hB : |B| ≤ 2048 * d * M + r)
    (hD : |D + 1 / 2700| ≤ 2048 * d * M + r)
    (hG : |G - (t ^ 4 * A + t ^ 6 * B + t ^ 8 * D)| ≤ 2000000000000000 * t ^ 9 * M) :
    |G - t ^ 4 * (E - t ^ 4 / 2700)| ≤
      (2000000000000000 * M + 2) * t ^ 4 * ((r + d) ^ 2 + t * (r + d + t ^ 4)) := by
  have ht0 := ht.1
  have ha : |t^4*(A-E)| ≤ t^4*(d*r+4*d^2*M) := by
    rw [abs_mul,abs_of_nonneg (pow_nonneg ht0 4)]
    exact mul_le_mul_of_nonneg_left hA (by positivity)
  have hb : |t^6*B| ≤ t^5*(2048*d*M+r) := by
    rw [abs_mul,abs_of_nonneg (pow_nonneg ht0 6)]
    exact mul_le_mul (pow_le_pow_of_le_one ht0 ht.2 (by decide)) hB (abs_nonneg _)
      (by positivity)
  have hD' : |t^8*(D+1/2700)| ≤ t^5*(2048*d*M+r) := by
    rw [abs_mul,abs_of_nonneg (pow_nonneg ht0 8)]
    exact mul_le_mul (pow_le_pow_of_le_one ht0 ht.2 (by decide)) hD (abs_nonneg _)
      (by positivity)
  rw [show G-t^4*(E-t^4/2700) = G-(t^4*A+t^6*B+t^8*D)+t^4*(A-E)+t^6*B+t^8*(D+1/2700)
    by ring]
  refine (abs_add_le _ _).trans (le_trans (add_le_add
    ((abs_add_le _ _).trans (add_le_add ((abs_add_le _ _).trans (add_le_add hG ha)) hb)) hD') ?_)
  rw [← sub_nonneg]
  ring_nf
  positivity

noncomputable def C := 2000000000000000*EMGNormalMoments.envelope 13+2

theorem C_pos : 0 < C := by
  unfold C
  have h := EMGNormalMoments.envelope_pos 13
  positivity

/-- The fourth-power coordinate factors out exactly, uniformly down to zero.
The relative error is quadratic in the moment and nuisance deviations up
to terms containing an extra width factor. -/
theorem expansion (hn : 0 < n) (x : Fin n → ℝ) (hc : EMGNormalMoments.Controls x 13 8 r)
    (hm : |m| ≤ 1) (hs : |s - 1| ≤ 1 / 2) (ht : t ∈ Set.Icc (0 : ℝ) 1) :
    |gain x m s t - t^4*(empirical x - t^4/2700)| ≤
      C*t^4*((r+|m|+|s-1|)^2 + t*(r+|m|+|s-1|+t^4)) := by
  obtain ⟨h1,h2,h3,h4,h6,h8,hM⟩ := hc.bhatt
  have hr := (abs_nonneg _).trans h1
  have hM₀ := (EMGNormalMoments.envelope_pos 13).le
  have hA := quartic_bound x h1 h2 h3 h4 hM hm hs
  obtain ⟨hB,hD⟩ := higher hn x hr hM₀ h2 h4 h6 h8 hM hm hs
  have hG := uniform_error x hM hm hs ht
  simp only [series, avg_add, avg_mul] at hG
  rw [add_assoc r |m|]
  exact combine hr (by positivity) hM₀ ht hA hB hD hG

/-- Input to the common one-sided decision theorem, with either mean mask. -/
theorem comparison {a δ : ℝ} (x : Fin n → ℝ) (ha : a = NormalFaceFit.first x ∨ a = 0)
    (hn : 0 < n) (hc : EMGNormalMoments.Controls x 13 8 r)
    (hr : 2 * r ≤ δ) (hd : δ ≤ 1 / 16) :
    NormalFaceFit.Comparison x a (gain x) 4 (1 / 2700) C r (empirical x) δ := by
  obtain ⟨h1,h2,_⟩ := hc.bhatt
  refine ⟨h1,h2,ha,hr,by linarith,C_pos,?_⟩
  intro m s t hm hs ht ht'
  have h := expansion hn x hc (m := m) (s := s) (by linarith) (by linarith)
    (t := t) ⟨ht.le,by linarith⟩
  rwa [show (1 : ℝ)/2700*t^4 = t^4/2700 by ring]

end Asymptotics.BhattMatchedEight
