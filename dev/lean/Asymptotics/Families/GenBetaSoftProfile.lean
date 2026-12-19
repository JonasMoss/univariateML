module

public import Asymptotics.Families.GenBetaSuperunitShape
public import Asymptotics.Families.GenBetaConditionalAllFreeBounds
public import Asymptotics.Families.LeftGammaRace
import Asymptotics.Special.Digamma

set_option linter.style.header false

/-! # Comparing the generalized beta profile with the left gamma race

On the positive log-distance scale, profiling the soft endpoint of the
left gamma likelihood approximates optimizing over *all* upper shapes
of the generalized beta. The comparison uses pointwise inequalities,
so no differentiability of the profiled likelihood is required.

## Deviations

The lower shape is at most one. The observations must be far enough
above zero that every exponential penalty is at most one half.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GenBetaSoft
open GenBetaSuperunitShape (physicalLog physicalLog_eq)
open GenBetaConditionalAllFreeBounds (logGamma_ratio)
open GammaPowerLayer (kernel normalizer kernel_profile profileEndpoint layerSum)
open LeftGammaRace (profiled contact)
noncomputable section

variable {a p q y d : ℝ} {n : ℕ}

def error (p q : ℝ) := log (Gamma (q+p)) - log (Gamma q) - p * log q

theorem error_bounds (hp : 0 < p) (hp' : p ≤ 1) (hq : 0 < q) :
    -(p/q) ≤ error p q ∧ error p q ≤ 0 := by
  unfold error
  refine ⟨?_, sub_nonpos.mpr (logGamma_ratio hq hp hp')⟩
  rcases hp'.eq_or_lt with rfl | h
  · rw [Gamma_add_one hq.ne', log_mul hq.ne' (Gamma_pos_of_pos hq).ne']
    linarith [one_div_pos.mpr hq]
  have hl := logGamma_ratio (add_pos hq hp) (sub_pos.mpr h)
    (show 1 - p ≤ 1 by linarith)
  rw [show q + p + (1 - p) = q + 1 by ring, Gamma_add_one hq.ne',
    log_mul hq.ne' (Gamma_pos_of_pos hq).ne'] at hl
  have hu := log_le_sub_one_of_pos (div_pos (add_pos hq hp) hq)
  rw [log_div (add_pos hq hp).ne' hq.ne', add_div, div_self hq.ne'] at hu
  linarith [mul_le_mul_of_nonneg_left hu (sub_nonneg.mpr hp'),
    mul_nonneg hp.le (div_pos hp hq).le]

theorem log_gap {z : ℝ} (hz : 0 < z) (hzd : z ≤ d) (hd : d ≤ 1 / 2) :
    z ≤ -log (1-z) ∧ -log (1-z) ≤ (1 + 2*d)*z := by
  have h : 0 < 1-z := by linarith
  constructor
  · linarith [log_le_sub_one_of_pos h]
  have hu := log_le_sub_one_of_pos (inv_pos.mpr h)
  rw [log_inv] at hu
  apply hu.trans
  rw [sub_le_iff_le_add, inv_le_iff_one_le_mul₀ h]
  have ht : 0 ≤ d*(1-2*z) := mul_nonneg (hz.le.trans hzd) (by linarith)
  nlinarith [mul_nonneg hz.le ht, mul_le_mul_of_nonneg_left hzd hz.le]

def point (a p q y : ℝ) := physicalLog (WithLp.toLp 2 ![a,p,q]) y

def proxy (a p q y : ℝ) := kernel p a (-log q / a) (-y)

theorem proxy_eq (ha : 0 < a) (hq : 0 < q) (p y : ℝ) :
    proxy a p q y = log (p*a) - p*a*y + normalizer p + p*log q - q*exp (-(a*y)) := by
  unfold proxy kernel
  rw [show a * (-y - -log q / a) = log q + -(a*y) by field_simp; ring,
    exp_add, exp_log hq]
  field_simp
  ring

theorem point_difference (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) (hy : 0 < y) :
    point a p q y - proxy a p q y = error p q +
      (1-q) * (-log (1-exp (-(a*y)))) + q*exp (-(a*y)) := by
  rw [point, physicalLog_eq _ hy, proxy_eq ha hq]
  change (log a - UnivariateML.Beta.logBeta (p,q) - a*p*y +
    (q-1)*log (1-exp (-(a * y)))) - _ = _
  rw [Special.logBeta_eq hp hq, log_mul hp.ne' ha.ne', normalizer, error,
    add_comm 1 p, Gamma_add_one hp.ne', log_mul hp.ne' (Gamma_pos_of_pos hp).ne',
    add_comm p q]
  ring

theorem point_bounds (ha : 0 < a) (hp : 0 < p) (hp' : p ≤ 1)
    (hq : 0 < q) (hy : 0 < y) (he : exp (-(a * y)) ≤ d) (hd : d ≤ 1 / 2) :
    proxy a p q y - p/q - 2*d*q*exp (-(a*y)) ≤ point a p q y ∧
    point a p q y ≤ proxy a p q y + 2*exp (-(a*y)) := by
  obtain ⟨hl, hu⟩ := log_gap (exp_pos _) he hd
  obtain ⟨hr, hr'⟩ := error_bounds hp hp' hq
  have hz := exp_pos (-(a*y))
  have H := point_difference ha hp hq hy
  constructor
  · linarith [mul_le_mul_of_nonneg_left hu hq.le]
  · linarith [mul_le_mul_of_nonneg_left hl hq.le, mul_le_mul_of_nonneg_right hd hz.le]

def sample (x : Fin n → ℝ) (a p q : ℝ) := ∑ i, point a p q (x i)
def mass (x : Fin n → ℝ) (a : ℝ) := ∑ i, exp (-(a * x i))
def trial (x : Fin n → ℝ) (a p : ℝ) := n * p / mass x a

theorem mass_pos (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) : 0 < mass x a :=
  Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨⟨0,hn⟩, Finset.mem_univ _⟩

theorem mass_le {x : Fin n → ℝ} (he : ∀ i, exp (-(a * x i)) ≤ d) :
    mass x a ≤ n * d := by
  simpa [mass] using Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ he i)

theorem trial_pos (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) (hp : 0 < p) :
    0 < trial x a p := div_pos (by positivity) (mass_pos hn x a)

theorem trial_eq (x : Fin n → ℝ) (a p : ℝ) :
    -log (trial x a p) / a = profileEndpoint (fun i ↦ -x i) 0 a p := by
  have hs : layerSum (fun i ↦ -x i) 0 a = mass x a := by
    simp [mass, layerSum]
  rw [profileEndpoint, hs, zero_add, trial, ← log_inv, inv_div]

theorem sample_bounds (hn : 0 < n) {x : Fin n → ℝ}
    (ha : 0 < a) (hp : 0 < p) (hp' : p ≤ 1)
    (hx : ∀ i, 0 < x i) (he : ∀ i, exp (-(a * x i)) ≤ d) (hd : d ≤ 1 / 2) :
    (∑ i, proxy a p (trial x a p) (x i)) - 3*n*d ≤ sample x a p (trial x a p) ∧
    ∀ q > 0, sample x a p q ≤ (∑ i, proxy a p q (x i)) + 2*n*d := by
  have hm := mass_le he
  have hs := mass_pos hn x a
  have hd0 : 0 < d := (exp_pos _).trans_le (he ⟨0,hn⟩)
  constructor
  · have hu := trial_pos hn x a hp
    have h := Finset.sum_le_sum (s := Finset.univ)
      (fun i _ ↦ (point_bounds ha hp hp' hu (hx i) (he i) hd).1)
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum] at h
    apply le_trans _ h
    have h₁ : (n:ℝ)*(p / trial x a p) = mass x a := by
      unfold trial
      field_simp
    have h₂ : 2*d*trial x a p*(∑ i, exp (-(a*x i))) = 2*d*n*p := by
      change 2*d*(n*p / mass x a)*mass x a = _
      field_simp
    rw [h₁, h₂]
    linarith [mul_le_mul_of_nonneg_left hp' (show 0 ≤ 2*d*n by positivity)]
  intro q hq
  apply le_trans (Finset.sum_le_sum (s := Finset.univ)
    (fun i _ ↦ (point_bounds ha hp hp' hq (hx i) (he i) hd).2))
  rw [Finset.sum_add_distrib, ← Finset.mul_sum]
  unfold mass at hm
  linarith

variable {r : ℝ}

/-- The profiled proxy is exactly the criterion already used for the
joint exponential spacing and Gaussian bulk limit. -/
theorem proxy_profile (hn : 0 < n) (hr : 0 < r) (x : Fin n → ℝ)
    (ha : 0 < a) (hp : 0 < p) :
    (∑ i, proxy a p (trial x a p) (x i)) =
      profiled hn r x (p*a,n*r/a) := by
  let z := fun i ↦ -x i
  let v := profileEndpoint z (contact hn r x) a p
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hw : 0 < (n:ℝ)*r/a := by positivity
  have hv : (p*a,(n:ℝ)*r/a) ∈ LeftGammaRace.profileDomain :=
    ⟨mul_pos hp ha, hw.le⟩
  have hk : p*a/r*(n*r/a)/(n:ℝ) = p := by field_simp
  have hb : (n:ℝ)*r/(n*r/a) = a := by field_simp
  have hh : p*a/p = a := by field_simp
  rw [LeftGammaRace.profiled_finite hn hr x hv hw]
  simp only [LeftGammaRace.finiteParam, hk, hb, GenGammaFreePowerRate.fromKernel_logDensity hp
    (mul_pos hp ha), hh, proxy, trial_eq x a p]
  exact le_antisymm (kernel_profile hn z (contact hn r x) ha hp _)
    (kernel_profile hn z 0 ha hp v)

/-- The lower trial is explicit. The upper comparison holds for *all*
positive upper shapes, without localization in that coordinate. -/
theorem profile_bounds (hn : 0 < n) (hr : 0 < r) {x : Fin n → ℝ}
    (ha : 0 < a) (hp : 0 < p) (hp' : p ≤ 1)
    (hx : ∀ i, 0 < x i) (he : ∀ i, exp (-(a * x i)) ≤ d) (hd : d ≤ 1 / 2) :
    profiled hn r x (p*a,n*r/a) - 3*n*d ≤ sample x a p (trial x a p) ∧
    ∀ q > 0, sample x a p q ≤ profiled hn r x (p*a,n*r/a) + 2*n*d := by
  rw [← proxy_profile hn hr x ha hp]
  obtain ⟨hl,hu⟩ := sample_bounds hn ha hp hp' hx he hd
  refine ⟨hl, fun q hq ↦ (hu q hq).trans (add_le_add_left ?_ _)⟩
  simp only [proxy, trial_eq x a p]
  exact kernel_profile hn (fun i ↦ -x i) 0 ha hp _

end
end Asymptotics.GenBetaSoft
end
