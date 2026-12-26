module

public import Asymptotics.Families.FKMLUniform
import all Asymptotics.Families.FKMLUniform
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict comparison at a centered uniform fit

Orient the farther extreme to the left. A smaller scale touches the
opposite extreme and a single shape extends the left radius slightly
past the data. Bound the loss from the Jacobian by a log moment.

## Deviations
The deterministic comparison gives sufficient conditions for exclusion.
Location is held and the indicated shape must be free.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
open Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform

/-- False frees the left shape, true frees the right. -/
def tilt (b : Bool) (m r a : ℝ) : Chart :=
  ((m,r),if b then (1,a) else (a,1))

def orient (b : Bool) (m x : ℝ) := if b then m-x else x-m

variable {m x r a R S u v : ℝ}

theorem tilt_mem (b : Bool) (m : ℝ) (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 1) :
    tilt b m r a ∈ domain := by
  cases b <;> norm_num [tilt,domain] <;> exact ⟨hr,by linarith,ha'⟩

private theorem inverse (b : Bool) (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 1)
    (hl : -orient b m x < r / a) (hu : orient b m x ≤ r) :
    ∃ p ∈ Ioc (0:ℝ) 1, orient b m x + r/a = (r/a)*p^a + r*p ∧
      density x (tilt b m r a) = (r * (p ^ (a - 1) + 1))⁻¹ := by
  have hq := tilt_mem b m hr ha ha'
  by_cases h : ∃ p ∈ Ioo (0:ℝ) 1, physical (tilt b m r a) p = x
  · obtain ⟨p,hp,rfl⟩ := h
    rw [density_on hq hp]
    cases b
    · refine ⟨p,⟨hp.1,hp.2.le⟩,?_,?_⟩
      · simp [orient,physical,tilt,tail,ha.ne']; ring
      simp [weight,tilt]
    · refine ⟨1-p,⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩,?_,?_⟩
      · simp [orient,physical,tilt,tail,ha.ne']; ring
      simp [weight,tilt,add_comm]
  have he : orient b m x = r := by
    apply hu.eq_of_not_lt
    intro hlt
    apply h
    apply interior_witness hq <;> right <;> cases b <;>
      simp [tilt,orient] at hl hlt ⊢ <;> linarith
  have hc : contact (tilt b m r a) x := by
    cases b <;> simp only [contact,tilt,orient,Bool.false_eq_true,ite_false,ite_true] at he ⊢
    · exact Or.inr ⟨trivial,by linarith⟩
    exact Or.inl ⟨trivial,by linarith⟩
  refine ⟨1,⟨one_pos,le_rfl⟩,?_,?_⟩
  · rw [he,one_rpow]; ring
  rw [density,dite_eq_right h,ite_eq_left hc]
  simp only [tilt,one_rpow]; congr 1; ring

private theorem softplus {z : ℝ} (hz : 0 ≤ z) (hz' : z ≤ 1 / 10) :
    log ((exp z + 1) / 2) ≤ 3 / 5 * z := by
  have he := add_one_le_exp (-z)
  rw [exp_neg,← one_div,le_div_iff₀ (exp_pos z)] at he
  have h : exp z ≤ 6/5 := by nlinarith [exp_pos z]
  have hh := log_le_sub_one_of_pos (show 0 < (exp z + 1)/2 by positivity)
  nlinarith

private theorem loss (b : Bool) (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 1)
    (hl : -orient b m x < r / a) (hu : orient b m x ≤ r)
    (hv : 0 < v) (hv' : v * (r / a + r) ≤ orient b m x + r / a)
    (hz : (1 / a - 1) * (-log v) ≤ 1 / 10) :
    0 < density x (tilt b m r a) ∧
    -log (2 * r) - 3 / 5 * ((1 / a - 1) * (-log v)) ≤ log (density x (tilt b m r a)) := by
  obtain ⟨p,hp,he,hd⟩ := inverse b hr ha ha' hl hu
  have hpa : p ≤ p^a := by
    simpa using rpow_le_rpow_of_exponent_ge hp.1 hp.2 ha'
  have hvp : v ≤ p^a := by
    apply le_of_mul_le_mul_right _ (show 0 < r/a+r by positivity)
    nlinarith
  have hlog := log_le_log hv hvp
  rw [log_rpow hp.1] at hlog
  let z := log p * (a-1)
  have hz0 : 0 ≤ z := mul_nonneg_of_nonpos_of_nonpos
    (log_nonpos hp.1.le hp.2) (sub_nonpos.mpr ha')
  have hle : z ≤ (1/a-1)*(-log v) := by
    unfold z
    field_simp
    nlinarith [mul_nonneg (sub_nonneg.mpr ha') (sub_nonneg.mpr hlog)]
  rw [hd, rpow_def_of_pos hp.1]
  refine ⟨by positivity,?_⟩
  change _ ≤ log (r*(exp z + 1))⁻¹
  rw [log_inv, show r*(exp z + 1) = 2*r*((exp z+1)/2) by ring,
    log_mul (show 2*r ≠ 0 by positivity) (by positivity)]
  linarith [softplus hz0 (hle.trans hz)]

private theorem log_compare {D K : ℝ} (hu : 0 < u) (hu' : u ≤ 1)
    (hv : 0 < v) (hd : u - v ≤ D) (hK : D ≤ K * v)
    (hd' : 20 * D ≤ exp (-10 * K)) :
    -log v ≤ 11 / 10 * (-log u) + 1 / 10 := by
  have h := log_le_sub_one_of_pos (div_pos hu hv)
  rw [log_div hu.ne' hv.ne'] at h
  have hl := log_nonpos hu.le hu'
  rcases le_total u (exp (-10*K)) with he|he
  · have hc := log_le_log hu he
    rw [log_exp] at hc
    have h' : u/v ≤ K+1 := (div_le_iff₀ hv).mpr (by linarith)
    linarith
  have h' : u/v ≤ 1+1/10 := (div_le_iff₀ hv).mpr (by linarith)
  linarith

def depth (b : Bool) (m S x : ℝ) := -log ((S+orient b m x)/(2*S))

def trial (b : Bool) (m r R : ℝ) := tilt b m r (r/(R+(R-r)/10))

theorem trial_mem (b : Bool) (m : ℝ) (hr : 0 < r) (hR : r < R) :
    trial b m r R ∈ domain := by
  have := sub_pos.mpr hR
  have := hr.trans hR
  exact tilt_mem b m hr (by positivity) ((div_le_iff₀ (by positivity)).mpr (by linarith))

def smallGap (t : ℝ) := -(44:ℝ)*((t/40)*log (t/40))

private theorem trial_bound (b : Bool) {K t : ℝ}
    (hr : 0 < r) (hR : r < R) (hS : R ≤ S) (ht : t = (R - r) / r)
    (ht' : t ≤ 1 / 20) (hg : smallGap t ≤ 1 / 10)
    (hk : (S - r) / S ≤ K * (t / 40)) (hd : 20 * ((S - r) / S) ≤ exp (-10 * K))
    (hl : -orient b m x ≤ R) (hu : orient b m x ≤ r) (hx : -orient b m x < S) :
    0 < density x (trial b m r R) ∧
    -log (2 * r) - (3 / 5 * (11 / 10 * t)) * (11 / 10 * depth b m S x + 1 / 10) ≤
      log (density x (trial b m r R)) := by
  have h0 := hr.trans hR
  have h1 := h0.trans_le hS
  have h2 := sub_pos.mpr hR
  have ht0 : 0 < t := ht.symm ▸ div_pos h2 hr
  have htr : t*r = R-r := (eq_div_iff hr.ne').mp ht
  let L := R+(R-r)/10
  have hL : R < L := by dsimp [L]; linarith
  have hL0 := h0.trans hL
  let a := r/L
  have ha : 0 < a := div_pos hr hL0
  have ha' : a ≤ 1 := (div_le_iff₀ hL0).mpr (by linarith)
  have he : r/a = L := by unfold a; field_simp
  have he' : 1/a-1 = 11/10*t := by unfold a L; rw [ht]; field_simp; ring
  let u := (S+orient b m x)/(2*S)
  let D := (S-r)/S
  let v := max (t/40) (u-D)
  have hv := le_max_left (t/40) (u-D)
  have hv0 : 0 < v := lt_of_lt_of_le (by positivity) hv
  have hdu : u-v ≤ D := sub_le_comm.mp (le_max_right _ _)
  have hlog := log_compare (u := u) (v := v) (D := D) (K := K)
    (div_pos (by linarith) (by positivity)) ((div_le_iff₀ (by positivity)).mpr (by linarith))
    hv0 hdu (hk.trans (mul_le_mul_of_nonneg_left hv (by
      by_contra! hk'
      exact (mul_neg_of_neg_of_pos hk' (by positivity : 0 < t/40)).not_ge
        ((div_nonneg (by linarith) h1.le).trans hk)))) hd
  have hv' : v*(r/a+r) ≤ orient b m x + r/a := by
    rw [he,show v = max (t/40) (u-D) from rfl,max_mul_of_nonneg _ _ (by positivity)]
    apply max_le
    · unfold L
      nlinarith [mul_le_mul_of_nonneg_left hR.le ht0.le,
        mul_le_mul_of_nonneg_right (by nlinarith : R ≤ 2*r) ht0.le]
    by_cases h : 0 ≤ u-D
    · apply (mul_le_mul_of_nonneg_left (show L+r ≤ 2*S by unfold L; linarith) h).trans
      unfold u D
      field_simp
      nlinarith
    exact (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge h) (by positivity)).trans (by linarith)
  have hz : (1/a-1)*(-log v) ≤ 1/10 := by
    rw [he']
    apply le_trans _ hg
    unfold smallGap
    nlinarith [mul_le_mul_of_nonneg_left (log_le_log (by positivity) hv) ht0.le]
  obtain ⟨hp,hb⟩ := loss b hr ha ha' (by rw [he]; linarith) hu hv0 hv' hz
  rw [he'] at hb
  refine ⟨hp,le_trans ?_ hb⟩
  change -log (2*r) - (3/5*(11/10*t))*(11/10*(-log u)+1/10) ≤ _
  nlinarith [mul_le_mul_of_nonneg_left hlog ht0.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  (y : IIDSample P ν) {n : ℕ} {w : Ω}

/-- A strict improvement over the density ceiling for all scales at least R. -/
theorem trial_wins (b : Bool) {K t : ℝ} (hn : 0 < n)
    (hr : 0 < r) (hR : r < R) (hS : R ≤ S) (ht : t = (R - r) / r)
    (ht' : t ≤ 1 / 20) (hg : smallGap t ≤ 1 / 10)
    (hk : (S - r) / S ≤ K * (t / 40)) (hd : 20 * ((S - r) / S) ≤ exp (-10 * K))
    (hl : ∀ i : Fin n, -orient b m (y.obs i w) ≤ R)
    (hu : ∀ i : Fin n, orient b m (y.obs i w) ≤ r)
    (hx : ∀ i : Fin n, -orient b m (y.obs i w) < S)
    (hm : empiricalMean y (depth b m S) n w ≤ 11 / 10) :
    ((2 * R)⁻¹) ^ n < ∏ i : Fin n, density (y.obs i w) (trial b m r R) := by
  have hp (i : Fin n) := trial_bound b hr hR hS ht ht' hg hk hd (hl i) (hu i) (hx i)
  have h0 := hr.trans hR
  have ht0 : 0 < t := by rw [ht]; exact div_pos (sub_pos.mpr hR) hr
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hlog : 9/10*t ≤ log (2*R)-log (2*r) := by
    have h := log_le_sub_one_of_pos (show 0 < 2*r/(2*R) by positivity)
    rw [log_div (by positivity) (by positivity)] at h
    have hh : 2*r/(2*R) ≤ 1-9/10*t := by
      rw [div_le_iff₀ (by positivity)]
      have he := (eq_div_iff hr.ne').mp ht
      nlinarith [mul_le_mul_of_nonneg_right ht' (sub_pos.mpr hR).le]
    linarith
  rw [empiricalMean,smul_eq_mul,← div_eq_inv_mul,div_le_iff₀ hn',
    ← Fin.sum_univ_eq_sum_range] at hm
  apply (log_lt_log_iff (by positivity) (Finset.prod_pos fun i _ ↦ (hp i).1)).mp
  rw [log_pow,log_inv,log_prod (fun i _ ↦ (hp i).1.ne')]
  apply lt_of_lt_of_le _ (Finset.sum_le_sum fun i _ ↦ (hp i).2)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_add_distrib,← Finset.mul_sum]
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  nlinarith only [mul_le_mul_of_nonneg_left hm ht0.le,
    mul_le_mul_of_nonneg_left hlog hn'.le,mul_pos hn' ht0]

def radius (m : ℝ) (b : Bool) (n : ℕ) (w : Ω) :=
  if b then sampleMax y n w - m else m - sampleMin y n w

def mask (f : Bool → Bool) (b : Bool) : Option ℝ := if f b then none else some 1

def centered (m : ℝ) (f : Bool → Bool) :=
  domain ∩ holds (some m) none (mask f false) (mask f true)

private theorem allowed_one (f : Bool → Bool) (b : Bool) : 1 ∈ allowed (mask f b) := by
  unfold mask
  split <;> simp [allowed]

theorem radius_spec (b : Bool) (m : ℝ) (hn : 0 < n) (w : Ω) :
    (∀ i : Fin n, -orient b m (y.obs i w) ≤ radius y m b n w) ∧
    ∃ i : Fin n, -orient b m (y.obs i w) = radius y m b n w := by
  let x := fun i : Fin n ↦ y.obs i w
  cases b
  · obtain ⟨h,i,hi⟩ := UnivariateML.Endpoint.min_spec hn x
    simp only [radius,orient,sampleMin_eq_fin y hn,Bool.false_eq_true,ite_false,neg_sub]
    exact ⟨fun j ↦ sub_le_sub_left (h j) _,i,congrArg (m-·) hi⟩
  obtain ⟨h,i,hi⟩ := UnivariateML.Endpoint.max_spec hn x
  simp only [radius,orient,sampleMax_eq_fin y hn,ite_true,neg_sub]
  exact ⟨fun j ↦ sub_le_sub_right (h j) _,i,congrArg (·-m) hi⟩

theorem centered_decision (b : Bool) (f : Bool → Bool) {q : Chart}
    (hn : 2 ≤ n) (hw : Function.Injective (fun i ↦ y.obs i w))
    (hR : R = radius y m b n w) (hr : r = radius y m (!b) n w)
    (hr0 : 0 < r) (hrr : r < R)
    (hwin : f b → ((2 * R)⁻¹) ^ n < (∏ i : Fin n, density (y.obs i w) (trial b m r R)))
    (hq : q ∈ centered m f) (hm : IsMaxOn (extendedTotal y logE n w) (centered m f) q) :
    q.2 = (1,1) ↔ f b = false := by
  have hn' : 0 < n := by omega
  have h0 := hr0.trans hrr
  have hL : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [hL,max_log_iff (show centered m f ⊆ domain from inter_subset_left) hq] at hm
  have hmax : ∀ z ∈ centered m f, prodL y n w z ≤ prodL y n w q := isMaxOn_iff.mp hm
  have ht : param m R ∈ centered m f :=
    ⟨mem m h0,⟨rfl,trivial⟩,allowed_one f false,allowed_one f true⟩
  have hp : 0 < prodL y n w (param m R) := by
    apply (cover y hn' h0).mpr
    cases b <;> simp [radius] at hR hr <;> constructor <;> linarith
  have hb := hmax _ ht
  have hpos := hp.trans_le hb
  rw [prod_eq y h0 hp] at hb
  have hcenter : q.1.1 = m := hq.2.1.1
  have hs := hq.1.1
  have hbound (h : (if b then q.2.2 else q.2.1) = 1) : R ≤ q.1.2 := by
    obtain ⟨i,hi⟩ := (radius_spec y b m hn' w).2
    have hi' := (product_pos_iff (fun j : Fin n ↦ y.obs j w) hq.1).mp hpos i
    rw [← hR] at hi
    cases b
    · simp [orient] at hi
      change q.2.1 = 1 at h
      have hh := hi'.1
      norm_num [side,h,hcenter] at hh
      rcases hh with g|g <;> linarith
    · simp [orient] at hi
      change q.2.2 = 1 at h
      have hh := hi'.2
      norm_num [side,h,hcenter] at hh
      rcases hh with g|g <;> linarith
  have hcap (h : R ≤ q.1.2) : ((2*q.1.2)⁻¹)^n ≤ ((2*R)⁻¹)^n :=
    pow_le_pow_left₀ (by positivity) (inv_anti₀ (by positivity) (by linarith)) _
  constructor
  · intro he
    by_contra! h
    have hf : f b = true := by simpa using h
    have ht' : trial b m r R ∈ centered m f := by
      refine ⟨trial_mem b m hr0 hrr,⟨rfl,trivial⟩,?_⟩
      cases b
      · exact ⟨by simp [mask,hf,allowed],allowed_one f true⟩
      exact ⟨allowed_one f false,by simp [mask,hf,allowed]⟩
    exact (hwin hf).not_ge ((hmax _ ht').trans ((peak_product y hq.1).trans
      (hcap (hbound (by simp [he])))))
  intro hf
  apply shape_eq y hq.1 hn hw
  refine (hcap (hbound ?_)).trans hb
  cases b
  · simpa [mask,hf,allowed] using hq.2.2.1
  simpa [mask,hf,allowed] using hq.2.2.2

end Asymptotics.FKMLGlobal.Uniform
