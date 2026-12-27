module

public import UnivariateML.Family.Shape2GenGamma
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A profile-score bracket for the joint Prentice fit

## Deviations

The shape is held nonzero. The result is for nonconstant positive samples.
We use the likelihood tangent at the optimal location for each trial scale
and continuity of the score, avoiding a derivative of the profile.
-/

@[expose] public section
namespace UnivariateML.GenGammaProfile
open Set Real Filter GenGammaTwoPoint Shape2GenGamma
open scoped Topology

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {Q s : ℝ}

def score (x : Fin n → ℝ) (Q s : ℝ) :=
  ∑ i, ((Q/s)*(n*log (x i) - ∑ j, log (x j)) - n*Q^2) * exp ((Q/s)*log (x i))

private theorem tangent (hQ : Q ≠ 0) (hs : 0 < s) {u : ℝ} (hu : 0 < u) (b m y : ℝ) :
    let d := exp (Q/s*m)
    d * Q^2 * (logDensity b u Q y - logDensity m s Q y) ≤
      d * Q^2 * (s/u-1) +
        (d-exp (Q/s*y))*((s/u-1)*(Q/s)*y+(Q/s*m-Q/u*b)) := by
  let d := exp (Q/s*m)
  let v := Q/s*(y-m)
  let w := Q/u*(y-b)
  have hl : log (|Q|/u) - log (|Q|/s) ≤ s/u-1 := by
    rw [Real.log_div (abs_pos.mpr hQ).ne' hu.ne',Real.log_div (abs_pos.mpr hQ).ne' hs.ne',
      sub_sub_sub_cancel_left,← Real.log_div hs.ne' hu.ne']
    exact Real.log_le_sub_one_of_pos (div_pos hs hu)
  have he : exp v * (w-v+1) ≤ exp w := by
    have h := mul_le_mul_of_nonneg_left (add_one_le_exp (w-v)) (exp_pos v).le
    rwa [← exp_add,add_sub_cancel] at h
  have diff : w-v = (s/u-1)*(Q/s)*y+(Q/s*m-Q/u*b) := by
    unfold w v
    field_simp
    ring
  have eq : d * exp v = exp (Q/s*y) := by
    unfold d v
    rw [← exp_add,← mul_add,add_sub_cancel]
  change d * Q^2 * _ ≤ d * Q^2 * _ + (d - _) * _
  rw [← eq,← diff]
  simp only [logDensity,hQ,ite_false]
  have h₁ := mul_le_mul_of_nonneg_left hl (show 0 ≤ d * Q^2 by unfold d; positivity)
  have h₂ := mul_le_mul_of_nonneg_left he (show 0 ≤ d by exact (exp_pos _).le)
  unfold v w at *
  linear_combination (norm := (field_simp; ring_nf; exact le_rfl)) h₁ + h₂

private theorem total (y w : Fin n → ℝ) (d t c a q : ℝ) (h : d * n = ∑ i, w i) :
    (∑ i, (d*q*a + (d-w i)*(a*t*y i+c))) =
      -(a / n) * ∑ i, (t*(n*y i - ∑ j, y j) - n*q)*w i := by
  by_cases hn : (n : ℝ) = 0
  · have h0 : n = 0 := by exact_mod_cast hn
    subst n
    simp
  have aux (i : Fin n) :
      d*q*a + (d-w i)*(a*t*y i+c) =
      d*q*a + d*c + d*a*t*y i - c*w i - a*t*(y i*w i) := by ring
  have aux' (i : Fin n) :
      (t*(n*y i - ∑ j, y j) - n*q)*w i =
      t*n*(y i*w i) - (t*(∑ j, y j) + n*q)*w i := by ring
  simp only [aux,aux',Finset.sum_sub_distrib,Finset.sum_add_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul, ← Finset.mul_sum,← h]
  field_simp
  ring

private theorem strict_signs {f : ℝ → ℝ} {u : ℝ} (hf : ContinuousOn f (Ioi 0))
    (hu : 0 < u) (h : ∀ s > 0, (s / u - 1) * f s ≤ 0) (s : ℝ) (hs : 0 < s) :
    (0 < f s → s < u) ∧ (f s < 0 → u < s) := by
  have ct := hf.continuousAt (Ioi_mem_nhds hs)
  constructor
  · intro hp
    have ev : ∀ᶠ r in 𝓝[>] s, 0 < f r :=
      (ct.eventually (Ioi_mem_nhds hp)).filter_mono nhdsWithin_le_nhds
    obtain ⟨r,hr,hr'⟩ := (ev.and self_mem_nhdsWithin).exists
    have gt : s < r := hr'
    exact lt_of_not_ge fun bad ↦ (h r (hs.trans gt)).not_gt
      (mul_pos (sub_pos.mpr ((one_lt_div hu).mpr (bad.trans_lt gt))) hr)
  · intro hp
    have ev : ∀ᶠ r in 𝓝[<] s, f r < 0 :=
      (ct.eventually (Iio_mem_nhds hp)).filter_mono nhdsWithin_le_nhds
    have pos : ∀ᶠ r in 𝓝[<] s, 0 < r :=
      (eventually_gt_nhds hs).filter_mono nhdsWithin_le_nhds
    obtain ⟨r,hr,hr₀,hr'⟩ := (ev.and (pos.and self_mem_nhdsWithin)).exists
    have lt : r < s := hr'
    exact lt_of_not_ge fun bad ↦ (h r hr₀).not_gt
      (mul_pos_of_neg_of_neg (sub_neg.mpr ((div_lt_one hu).mpr (lt.trans_le bad))) hr)

private theorem raw_le (hn : 0 < n) {b m u : ℝ}
    (le : sampleLogLik x (m, s, Q) ≤ sampleLogLik x (b, u, Q)) :
    0 ≤ ∑ i, exp (Q/s*m)*Q^2*
      (logDensity b u Q (log (x i)) - logDensity m s Q (log (x i))) := by
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  rw [← Finset.mul_sum,Finset.sum_sub_distrib]
  apply mul_nonneg (by positivity)
  apply sub_nonneg.mpr
  exact (sub_le_sub_iff_right (∑ i, log (x i))).mp (by
    rw [← Finset.sum_sub_distrib,← Finset.sum_sub_distrib]
    exact (div_le_div_iff_of_pos_right hN).mp le)

private theorem sum_bound (hQ : Q ≠ 0) {u : ℝ} (hu : 0 < u) (hs : 0 < s)
    (b m : ℝ) (eq : exp (Q / s * m) * n = ∑ i, exp (Q / s * log (x i))) :
    (∑ i, exp (Q/s*m)*Q^2*
      (logDensity b u Q (log (x i)) - logDensity m s Q (log (x i)))) ≤
      -((s/u-1)/n) * score x Q s := by
  refine le_trans ?_ (total (fun i ↦ log (x i)) (fun i ↦ exp (Q/s * log (x i)))
    _ (Q/s) (Q/s*m-Q/u*b) (s/u-1) (Q^2) eq).le
  exact Finset.sum_le_sum fun i _ ↦ tangent hQ hs hu b m (log (x i))

private theorem compare_at (f : ℝ → ℝ → ℝ) {p : ℝ × ℝ}
    (best : IsMaxOn (fun s ↦ f s.1 s.2) Normal.domain p)
    (m : ℝ) {s : ℝ} (hs : 0 < s) : f m s ≤ f p.1 p.2 :=
  best (show (m,s) ∈ Normal.domain from ⟨mem_univ _,hs⟩)

private theorem support (hn : 0 < n) (hx : ∀ i, 0 < x i) (hQ : Q ≠ 0)
    {p : ℝ × ℝ} (hp' : 0 < p.2)
    (best : IsMaxOn (fun s ↦ sampleLogLik x (s.1, s.2, Q)) Normal.domain p)
    (s : ℝ) (hs : 0 < s) : (s/p.2-1)*score x Q s ≤ 0 := by
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨m,_,_,eq⟩ := held_Q_sigma_location_profile hn hx hs Q
  have le : sampleLogLik x (m,s,Q) ≤ sampleLogLik x (p.1,p.2,Q) :=
    compare_at (fun a b ↦ sampleLogLik x (a,b,Q)) best m hs
  have h := (raw_le hn le).trans (sum_bound hQ hp' hs p.1 m eq)
  rw [neg_mul,neg_nonneg,div_mul_eq_mul_div] at h
  simpa only [zero_mul] using (div_le_iff₀ hN).mp h

private theorem ct_score (x : Fin n → ℝ) (Q : ℝ) : ContinuousOn (score x Q) (Ioi 0) := by
  intro s hs
  have hs' : s ≠ 0 := (show 0 < s from hs).ne'
  apply ContinuousAt.continuousWithinAt
  unfold score
  fun_prop (disch := assumption)

theorem profile (hn : 0 < n) (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (hQ : Q ≠ 0) :
    ∃ p : ℝ × ℝ, p ∈ Normal.domain ∧
      IsMaxOn (fun s ↦ sampleLogLik x (s.1, s.2, Q)) Normal.domain p ∧
      (∀ q ∈ Normal.domain,
        IsMaxOn (fun s ↦ sampleLogLik x (s.1, s.2, Q)) Normal.domain q → q = p) ∧
      exp (Q/p.2*p.1)*n = ∑ i, exp (Q/p.2*log (x i)) ∧
      ∀ s > 0, (0 < score x Q s → s < p.2) ∧ (score x Q s < 0 → p.2 < s) := by
  obtain ⟨p,⟨hp,best⟩,hu⟩ := fixed_nonzero_shape_mle hn hx hne hQ
  have hp' : 0 < p.2 := hp.2
  refine ⟨p,hp,best,fun q hq h ↦ hu q ⟨hq,h⟩,?_,?_⟩
  · obtain ⟨m,_,uniq,eq⟩ := held_Q_sigma_location_profile hn hx hp' Q
    have h : p.1 = m := uniq p.1 (fun u _ ↦
      compare_at (fun a b ↦ sampleLogLik x (a,b,Q)) best u hp')
    rwa [h]
  exact strict_signs (ct_score x Q) hp' (support hn hx hQ hp' best)

end
end UnivariateML.GenGammaProfile
