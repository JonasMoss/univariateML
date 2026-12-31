module

public import UnivariateML.Family.BW1Faces
public import UnivariateML.Family.BW1Transfers
public import UnivariateML.Family.AE8GB2

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false

/-!
# Burr-type uniqueness and an exact replicated tie

The fits are Burr XII, inverse Burr, Pareto IV at held minimum, GB2 with one beta
shape held, and Feller–Pareto with the minimum and one beta shape held. Each has at
most one maximizer for almost every sample with at least four distinct levels.
A replicated sample has two separated global maximizers.

## Deviations

The tie is proved at minimum zero and unit held shape, at the least crossing of a
deformation in `(0, 1)`. Finiteness of the stationary components of the
Feller–Pareto fits is open.
-/

@[expose] public section

open Real Set MeasureTheory Filter
open UnivariateML.BW1Burr
open UnivariateML.BW1Transfers
open UnivariateML.ExpSumSeparation (gb2Kernel)

namespace UnivariateML.BW1Joined

noncomputable section

abbrev Params := ℝ × ℝ × ℝ

private def physical (p : Params) : Params := (p.1,p.2.1,exp (-p.2.2/p.2.1))
private def chart (p : Params) : Params := (p.1,p.2.1,-p.2.1*log p.2.2)

private theorem lowerUnit_domain (u : ℝ) (p : Params) :
    (physical p, sample u) ∈ AE3GB2.domain 0 lowerUnit ↔ p ∈ BurrFree.domain := by
  constructor
  · intro h
    exact ⟨h.1,h.2.1,mem_univ _⟩
  · intro h
    exact ⟨h.1,h.2.1,zero_lt_one,exp_pos _,fun _ ↦ exp_pos _⟩

private theorem chart_inverse {u : ℝ} {v : Params}
    (hv : (v,sample u) ∈ AE3GB2.domain 0 lowerUnit) : physical (chart v) = v := by
  rcases v with ⟨k,c,s⟩
  obtain ⟨_,hc,_,hs,_⟩ := hv
  change 0 < c at hc
  change 0 < s at hs
  simp only [physical, chart, Prod.mk.injEq, true_and]
  rw [show -(-c*log s)/c = log s by field_simp, exp_log hs]

private theorem logBeta_one_left {k : ℝ} (hk : 0 < k) :
    Beta.logBeta (1,k) = -log k := by
  unfold Beta.logBeta Beta.normalizer
  change log (Gamma 1 * Gamma k / Gamma (1+k)) = -log k
  rw [Gamma_one, one_mul, add_comm (1:ℝ), Gamma_add_one hk.ne',
    log_div (Gamma_pos_of_pos hk).ne' (mul_pos hk (Gamma_pos_of_pos hk)).ne',
    log_mul hk.ne' (Gamma_pos_of_pos hk).ne']
  ring

private theorem chart_likelihood (u : ℝ) {p : Params} (hp : p ∈ BurrFree.domain) :
    AE3GB2.likelihood 0 lowerUnit counts (physical p) (sample u) =
      (7*(replication : ℝ)+1) * objective u p - ∑ i, (counts i : ℝ) * logs u i := by
  rcases p with ⟨k,c,b⟩
  have hk : 0 < k := hp.1
  have hc : 0 < c := hp.2.1
  rw [objective_sum, ← Finset.sum_sub_distrib]
  unfold AE3GB2.likelihood
  apply Finset.sum_congr rfl
  intro i _
  rw [← mul_sub]
  congr 1
  simp only [lowerUnit,physical,sample,gb2Kernel,sub_zero,log_exp,logBeta_one_left hk, ← exp_add,
    BurrHeld.softplus]
  have he : -c * (-b/c) + c * logs u i = c * logs u i + b := by field_simp; ring
  rw [he]
  field_simp
  ring

private theorem physical_winner (u : ℝ) {p : Params} (hp : p ∈ BurrFree.domain)
    (hm : IsMaxOn (objective u) BurrFree.domain p) :
    UniqueAE.Winner (AE3GB2.domain 0 lowerUnit) (AE3GB2.likelihood 0 lowerUnit counts)
      (sample u) (physical p) := by
  refine ⟨(lowerUnit_domain u p).mpr hp, fun q hq ↦ ?_⟩
  have he := chart_inverse hq
  have hq' : chart q ∈ BurrFree.domain := (lowerUnit_domain u _).mp (he.symm ▸ hq)
  rw [← he, chart_likelihood u hq', chart_likelihood u hp]
  exact sub_le_sub_right (mul_le_mul_of_nonneg_left (hm hq') (by positivity)) _

/-- A fixed count stratum is indexed by its observed coordinates.
Coordinates with zero count are omitted before taking Lebesgue measure. -/
def UniqueOnCounts (m : ℝ) (param : Params → AE3GB2.Parameters) : Prop :=
  ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      ∀ p q, UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x p →
        UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x q → p = q

/-- The separated winners are evaluated on the reported least-crossing sample,
possibly reciprocated. The first coordinate is the free beta shape. -/
def ReplicatedTie (param : Params → AE3GB2.Parameters) (transform : ℝ → ℝ) : Prop :=
  ∃ u ∈ Ioo (0 : ℝ) 1, IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
    faceHeight u < leftHeight u ∧
    ∃ p q : Params, p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param counts)
        (fun i ↦ transform (sample u i)) p ∧
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param counts)
        (fun i ↦ transform (sample u i)) q

private theorem lower_tie : ReplicatedTie lowerUnit id := by
  obtain ⟨u,hu,hmin,p,hp,q,hq,hp',hq',hm₁,hm₂,hf⟩ := BW1Faces.replicated_crossing
  obtain ⟨_,hL⟩ := band_profile (a := cutoff) (d := separator)
    (by norm_num [cutoff,replication]) (by norm_num [cutoff,separator,replication])
  obtain ⟨w,hw,he,hm⟩ := hL u (Ioo_subset_Icc_self hu)
  have hpL : p ∈ band cutoff separator :=
    ⟨hp,hp'.1.le,hp'.2.le.trans (by norm_num [separator])⟩
  have hface : faceHeight u < leftHeight u := hf.trans_le ((hm hpL).trans_eq he)
  exact ⟨u,hu,hmin,hface,physical p,physical q,hp',hq',
    physical_winner u hp hm₁,physical_winner u hq hm₂⟩

private theorem upper_tie : ReplicatedTie upperUnit Inv.inv := by
  obtain ⟨u,hu,hmin,hface,p,q,hp',hq',hm₁,hm₂⟩ := lower_tie
  exact ⟨u,hu,hmin,hface,reciprocalScale p,reciprocalScale q,hp',hq',
    (reciprocal_winner counts (sample u) p).2 hm₁,
    (reciprocal_winner counts (sample u) q).2 hm₂⟩

/-- Burr XII is unique when attained almost everywhere on four-level count
strata, and the exact replicated sample has separated global winners. -/
theorem burr_all_free : UniqueOnCounts 0 lowerUnit ∧ ReplicatedTie lowerUnit id :=
  ⟨fun w hw ↦ AE3GB2.burr_all_free_ae_unique w hw,lower_tie⟩

/-- Inverse Burr is unique when attained almost everywhere on four-level
count strata and has global ties on the reciprocal replicated sample. -/
theorem invburr_all_free : UniqueOnCounts 0 upperUnit ∧ ReplicatedTie upperUnit Inv.inv :=
  ⟨fun w hw ↦ AE3GB2.invburr_all_free_ae_unique w hw,upper_tie⟩

/-- With its minimum held, Pareto IV is unique when attained almost
everywhere on four-level positive-excess strata. The tie uses minimum zero. -/
theorem pareto4_held_min (m : ℝ) : UniqueOnCounts m lowerUnit ∧ ReplicatedTie lowerUnit id :=
  ⟨fun w hw ↦ AE3GB2.pareto4_held_min_ae_unique m w hw,lower_tie⟩


private theorem push_upper_winner {n : ℕ} {m u : ℝ} {w : Fin n → ℕ}
    {x : Fin n → ℝ} {p : Params}
    (h : UniqueAE.Winner (AE3GB2.domain m (fun q : Params ↦ (u,q.2.1,q.1,q.2.2)))
      (AE3GB2.likelihood m (fun q : Params ↦ (u,q.2.1,q.1,q.2.2)) w) x p) :
    UniqueAE.Winner (AE3GB2.domain m (fun q : Params ↦ (u,q.1,q.2.1,q.2.2)))
      (AE3GB2.likelihood m (fun q : Params ↦ (u,q.1,q.2.1,q.2.2)) w) x (p.2.1,p.1,p.2.2) :=
  ⟨h.1,fun q hq ↦ h.2 (q.2.1,q.1,q.2.2) hq⟩

/-- GB2 with held upper shape has almost-everywhere uniqueness and a
reciprocal tie at unit upper shape. -/
theorem gb2_held_shape1 (u : ℝ) :
    UniqueOnCounts 0 (fun p ↦ (u,p.2.1,p.1,p.2.2)) ∧ ReplicatedTie upperUnit Inv.inv := by
  refine ⟨fun w hw ↦ ?_,upper_tie⟩
  filter_upwards [AE3GB2.gb2_held_shape1_ae_unique u w hw] with x h hx p q hp hq
  exact congrArg (fun z : Params ↦ (z.2.1,z.1,z.2.2))
    (h hx (p.2.1,p.1,p.2.2) (q.2.1,q.1,q.2.2) (push_upper_winner hp) (push_upper_winner hq))

/-- GB2 with held lower shape has almost-everywhere uniqueness and a
replicated tie at unit lower shape. -/
theorem gb2_held_shape3 (l : ℝ) :
    UniqueOnCounts 0 (fun p ↦ (p.1,p.2.1,l,p.2.2)) ∧ ReplicatedTie lowerUnit id :=
  ⟨fun w hw ↦ AE3GB2.gb2_held_shape3_ae_unique l w hw,lower_tie⟩

/-- Conditional uniqueness of the free power and scale on nonconstant
strict-support samples, with both beta shapes fixed. -/
def ConditionalUnique (m l u : ℝ) : Prop :=
  ∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l,u)
    ∃! p, p ∈ D ∧ IsMaxOn L D p

/-- Deviations: the stationary-component finiteness assertion is open.
The conditional power and scale fit, a.e. uniqueness and the exact
replicated tie at minimum zero and unit upper shape are included. -/
theorem fpareto_held_min_shape1 (m u : ℝ) (hu : 0 < u) :
    (∀ l > 0, ConditionalUnique m l u) ∧
    UniqueOnCounts m (fun p ↦ (u,p.2.1,p.1,p.2.2)) ∧ ReplicatedTie upperUnit Inv.inv := by
  refine ⟨fun l hl _ x hn hx hne ↦
    Endpoint2FellerParetoHeld.conditional_power_scale hn hx hl hu hne,?_,upper_tie⟩
  intro n w hw
  filter_upwards [AE3GB2.fpareto_held_min_shape1_ae_unique m u w hw] with x h hx p q hp hq
  exact congrArg (fun z : Params ↦ (z.2.1,z.1,z.2.2))
    (h hx (p.2.1,p.1,p.2.2) (q.2.1,q.1,q.2.2) (push_upper_winner hp) (push_upper_winner hq))

/-- Deviations: the stationary-component finiteness assertion is open.
The conditional power and scale fit, a.e. uniqueness and the exact
replicated tie at minimum zero and unit lower shape are included. -/
theorem fpareto_held_min_shape3 (m l : ℝ) (hl : 0 < l) :
    (∀ u > 0, ConditionalUnique m l u) ∧
    UniqueOnCounts m (fun p ↦ (p.1,p.2.1,l,p.2.2)) ∧ ReplicatedTie lowerUnit id :=
  ⟨fun u hu _ x hn hx hne ↦ Endpoint2FellerParetoHeld.conditional_power_scale hn hx hl hu hne,
    fun w hw ↦ AE3GB2.fpareto_held_min_shape3_ae_unique m l w hw,lower_tie⟩

end

end UnivariateML.BW1Joined

end
