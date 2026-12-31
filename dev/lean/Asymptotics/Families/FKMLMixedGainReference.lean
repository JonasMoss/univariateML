module

public import Asymptotics.Families.FKMLMixedGainCost
public import Asymptotics.Families.FKMLMixedGainPower
public import Asymptotics.Families.FKMLMixedGainFit
public import Asymptotics.Families.FKMLCriticalHeld
import Asymptotics.Families.FKMLSlowSlice
import Asymptotics.Families.FKMLMultiPath
import Asymptotics.Families.FKMLMultiSum
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Optimized physical gain at a common FKML reference shift

The upper bound compares a global fit with the reference translation.
The lower bound compares a feasible projected trial with that translation.
Only the trial must obey the parameter holds. When the fast endpoint is
fixed, the reference displacement is zero.

## Deviations
Any correct holds at fixed truth on a mixed edge. The reference must
satisfy the displayed clearance and stationarity conditions.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart} {R ε : ℝ} {f : Free}

omit [IsProbabilityMeasure P] in
private theorem real_gain (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    {n : ℕ} {w : Ω} (hp : ∀ i, s.obs i w ∈ Ioo (0 : ℝ) 1) (hv : Q n w ∈ domain) :
    sampleGain s q Q n w =
      logTotal (orient d q) (fun i ↦ (fromSide s d).obs i w) n (orient d (Q n w)) -
        logTotal (orient d q) (fun i ↦ (fromSide s d).obs i w) n (orient d q) := by
  rw [sampleGain, logTotal, logTotal, ← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [fromSide_obs s d hp, orient_density d q hv, orient_density d q hq]
  simp [logValue, hv, hq]

set_option maxHeartbeats 1400000 in
theorem reference_gain (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : MultiFit s hq d f Q) (hR : 0 < R) (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ,
      let z := orient d q
      let p := fun i ↦ (fromSide s d).obs i w
      let Z := central s d q n w
      let Y := optimizer ht hr f Z
      |(n : ℝ)^z.2.1 * b| ≤ R → ‖Z‖ ≤ R → ‖Y‖ ≤ R →
      (∀ i < n, (1 + (R+1))⁻¹ * gap z.2.1 z.2.2 (p i) ≤ gap z.2.1 z.2.2 (p i) + b) →
      (f.active = false → b = 0) →
      (f.active = true → ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = gap z.2.1 z.2.2 (p i) + b) ∧
        ∑ i ∈ Finset.range n, pivotRef false z.2.1 z.2.2 (u i) = 0) →
      |sampleGain s q Q n w -
        (logTotal z p n (multiChart false z b 0) - logTotal z p n z) + slowCost z Z Y| ≤ ε := by
  let z := orient d q
  let a := fromSide s d
  have hz := orient_domain d hq
  have ht' : z.2.1 ∈ Ico (1/2 : ℝ) 1 := ⟨ht.1.le, ht.2⟩
  have ht₀ : 0 < z.2.1 := by linarith [ht'.1]
  have hR' : 0 < R+1 := by positivity
  have hb : MultiBound false a z := by
    apply multi_bound_closed false a hz ht' hr (.inl rfl)
    exact fun j hj ↦ multi_left false hz ht' hr j hj (multi_path false hz ht' hr j hj)
  obtain ⟨c, hc, hbound⟩ := hb (R+1) hR'
  obtain ⟨e, he, A, hA, hcost⟩ := sandwich_cost ht hr f hc hR hε
  have he₀ := he.1
  obtain ⟨δ, hδ, K, hK, hcmp⟩ := hbound e he₀
  obtain ⟨ρ, hρ, hcharge⟩ := charge_dominates a ht hr hA
  let τ := min (1/4) (min δ ρ)
  have hτ : 0 < τ := by unfold τ; positivity
  have hN := (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).eventually
    (eventually_ge_atTop (16/e))
  have htop : 0 < (1-z.2.1)/2 := half_pos (sub_pos.mpr ht'.2)
  filter_upwards [multi_coordinates_in false s d f hq ht₀ hf, hf, hcmp, hcharge,
    trial_at false s d f hq ht' hr (by simp) hf (R+1), sample_interior s, sample_interior a,
    base_shift a hz ht' hr.2 hR] with w hconv hw hcw hsw htw hp hp' hbase
  filter_upwards [hw, hcw, hsw, htw, hbase, hconv.2.1.eventually (ge_mem_nhds hτ),
    hconv.2.2.eventually (ge_mem_nhds hτ), fast_rates ht hR' hK he₀ hτ,
    fast_rates ht hR one_pos (show 0 < 2*(e/4)^2 by positivity) htop,
    FKMLCritical.scaled_trial_closed (f := f) hz ht' hr hR he, hN, eventually_gt_atTop 0]
    with n hF hn hs htrial hbase' hm' hx' hrate hrate' htr hN hn₀ b
  dsimp only
  intro hb hZ hY hclear hzero href
  let v := orient d (Q n w)
  let m := shift z v
  let x := multiCoord false z v
  let N := √(n:ℝ)
  let Z := central s d q n w
  let Y := optimizer ht hr f Z
  let p := fun i ↦ a.obs i w
  have hnp : 0 < N := sqrt_pos.mpr (Nat.cast_pos.mpr hn₀)
  have hbR := hb.trans (show R ≤ R+1 by linarith)
  obtain ⟨hbτ, hyτ, hbk⟩ := hrate b hbR
  obtain ⟨hbtop, _, hsq⟩ := hrate' b hb
  have hbn : N*|b| ≤ e/4 := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow, sq_abs, show N^2 = (n:ℝ) from sq_sqrt (by positivity)]
    linarith only [hsq]
  simp only [τ, le_min_iff] at hm' hx' hbτ hyτ
  obtain ⟨y, hyD, hTY, hT, hy'⟩ := htr Y b (optimizer_spec ht hr f Z).1 hY hbτ.1
    (by linarith only [hbtop]) hbn hzero
  have hv : v ∈ domain ∩ multiHolds f z := ⟨orient_domain d hF.1.1, hF.1.2⟩
  obtain ⟨U, hU, hX⟩ := FKMLCritical.scaled_distance_closed hz ht' hnp
    (by rw [mul_comm]; exact (div_le_iff₀ he₀).mp hN) hbn hv hx'.1 hm'.1
  have hdata : MultiData false z p n m b x y := by
    refine htrial b hbR ?_ y hy' (by simp) hyD
    cases hact : f.active with
    | true =>
      obtain ⟨u, hu, hsum⟩ := href hact
      exact ⟨u, hu, by rw [hsum, mul_zero]⟩
    | false =>
      have h₁ : f.loc = false := by by_contra! h; simp [Free.active, h] at hact
      have h₂ : f.scale = false := by by_contra! h; simp [Free.active, h] at hact
      have h₃ : f.fast = false := by by_contra! h; simp [Free.active, h] at hact
      obtain ⟨hloc, hscale, hfast, _⟩ := multiHolds_iff.mp hv.2
      have hm₀ : m = 0 := by simp [m, shift, lower, hloc h₁, hscale h₂, hfast h₃]
      exact ⟨p, fun i _ ↦ ⟨hp' i, by simp [p, pivotGap, hzero hact, a]⟩,
        by unfold m v z at hm₀; simp [hm₀, pivotFactor, hzero hact]⟩
  obtain ⟨_, _, hdx, hdy, hd, hg, ⟨u, hu, hsum⟩, hmax⟩ := hdata
  have hpos (i : ℕ) (hi : i < n) : 0 < gap z.2.1 z.2.2 (p i) + b := by
    have h := (rpow_pos_of_pos (hp' i).1 z.2.1).trans_le
      (power_le_gap ht₀ hz.2.2 ⟨(hp' i).1.le, (hp' i).2⟩)
    exact (mul_pos (by positivity) h).trans_le (hclear i hi)
  obtain ⟨hdb, hd₀, _⟩ := hbase' b hb hpos
  have h₀ : ‖(0 : V)‖ ≤ δ := by simpa using hδ.le
  have upper := hn m b x 0 hm'.2.1 hbτ.2.1 hx'.2.1 h₀ hbR (by simpa using hR'.le)
    hclear (by simp) (by simp) hdx hdb hd hg u hu hsum
  have lower := hn b b 0 y hbτ.2.1 hbτ.2.1 h₀ (hy'.trans hyτ.2.1)
    hbR hT hclear (by simp) (by simp) hdb hdy hd₀ hpos u hu (by simp [pivotFactor])
  let W := ∑ i ∈ Finset.range n, charge z.2.1 z.2.2 (p i) m b
  have hW : A*(N*(m-b))^2 ≤ W := by
    rw [mul_pow, show N^2 = (n:ℝ) from sq_sqrt (by positivity), ← mul_assoc]
    exact hs m b hm'.2.2 hbτ.2.2
  have ha : 0 < v.2.1 := by
    have hh := (PiLp.norm_apply_le x 1).trans hx'.1
    change |v.2.1 - z.2.1| ≤ 1/4 at hh
    linarith only [(abs_le.mp hh).1, ht'.1]
  have hmove : multiChart false z m x = v :=
    multiChart_inverse false hz.1 ht₀ hv.1.1 ha
      (by linarith only [(abs_le.mp hm'.1).1]) (by simp)
  rw [real_gain s d hq hp hF.1.1, sub_sub_sub_cancel_right]
  change |logTotal z p n v - logTotal z p n (multiChart false z b 0) + slowCost z Z Y| ≤ ε
  rw [← hmove]
  apply hcost Z (N • x) U (N • y) W _ _ hZ hY hU hTY hX hW
  · simp [criterion, logAt, logTotal, multiChart, Z, central, N, p, z, a, W, norm_smul,
      mul_pow] at upper ⊢
    linarith only [upper, hbk, he₀]
  · simp [criterion, logAt, logTotal, multiChart, Z, central, N, p, z, a, charge, norm_smul,
      mul_pow] at lower hmax ⊢
    linarith only [lower, hmax, hbk, he₀]

end Asymptotics.FKMLMixed
