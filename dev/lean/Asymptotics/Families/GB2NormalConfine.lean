module

public import Asymptotics.Families.GB2NormalGlobal
public import Asymptotics.Families.GB2NormalEscapes
public import Asymptotics.Families.GB2NormalIdentification
public import Asymptotics.Families.LogConcaveSeparation

set_option linter.style.header false

/-! # Global fitting at the GB2 lognormal corner

Separate every chart complement using the negative slope equation.
The other closure laws have at most one kink in their log densities,
so one of two consecutive second differences must vanish. Both are
strictly negative at truth. The same uniform log-concave comparison
therefore excludes these laws even at inclusive support contacts.

## Deviations

The observation is the standardized log excess over a fixed minimum
(zero for GB2). The trial coordinates are scaled by the square root
of the sample size. The closed family consists of the chart and the
explicit Pareto limits. There is no assertion of finite-sample uniqueness.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic LogConcaveFit
noncomputable section
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1
local notation "f₀" => logDensity 0 1 0 0

local instance : NullSingletonClass (gaussianReal 0 1) := by
  rw [zero_law]
  infer_instance

def trial (p : Chart) := logDensity p.1 (exp p.2.1) p.2.2.1 p.2.2.2

private theorem truth_continuous : Continuous f₀ :=
  (valid 0 0 one_pos (le_refl 0)).1

private theorem trial_density {p : Chart} (hp : 0 ≤ p.2.2.2) :
    Density univ (trial p) := by
  obtain ⟨hc,hq,hi,hn⟩ := valid p.1 p.2.2.1 (exp_pos p.2.1) hp
  exact ⟨MeasurableSet.univ,hc.measurable,hq,hi.integrableOn,by simpa [trial] using hn⟩

/-- Uniform separation in unscaled mode, log scale, signed shape and height. -/
theorem away_gap (s : IIDSample P N) {ρ : ℝ} (hρ : 0 < ρ) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ p : Chart, 0 ≤ p.2.2.2 → ρ ≤ ‖p‖ →
      empiricalMean s (trial p) i.1 i.2 < empiricalMean s f₀ i.1 i.2 - η := by
  let A := {p : Chart // 0 ≤ p.2.2.2 ∧ ρ ≤ ‖p‖}
  have hsep (p : ℕ → A) (hl : ∀ y, Tendsto (fun n ↦ trial (p n).val y) atTop (𝓝 (f₀ y))) :
      False := by
    have ht := identified (p := fun n ↦ (p n).val) (fun n ↦ (p n).property.1) hl
    have hz : ρ ≤ ‖(0 : Chart)‖ :=
      ge_of_tendsto ht.norm (Eventually.of_forall fun n ↦ (p n).property.2)
    exact hρ.not_ge (by simpa using hz)
  obtain ⟨η,hη,H⟩ := uniform_gap s truth_continuous truth_integrable zero_law truth_windows
    (D := fun _ : A ↦ univ) (g := fun p ↦ trial p.val)
    (fun p ↦ trial_density p.property.1) hsep
  exact ⟨η,hη,H.mono fun _ hi p hh hr ↦ hi ⟨p,hh,hr⟩ (fun _ ↦ mem_univ _)⟩

private theorem no_escape_limit {g : ℕ → ℝ → ℝ} {D : ℕ → Set ℝ}
    (he : ∀ n, Escape (D n) (g n))
    (hl : ∀ y, Tendsto (fun n ↦ g n y) atTop (𝓝 (f₀ y))) : False := by
  have ht := (((hl (-2)).add (hl 0)).sub ((hl (-1)).const_mul 2)).mul
    (((hl 0).add (hl 2)).sub ((hl 1).const_mul 2))
  have hz : Tendsto (fun n ↦ (g n (-2) + g n 0 - 2 * g n (-1)) *
      (g n 0 + g n 2 - 2 * g n 1)) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards with n
    rcases escape_kink (he n) with h|h <;> simp [h]
  have h := tendsto_nhds_unique ht hz
  norm_num [logDensity, standardLog] at h
  rcases h with h|h <;> linarith

/-- Uniform penalty for all feasible one-sided and double Pareto trials. -/
theorem escape_gap (s : IIDSample P N) :
    ∃ η > (0:ℝ), ∀ᶠ i in highProbability P, ∀ D g, Escape D g →
      (∀ j : Fin i.1, s.obs j i.2 ∈ D) →
      empiricalMean s g i.1 i.2 < empiricalMean s f₀ i.1 i.2 - η := by
  let A := {p : Set ℝ × (ℝ → ℝ) // Escape p.1 p.2}
  have hvalid (p : A) : Density p.val.1 p.val.2 := by
    obtain ⟨hd,hm,hc,hi,hn⟩ := escape_valid p.property
    exact ⟨hd,hm,hc,hi,hn⟩
  obtain ⟨η,hη,H⟩ := uniform_gap s truth_continuous truth_integrable zero_law truth_windows
    (D := fun p : A ↦ p.val.1) (g := fun p ↦ p.val.2) hvalid
    (fun p ↦ no_escape_limit (D := fun n ↦ (p n).val.1) (fun n ↦ (p n).property))
  exact ⟨η,hη,H.mono fun _ hi D g he ↦ hi ⟨(D,g),he⟩⟩

omit [IsProbabilityMeasure P] in
theorem mean_gain (s : IIDSample P N) (n : ℕ) (w : Ω) (p : Chart) :
    empiricalMean s (trial ((√(n:ℝ))⁻¹ • p)) n w - empiricalMean s f₀ n w =
      (n:ℝ)⁻¹ * (criterion logDensity s n w p / 2) := by
  obtain ⟨u,v,x,h⟩ := p
  simp only [empiricalMean, trial, criterion, Prod.smul_fst, Prod.smul_snd,
    smul_eq_mul, Finset.sum_sub_distrib, div_eq_inv_mul]
  ring

theorem confinement (s : IIDSample P N) : Confined s := by
  intro ρ hρ
  obtain ⟨η,hη,H⟩ := away_gap s hρ
  filter_upwards [H, highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn
  intro p hp hwin
  let r := √(i.1:ℝ)
  have hr : 0 < r := by unfold r; positivity
  have hh : 0 ≤ (r⁻¹ • p).2.2.2 := mul_nonneg (inv_nonneg.mpr hr.le) hp
  have hn' : 0 ≤ empiricalMean s (trial (r⁻¹ • p)) i.1 i.2 - empiricalMean s f₀ i.1 i.2 := by
    rw [mean_gain]
    positivity
  by_contra! h
  have hb : ρ ≤ ‖r⁻¹ • p‖ := by
    rw [norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr hr.le), le_inv_mul_iff₀ hr, mul_comm]
    exact h.le
  linarith only [hi _ hh hb, hn', hη]

/-- Trial densities on standardized log observations, with support explicit. -/
def ClosedTrial (D : Set ℝ) (g : ℝ → ℝ) : Prop :=
  (D = univ ∧ ∃ a : Chart, 0 ≤ a.2.2.2 ∧ g = trial a) ∨ Escape D g

theorem closed_chart (M x : ℝ) {S h : ℝ} (hS : 0 < S) (hh : 0 ≤ h) :
    ClosedTrial univ (logDensity M S x h) :=
  Or.inl ⟨rfl,(M,log S,x,h),hh,by simp [trial, exp_log hS]⟩

theorem closed_finite (q : GB2.Parameter) (hq : q ∈ GB2.domain) :
    ClosedTrial univ (fun y ↦ GB2.logDensity y q) := by
  obtain ⟨M,S,x,hS,he⟩ := covers q hq
  have hh := inv_pos.mpr (add_pos hq.2.1 hq.2.2.1)
  have ht := closed_chart M x hS hh.le
  rwa [show logDensity M S x ((q 1 + q 2)⁻¹) = (fun y ↦ GB2.logDensity y q) from
    funext fun y ↦ by rw [finite_eq _ _ _ hS hh,he]] at ht

/-- Both orientations, arbitrary power, shape and log mode. -/
theorem closed_gamma {a b e : ℝ} (ha : 0 < a) (hb : 0 < b) (m : ℝ) (he : |e| = 1) :
    ClosedTrial univ (fun y ↦ GB2GammaCompletion.baseLog (e*y) (a,b,m,0)) := by
  let t := √(b⁻¹) / 2
  let x := -(t*e)
  have ht : 0 < t := by unfold t; positivity
  have hx : |x| = t := by unfold x; rw [abs_neg, abs_mul, he, mul_one, abs_of_pos ht]
  have hx' : x ≠ 0 := abs_pos.mp (hx ▸ ht : 0 < |x|)
  have he' : e^2 = 1 := by rw [← sq_abs, he, one_pow]
  have hs : 0 < 2*t/a := by positivity
  have hpow : 2*|x|/(2*t/a) = a := by rw [hx]; field_simp
  have hshape : gammaShape x = b := by
    unfold gammaShape
    rw [← sq_abs, hx, show 4*t^2 = b⁻¹ from by
      unfold t
      rw [div_pow, sq_sqrt (by positivity)]
      ring, inv_inv]
  have hm : e*(e*m) = m := by rw [← mul_assoc, ← sq, he', one_mul]
  have hc : |x| * e = -x := by rw [hx]; simp [x]
  have H := closed_chart (e*m) x hs (le_refl 0)
  rwa [show logDensity (e*m) (2*t/a) x 0 =
    (fun y ↦ GB2GammaCompletion.baseLog (e*y) (a,b,m,0)) from
      funext fun y ↦ by rw [gamma_eq _ _ hs hx' hc, hpow, hshape, hm]] at H

/-- With probability tending to one the reported chart point wins against
every feasible density in the closed family, including Pareto limits. -/
def ClosedGlobal (s : IIDSample P N) (p : ℕ → Ω → Chart) : Prop :=
  ∀ᶠ i in highProbability P, 0 ≤ (p i.1 i.2).2.2.2 ∧
    ∀ D g, ClosedTrial D g → (∀ j : Fin i.1, s.obs j i.2 ∈ D) →
      empiricalMean s g i.1 i.2 ≤
        empiricalMean s (trial ((√(i.1:ℝ))⁻¹ • p i.1 i.2)) i.1 i.2

theorem global_iff_closed (s : IIDSample P N) (p : ℕ → Ω → Chart) :
    Global s p ↔ ClosedGlobal s p := by
  obtain ⟨η,hη,H⟩ := escape_gap s
  have hN := highProbability_atTop P (eventually_gt_atTop (0:ℕ))
  constructor
  · intro h
    filter_upwards [h,H,hN] with i hi he hn
    refine ⟨hi.1, fun D g hg hy ↦ ?_⟩
    apply sub_le_sub_iff_right (empiricalMean s f₀ i.1 i.2) |>.mp
    rw [mean_gain]
    rcases hg with ⟨_,a,ha,rfl⟩|hg
    · let r := √(i.1:ℝ)
      have hr : 0 < r := by unfold r; positivity
      have hh : 0 ≤ (r • a).2.2.2 := mul_nonneg hr.le ha
      have hcmp := mean_gain s i.1 i.2 (r • a)
      rw [inv_smul_smul₀ hr.ne'] at hcmp
      rw [hcmp]
      exact mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right (hi.2 _ hh)
        (by norm_num)) (by positivity)
    · have hw : 0 ≤ criterion logDensity s i.1 i.2 (p i.1 i.2) :=
        (criterion_zero s i.1 i.2).symm.le.trans (hi.2 0 le_rfl)
      exact le_trans (by linarith only [he D g hg hy, hη] : _ ≤ (0:ℝ)) (by positivity)
  · intro h
    filter_upwards [h,hN] with i hi hn
    refine ⟨hi.1, fun q hq ↦ ?_⟩
    let a := (√(i.1:ℝ))⁻¹ • q
    have hh : 0 ≤ a.2.2.2 := mul_nonneg (by positivity : 0 ≤ (√(i.1:ℝ))⁻¹) hq
    have ht := hi.2 univ (trial a) (Or.inl ⟨rfl,a,hh,rfl⟩) (fun _ ↦ mem_univ _)
    have hcmp := sub_le_sub_right ht (empiricalMean s f₀ i.1 i.2)
    unfold a at hcmp
    rw [mean_gain, mean_gain] at hcmp
    exact (div_le_div_iff_of_pos_right (by norm_num : (0:ℝ) < 2)).mp
      ((mul_le_mul_iff_right₀ (by positivity : 0 < (i.1:ℝ)⁻¹)).mp hcmp)

/-- The joint estimator, likelihood gains and exact component probabilities
for any measurable maximizing choice. Consistency is a conclusion of confinement. -/
theorem global_law (s : IIDSample P N) (p : ℕ → Ω → Chart)
    (hp : ∀ n, AEMeasurable (p n) P) (hw : ClosedGlobal s p) : Law s p :=
  global_of_confined s (confinement s) p hp ((global_iff_closed s p).mpr hw)

/-- Existence of a measurable choice attaining the closed maximum with
probability tending to one, together with its limiting law. -/
theorem exists_global_law (s : IIDSample P N) :
    ∃ p : ℕ → Ω → Chart, (∀ n, AEMeasurable (p n) P) ∧ ClosedGlobal s p ∧ Law s p := by
  obtain ⟨p,hp,hw,hl⟩ := attained_of_confined s (confinement s)
  exact ⟨p,hp,(global_iff_closed s p).mp hw,hl⟩

end
end Asymptotics.GB2Normal
end
