module

public import Asymptotics.Intrinsic.VC
import all Asymptotics.Local.RootDensityRatio
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# A pointwise criterion for the paired supremum

## Deviations

The countable approximation must work simultaneously off one null set.
This sufficient condition can be bypassed by supplying LocalPairedSup directly.
-/

@[expose] public section
open Finset MeasureTheory ProbabilityTheory RealInnerProductSpace Filter Topology
namespace Asymptotics.Intrinsic
variable {X ι : Type*} [MeasurableSpace X] {ν μ : Measure X}

def PointwiseDense (ν : Measure X) (g : ι → X → ℝ) : Prop :=
  ∃ (u : ℕ → ι) (k : ι → ℕ → ℕ), ∀ᵐ x ∂ν, ∀ t,
    Tendsto (fun j ↦ g (u (k t j)) x) atTop (𝓝 (g t x))

theorem PointwiseDense.paired [IsProbabilityMeasure ν] {g : ι → X → ℝ}
    (h : PointwiseDense ν g) (hg : ∀ t, Measurable (g t))
    {B : X → ℝ} (hi : Integrable B ν) (hb : ∀ᵐ x ∂ν, ∀ t, |g t x| ≤ B x)
    (n : ℕ) : PairedSup ν g n := by
  obtain ⟨u, k, hk⟩ := h
  let Y := Fin n → X
  let π' := iidLaw ν n
  let f (t : ι) (z : Y × Y) := |∑ i, (g t (z.1 i) - g t (z.2 i))|
  let M (z : Y × Y) := ⨆ j, f (u j) z
  have hM : Measurable M := by
    apply Measurable.iSup
    intro j
    unfold f
    fun_prop
  have hp : MeasurePreserving Prod.fst (π'.prod π') π' := measurePreserving_fst
  have hq : MeasurePreserving Prod.snd (π'.prod π') π' := measurePreserving_snd
  have hl (i : Fin n) := measurePreserving_eval (fun _ : Fin n ↦ ν) i
  let H (z : Y × Y) := ∑ i, (B (z.1 i) + B (z.2 i))
  have hH : Integrable H (π'.prod π') := by
    apply integrable_finsetSum
    intro i _
    exact ((hl i).comp hp |>.integrable_comp_of_integrable hi).add
      ((hl i).comp hq |>.integrable_comp_of_integrable hi)
  have ha := ae_all_iff.mpr fun i : Fin n ↦ (hl i).quasiMeasurePreserving.ae (hb.and hk)
  have hall : ∀ᵐ z ∂(π'.prod π'), ‖M z‖ ≤ H z ∧
      IsLUB (insert 0 (Set.range fun t ↦ f t z)) (M z) := by
    filter_upwards [hp.quasiMeasurePreserving.ae ha, hq.quasiMeasurePreserving.ae ha]
      with z hx hy
    have hle (t) : f t z ≤ H z :=
      (abs_sum_le_sum_abs _ _).trans (sum_le_sum fun i _ ↦
        (abs_sub _ _).trans (add_le_add ((hx i).1 t) ((hy i).1 t)))
    have hu : IsLUB (Set.range fun j ↦ f (u j) z) (M z) :=
      isLUB_ciSup ⟨H z, by rintro _ ⟨j,rfl⟩; exact hle _⟩
    have hnn : 0 ≤ M z := (abs_nonneg _).trans (hu.1 ⟨0,rfl⟩)
    refine ⟨by rw [Real.norm_of_nonneg hnn]; exact hu.2 (by
      rintro _ ⟨j,rfl⟩; exact hle _), ?_, ?_⟩
    · rintro _ (rfl|⟨t,rfl⟩)
      · exact hnn
      have ht : Tendsto (fun j ↦ f (u (k t j)) z) atTop (𝓝 (f t z)) :=
        (tendsto_finsetSum univ fun i _ ↦ ((hx i).2 t).sub ((hy i).2 t)).abs
      exact le_of_tendsto ht (Eventually.of_forall fun j ↦ hu.1 ⟨k t j,rfl⟩)
    · intro b hh
      apply hu.2
      rintro _ ⟨j,rfl⟩
      exact hh (Set.mem_insert_of_mem _ ⟨u j,rfl⟩)
  exact ⟨M, hH.mono' hM.aestronglyMeasurable (hall.mono fun _ h ↦ h.1),
    hall.mono fun _ h ↦ h.2⟩

variable {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}

local notation "V" => EuclideanSpace ℝ (Fin d)

def LocalDense (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) : Prop :=
  ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ → PointwiseDense ν (localClass μ p Q s a r)

theorem FlatModel.paired_of_dense [IsProbabilityMeasure ν] (H : FlatModel μ ν p Q s a T)
    (h : LocalDense μ ν p Q s a) : LocalPairedSup μ ν p Q s a := by
  obtain ⟨ρ, hρ, hd⟩ := h
  obtain ⟨_, b, _, hb, he⟩ := H.cover_envelope
  refine ⟨min ρ b, lt_min hρ hb, fun r hr hmin n _ ↦ ?_⟩
  obtain ⟨G, hi, _, hall⟩ := he r hr (le_min_iff.mp hmin).2
  let B := fun x ↦ Real.sqrt (G x ^ 2)
  have hB : MemLp B 2 ν := by
    apply (memLp_two_iff_integrable_sq
      (Real.continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable)).mpr
    simpa only [Function.comp_apply, Real.sq_sqrt (sq_nonneg _)] using hi
  apply PointwiseDense.paired (hd r hr (le_min_iff.mp hmin).1) _
    ((hB.integrable one_le_two).const_mul 2) _ n
  · intro t
    have hf := LocalRootExtended.densityRatio_measurable H.truth.1
      (H.trials t.val t.property.1).1
    have hu : Continuous (fun x : V ↦ ⟪x, a t.val⟫) := continuous_id.inner continuous_const
    exact (measurable_const.mul (hf.sub measurable_const)).sub
      (hu.measurable.comp H.score)
  · filter_upwards [hall] with x hx
    intro t
    obtain ⟨hu, hv⟩ := hx.2 _ t.property.1 t.property.2
    refine (abs_sub _ _).trans ((add_le_add hu hv).trans ?_)
    simp only [B, Real.sqrt_sq hx.1, two_mul, le_refl]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The VC limit with a countable pointwise approximation on each small ball. -/
theorem FlatModel.gaussian_of_vc_dense [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalVC μ p Q) (hd : LocalDense μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact H.gaussian_of_vc S hp J hc hreach hj ha h (H.paired_of_dense hd) hcons hf hm

end Asymptotics.Intrinsic
end
