module
public import Asymptotics.Chaining.ScalarShellTail
public import Asymptotics.Chaining.L2PathShell
public import Asymptotics.Held.Coordinates
import all Asymptotics.Chaining.L2PathShell
import all Asymptotics.Chaining.ScalarShellTail
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace Real
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Chaining
local notation "U" => EuclideanSpace ℝ (Fin 1)
private theorem norm_coord (u : U) : ‖u‖=|u 0| := by
  apply (sq_eq_sq₀ (norm_nonneg _) (abs_nonneg _)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_one,sq_abs]

private theorem scalar_inner (a : ℝ) (u : U) : ⟪Held.scalar a,u⟫=a*u 0 := by
  simp [Held.scalar,PiLp.inner_apply,mul_comm]

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Scalar increments with locally L2-continuous derivative yield a
vanishing uniform empirical shell tail, without a likelihood or a score
centering premise. -/
theorem scalar_path_tail (ℓ S : X → ℝ → ℝ) (c : ℝ)
    (hℓ : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hcont : ∀ x, Continuous (ℓ x))
    (hS : Measurable (fun z : X × ℝ ↦ S z.1 z.2))
    (hLp : ∀ t, MemLp (fun x ↦ S x t) 2 ν)
    (hL2 : Tendsto (fun t ↦ ∫ x,(S x t-S x c)^2 ∂ν) (𝓝 c) (𝓝 0))
    (hpath : ∀ x s t, t≠s →
      (∫ u,S x (s+u*(t-s))-S x c ∂unitPath) =
        (ℓ x t-ℓ x s)/(t-s)-S x c)
    (sample : IIDSample P ν) :
    ∃ ρ>0, ∃ L : ℝ → ℝ≥0, (∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M) ∧
      Tendsto L (𝓝[>] 0) (𝓝 0) ∧
      ∃ C : ℝ≥0∞, C<∞ ∧ ∀ r, 0<r → r≤ρ → ∀ n (a : ℝ), 0<a →
        P {w | ¬ ∀ u : Metric.closedBall (0:U) 1,
          |empiricalProcess sample (shellClass (fun x u ↦ ℓ x (u 0))
            (fun x ↦ Held.scalar (S x c)) (Held.scalar c) r) n u w|<a}
          ≤ C*(L r : ℝ≥0∞)^2/ENNReal.ofReal a^2 := by
  let E (t : ℝ) := ∫ x,(S x t-S x c)^2 ∂ν
  obtain ⟨ρ0,hρ0,hρ0b⟩ := Metric.mem_nhds_iff.mp (hL2.eventually (Iio_mem_nhds zero_lt_one))
  let ρ := ρ0/2
  have hρ : 0<ρ := half_pos hρ0
  have hBound (r : ℝ) (hr : r≤ρ) : BddAbove (E '' {t : ℝ | |t-c|≤r}) := by
    refine ⟨1,?_⟩
    rintro y ⟨t,ht,rfl⟩
    apply le_of_lt
    apply hρ0b
    rw [Metric.mem_ball,Real.dist_eq]
    exact ht.trans_lt (hr.trans_lt (by dsimp [ρ];linarith))
  have hNonempty (r : ℝ) (hr : 0≤r) : (E '' {t : ℝ | |t-c|≤r}).Nonempty :=
    ⟨_,⟨c,by simpa,rfl⟩⟩
  let B r := sSup (E '' {t : ℝ | |t-c|≤r})
  let L (r : ℝ) : ℝ≥0 := ⟨sqrt (B r),sqrt_nonneg _⟩
  have hLsq (r : ℝ) (hr : 0≤r) (hrρ : r≤ρ) : (L r : ℝ)^2=B r := by
    apply sq_sqrt
    have h := le_csSup (hBound r hrρ) (show E c∈E '' {t : ℝ | |t-c|≤r} from ⟨_,by simpa,rfl⟩)
    exact (integral_nonneg fun x ↦ sq_nonneg _).trans h
  have hLB : ∃ M : ℝ≥0, ∀ r, 0<r → r≤ρ → L r≤M := by
    refine ⟨1,fun r hr hrρ ↦ ?_⟩
    change sqrt (B r)≤1
    have hb : B r≤1 := csSup_le (hNonempty r hr.le) (by
      rintro _ ⟨t,ht,rfl⟩
      apply le_of_lt
      apply hρ0b
      rw [Metric.mem_ball,Real.dist_eq]
      exact ht.trans_lt (hrρ.trans_lt (by dsimp [ρ]; linarith)))
    -- the chosen upper bound above is exactly one; use the direct local estimate
    exact (sqrt_le_sqrt hb).trans_eq (by norm_num)
  have hVan : Tendsto L (𝓝[>] 0) (𝓝 0) := by
    apply NNReal.tendsto_coe.mp
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp
      (hL2.eventually (Iio_mem_nhds (show 0<(ε/2)^2 by positivity)))
    have hr : ∀ᶠ r : ℝ in 𝓝[>] 0, 0<r ∧ r<δ :=
      (show ∀ᶠ r : ℝ in 𝓝[>] 0,0<r from self_mem_nhdsWithin).and
        (nhdsWithin_le_nhds (Iio_mem_nhds hδ))
    filter_upwards [hr] with r hr'
    change dist (sqrt (B r)) 0<ε
    rw [Real.dist_eq,sub_zero,abs_of_nonneg (sqrt_nonneg _)]
    have hb : B r≤(ε/2)^2 := csSup_le (hNonempty r hr'.1.le) (by
      rintro _ ⟨t,ht,rfl⟩
      apply le_of_lt
      apply hsmall
      rw [Metric.mem_ball,Real.dist_eq]
      exact ht.trans_lt hr'.2)
    have h := sqrt_le_sqrt hb
    rw [sqrt_sq (by positivity : 0≤ε/2)] at h
    linarith
  let θ : InteriorPoint U := ⟨univ,isOpen_univ,Held.scalar c,mem_univ _⟩
  let ℓ' (x : X) (u : U) := ℓ x (u 0)
  let S' (x : X) (u : U) := Held.scalar (S x (u 0))
  have hℓm (q : U) : Measurable (fun x ↦ ℓ' x q) := hℓ _
  have hcont' (x : X) : ContinuousOn (ℓ' x) (Metric.closedBall θ.truth ρ) :=
    ((hcont x).comp (PiLp.continuous_apply 2 _ 0)).continuousOn
  have hS' : Measurable (fun z : X × U ↦ S' z.1 z.2) := by
    have hm : Measurable (fun z : X × U ↦ (z.1,z.2 0)) :=
      measurable_fst.prodMk (show Measurable (fun z : X × U ↦ z.2 0) from by exact (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable.comp measurable_snd)
    exact Held.measurable_scalar.comp (hS.comp hm)
  have hS_Lp (q : U) (_ : q∈Metric.closedBall θ.truth ρ) : MemLp (fun x ↦ S' x q) 2 ν := by
    apply memLp_piLp_iff.mpr
    intro i
    simpa [S',Held.scalar] using hLp (q 0)
  have hL2' (r : ℝ) (hr : 0<r) (hrρ : r≤ρ) (q : U) (hq : q∈Metric.closedBall θ.truth r) :
      (∫ x,‖S' x q-S' x θ.truth‖^2 ∂ν)≤(L r : ℝ)^2 := by
    simp_rw [norm_coord,PiLp.sub_apply,sq_abs]
    rw [hLsq r hr.le hrρ]
    change E (q 0)≤B r
    apply le_csSup (hBound r hrρ)
    exact ⟨_,by simpa [Metric.mem_closedBall,dist_eq_norm,norm_coord,θ,Held.scalar] using hq,rfl⟩
  have hpath' (x : X) (q q' : U) (_ : q∈Metric.closedBall θ.truth ρ) (_ : q'∈Metric.closedBall θ.truth ρ) :
      ℓ' x q-ℓ' x q'-⟪S' x θ.truth,q-q'⟫ =
        ∫ t,⟪S' x (q'+t • (q-q'))-S' x θ.truth,q-q'⟫ ∂unitPath := by
    let d := q 0-q' 0
    have he (t : ℝ) : ⟪S' x (q'+t • (q-q'))-S' x θ.truth,q-q'⟫ =
        (S x (q' 0+t*d)-S x c)*d := by
      simp only [inner_sub_left,S',scalar_inner,PiLp.sub_apply,PiLp.add_apply,PiLp.smul_apply]
      change S x (q' 0+t*d)*d-S x c*d=_
      ring
    simp_rw [he,integral_mul_const,S',scalar_inner,PiLp.sub_apply]
    by_cases hd : d=0
    · have he : q 0=q' 0 := sub_eq_zero.mp hd
      simp [ℓ',d,hd,he]
    rw [hpath x (q' 0) (q 0) (sub_ne_zero.mp hd)]
    change ℓ x (q 0)-ℓ x (q' 0)-S x c*d=((ℓ x (q 0)-ℓ x (q' 0))/d-S x c)*d
    field_simp
  have H := shell_fields_of_path_score_two (ν := ν) (θ := θ.truth) hρ ℓ' S'
    hℓm hcont' hS' hS_Lp L hL2' hpath'
  refine ⟨ρ,hρ,L,hLB,hVan,?_⟩
  have h := scalar_shell_tail sample (shellClass ℓ' (fun x ↦ S' x θ.truth) θ.truth)
    L ρ (by intro r x; simp [shellClass,shellResidual,scalarShellZero])
    (fun r hr hrρ ↦ (H r hr hrρ).1) (fun r hr hrρ ↦ (H r hr hrρ).2.1)
    (fun r hr hrρ ↦ (H r hr hrρ).2.2.1) (fun r hr hrρ ↦ (H r hr hrρ).2.2.2)
  exact h

end Asymptotics.Chaining
end
