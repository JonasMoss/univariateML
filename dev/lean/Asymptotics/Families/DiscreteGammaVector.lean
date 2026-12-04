module

public import Asymptotics.Families.DiscreteGammaLocalDirectional
public import Asymptotics.Local.MovingSupport
public import Asymptotics.Local.Uniform
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.DiscreteGamma

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] def physicalV (p : V) : Param := (p 0,p 1)

@[expose] def vectorDomain : Set V := {p | 0<p 0 ∧ 0<p 1}

theorem physicalV_mem {p : V} : physicalV p ∈ jointDomain ↔ p ∈ vectorDomain := Iff.rfl

theorem continuous_physicalV : Continuous physicalV :=
  (PiLp.continuous_apply 2 _ 0).prodMk (PiLp.continuous_apply 2 _ 1)

theorem vectorDomain_open : IsOpen vectorDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))

theorem physicalV_add (p h : V) : physicalV (p+h)=physicalV p+physicalV h := rfl

theorem physicalV_smul (t : ℝ) (h : V) : physicalV (t • h)=t • physicalV h := rfl

theorem physicalV_dist_bound (p q : V) : dist p q ≤ 2*dist (physicalV p) (physicalV q) := by
  have h0 : |p 0-q 0| ≤ dist (physicalV p) (physicalV q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_left _ _
  have h1 : |p 1-q 1| ≤ dist (physicalV p) (physicalV q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_right _ _
  rw [dist_eq_norm]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change (p 0-q 0)^2+(p 1-q 1)^2 ≤ _
  have h0' := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h1' := pow_le_pow_left₀ (abs_nonneg _) h1 2
  rw [sq_abs] at h0' h1'
  nlinarith

@[expose] noncomputable def VLog (k : ℕ) (p : V) : ℝ := jointLog k (physicalV p)

@[expose] noncomputable def VH (k : ℕ) (p h : V) : ℝ :=
  directionalH k (physicalV p) (physicalV h)

theorem VH_smul {p : V} (hp : p ∈ vectorDomain) (k : ℕ) (h : V) (t : ℝ) :
    VH k p (t • h)=t^2*VH k p h := by
  rw [VH,physicalV_smul,directionalH_smul (physicalV_mem.mpr hp),VH]

theorem VH_continuousOn (k : ℕ) :
    ContinuousOn (fun v : V × V ↦ VH k v.1 v.2) (vectorDomain ×ˢ (univ : Set V)) := by
  intro v hv
  have hc : Continuous (fun v : V × V ↦ (physicalV v.1,physicalV v.2)) :=
    (continuous_physicalV.comp continuous_fst).prodMk (continuous_physicalV.comp continuous_snd)
  exact (ContinuousAt.comp (g:=fun z : Param × Param ↦ directionalH k z.1 z.2)
    (f:=fun v : V × V ↦ (physicalV v.1,physicalV v.2))
    (directionalH_continuousAt (h:=physicalV v.2) (physicalV_mem.mpr hv.1) k)
    (hc.continuousAt (x:=v))).continuousWithinAt

/-- Count-independent Hessian envelope on every compact physical
parameter ball and unit direction ball. At count zero, compact
continuity replaces the positive-cell oscillation bound. -/
theorem VH_uniform_bound {K : Set V} (hK : IsCompact K) (hKD : K ⊆ vectorDomain) :
    ∃ C : ℝ, 0≤C ∧ ∀ k : ℕ, ∀ p ∈ K, ∀ h : V, ‖h‖≤1 → |VH k p h|≤C := by
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := hK.prod (isCompact_closedBall _ _)
  have hc0 : ContinuousOn (fun v : V × V ↦ VH 0 v.1 v.2) S :=
    (VH_continuousOn 0).mono (fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩)
  obtain ⟨C0,hC0⟩ := hS.exists_bound_of_continuousOn hc0
  let F (v : V × V) := Var[Asymptotics.Gamma.directionStatistic (physicalV v.2);
    gammaMeasure (v.1 0) (v.1 1)]
  have hcV : ContinuousOn F S := by
    intro v hv
    have hc : Continuous (fun v : V × V ↦ (physicalV v.1,physicalV v.2)) :=
      (continuous_physicalV.comp continuous_fst).prodMk (continuous_physicalV.comp continuous_snd)
    exact (ContinuousAt.comp (g:=fun z : Param × Param ↦ Var[Asymptotics.Gamma.directionStatistic z.2;gammaMeasure z.1.1 z.1.2])
      (f:=fun v : V × V ↦ (physicalV v.1,physicalV v.2))
      (directionalVariance_continuousAt (h:=physicalV v.2) (physicalV_mem.mpr (hKD hv.1)))
      (hc.continuousAt (x:=v))).continuousWithinAt
  obtain ⟨C1,hC1⟩ := hS.exists_bound_of_continuousOn hcV
  refine ⟨max 0 (max C0 (16+C1)),le_max_left _ _,?_⟩
  intro k q hq h hh
  have hz : (q,h) ∈ S := ⟨hq,by simpa [Metric.mem_closedBall,dist_zero_right] using hh⟩
  rcases eq_or_ne k 0 with rfl|hk
  · exact (by simpa [Real.norm_eq_abs] using hC0 (q,h) hz :
      |VH 0 q h|≤C0).trans ((le_max_left _ _).trans (le_max_right _ _))
  · have hcurv := positive_cell_curvature_bound (h:=physicalV h) (physicalV_mem.mpr (hKD hq))
      (Nat.pos_of_ne_zero hk)
    have h0 : |h 0|≤1 := (PiLp.norm_apply_le h 0).trans hh
    have h1 : |h 1|≤1 := (PiLp.norm_apply_le h 1).trans hh
    have hV : F (q,h)≤C1 := (le_abs_self _).trans (by simpa [Real.norm_eq_abs] using hC1 (q,h) hz)
    have hB : 4*(|h 0|+|h 1|)^2≤16 := by
      have hsum : |h 0|+|h 1|≤2 := by linarith
      nlinarith [pow_le_pow_left₀ (add_nonneg (abs_nonneg _) (abs_nonneg _)) hsum 2]
    change |VH k q h|≤4*(|h 0|+|h 1|)^2+F (q,h) at hcurv
    exact (hcurv.trans (add_le_add hB hV)).trans ((le_max_right _ _).trans (le_max_right _ _))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem vector_full_domain_excludes {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s VLog p) (vectorDomain ∩ {q | ε≤dist q p}) δ := by
  obtain ⟨δ,hδ,G,hG,h⟩ := joint_full_domain_excludes (physicalV_mem.mpr hp) s (show 0<ε/2 by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact h n w hw (physicalV q) ⟨physicalV_mem.mpr hq.1,by
    have hh := physicalV_dist_bound q p
    have he : ε≤dist q p := hq.2
    change ε/2≤dist (physicalV q) (physicalV p)
    linarith⟩

theorem vector_consistent_of_gap {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) (m : EstimatorSequence Ω V) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ vectorDomain ∧
      meanGap s VLog p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=vectorDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact vector_full_domain_excludes hp s hε

theorem vector_consistent_mle {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s VLog vectorDomain m) : Consistent P m.estimate p := by
  apply vector_consistent_of_gap hp s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 hp) (by positivity))⟩

/-- Uniform curvature LLN on a smaller fixed ball, relative to the
square of an arbitrary direction. The bounded count envelope makes
this an ordinary compact uniform LLN. -/
theorem vector_curvature_lln {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (p 0) (p 1))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ vectorDomain ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ VH k q h) n w +
          ⟪op (information (p 0) (p 1)) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  let := law_probability hp.1 hp.2
  obtain ⟨R,hR,hsub⟩ := Metric.mem_nhds_iff.mp (vectorDomain_open.mem_nhds hp)
  let ρ := R/2
  have hρ : 0<ρ := by unfold ρ; positivity
  let K := Metric.closedBall p ρ
  have hKD : K ⊆ vectorDomain := by
    intro q hq
    apply hsub
    exact Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (by dsimp [ρ]; linarith))
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let : CompactSpace S := isCompact_iff_compactSpace.mp hS
  let : Nonempty S := ⟨⟨(p,0),⟨Metric.mem_closedBall_self hρ.le,Metric.mem_closedBall_self zero_le_one⟩⟩⟩
  obtain ⟨C,hC,hbound⟩ := VH_uniform_bound (isCompact_closedBall p ρ) hKD
  let f (k : ℕ) (v : S) := VH k v.1.1 v.1.2
  have hSD : S ⊆ vectorDomain ×ˢ (univ : Set V) := fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩
  have hfc : ∀ k, Continuous (f k) := fun k ↦ ((VH_continuousOn k).mono hSD).domRestrict
  have hfm : ∀ v, Measurable (fun k ↦ f k v) := fun _ ↦ Measurable.of_discrete
  have hb (k : ℕ) (v : S) : ‖f k v‖≤C := by
    rw [Real.norm_eq_abs]
    exact hbound k v.1.1 v.2.1 v.1.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using v.2.2)
  let M (v : S) := ∫ k,f k v ∂law (p 0) (p 1)
  have hMc : Continuous M := continuous_of_dominated (bound:=fun _ ↦ C)
    (fun v ↦ (hfm v).aestronglyMeasurable) (fun v ↦ ae_of_all _ fun k ↦ hb k v)
    (integrable_const _) (ae_of_all _ hfc)
  obtain ⟨d,hd,hclose⟩ := Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous hMc) (ε/2) (by positivity)
  let r := min ρ (d/2)
  have hr : 0<r := lt_min hρ (by positivity)
  have hrsub : Metric.closedBall p r ⊆ K := Metric.closedBall_subset_closedBall (min_le_left _ _)
  let A (k : ℕ) : C(S,ℝ) := ⟨f k,hfc k⟩
  let B : C(S,ℝ) := ⟨M,hMc⟩
  let D (n : ℕ) (w : Ω) := empiricalMean s A n w-B
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ ‖D n w‖<ε/2}
  have hm : Measurable A := Measurable.of_discrete
  have hA : Integrable A (law (p 0) (p 1)) := (integrable_const C).mono' hm.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (ContinuousMap.norm_le _ hC).mpr (hb k))
  have heval (n : ℕ) (w : Ω) (v : S) :
      D n w v=empiricalMean s (fun k ↦ f k v) n w-M v := by
    let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
    change ev (D n w)=_
    simp only [D,empiricalMean,map_sub,map_sum,map_smul]
    rfl
  refine ⟨r,hr,hrsub.trans hKD,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · have hD : AEMeasurable (D n) P :=
          ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
            (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const B
        simpa [G,hn,← Set.ofPred_and] using nullMeasurableSet_lt hD.norm aemeasurable_const
      · simp [G,hn]
    · have hmean : (∫ k,A k ∂law (p 0) (p 1))=B := by
        ext v
        let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
        exact (ev.integral_comp_comm hA).symm
      filter_upwards [s.empiricalMean_tendsto_ae hm hA] with w hw
      rw [hmean] at hw
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hw (ε/2) (by positivity)] with n hn hn'
      exact ⟨hn,by simpa [D,dist_eq_norm] using hn'⟩
  · intro n w hw
    refine ⟨hw.1,?_⟩
    intro q hq h
    have hqK := hrsub hq
    have hqD := hKD hqK
    have hu (u : V) (hu : ‖u‖≤1) :
        |empiricalMean s (fun k ↦ VH k q u) n w+
          ⟪op (information (p 0) (p 1)) u,u⟫_ℝ| ≤ ε := by
      let v : S := ⟨(q,u),⟨hqK,by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      let v₀ : S := ⟨(p,u),⟨Metric.mem_closedBall_self hρ.le,
        by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      have hd' : dist v v₀<d := by
        change dist (q,u) (p,u)<d
        rw [Prod.dist_eq,dist_self,max_eq_left (dist_nonneg)]
        exact (Metric.mem_closedBall.mp hq).trans_lt ((min_le_right _ _).trans_lt (by linarith))
      have hm' := hclose hd'
      have hM : M v₀ = -⟪op (information (p 0) (p 1)) u,u⟫_ℝ := by
        have he := expected_directional_hessian (h:=physicalV u) (physicalV_mem.mpr hp)
        have hu' : (!₂[(physicalV u).1,(physicalV u).2] : V)=u := by
          ext i
          fin_cases i <;> rfl
        rwa [hu'] at he
      have hD := ContinuousMap.norm_coe_le_norm (D n w) v
      rw [heval] at hD
      change |empiricalMean s (fun k ↦ VH k q u) n w-M v|≤‖D n w‖ at hD
      rw [Real.dist_eq,hM] at hm'
      rw [sub_neg_eq_add] at hm'
      have htri := abs_add_le (empiricalMean s (fun k ↦ VH k q u) n w-M v)
        (M v+⟪op (information (p 0) (p 1)) u,u⟫_ℝ)
      have hh := hw.2
      rw [show empiricalMean s (fun k ↦ VH k q u) n w-M v+
        (M v+⟪op (information (p 0) (p 1)) u,u⟫_ℝ)=empiricalMean s (fun k ↦ VH k q u) n w+⟪op (information (p 0) (p 1)) u,u⟫_ℝ by ring] at htri
      linarith
    by_cases hh : h=0
    · subst h
      have hz (k : ℕ) : VH k q 0=0 := by
        simpa using VH_smul hqD k (0:V) 0
      simp [hz,empiricalMean]
    · let u := ‖h‖⁻¹ • h
      have hn : 0<‖h‖ := norm_pos_iff.mpr hh
      have hu' : ‖u‖≤1 := by
        unfold u
        rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hn.le),inv_mul_cancel₀ hn.ne']
      have he : h=‖h‖ • u := by unfold u; rw [smul_smul,mul_inv_cancel₀ hn.ne',one_smul]
      have hb' := hu u hu'
      have hmean : empiricalMean s (fun k ↦ VH k q h) n w =
          ‖h‖^2*empiricalMean s (fun k ↦ VH k q u) n w := by
        unfold empiricalMean
        rw [show (fun k ↦ VH k q h) = fun k ↦ ‖h‖^2*VH k q u by
          funext k; conv_lhs => rw [he]; rw [VH_smul hqD]]
        rw [← Finset.mul_sum]
        simp [smul_eq_mul]
        ring
      have hi : ⟪op (information (p 0) (p 1)) h,h⟫_ℝ =
          ‖h‖^2*⟪op (information (p 0) (p 1)) u,u⟫_ℝ := by
        conv_lhs => rw [he]
        rw [map_smul,real_inner_smul_left,real_inner_smul_right]
        ring
      rw [hmean,hi,← mul_add,abs_mul,abs_of_nonneg (sq_nonneg _)]
      nlinarith [mul_le_mul_of_nonneg_left hb' (sq_nonneg ‖h‖)]

end Asymptotics.DiscreteGamma

end
