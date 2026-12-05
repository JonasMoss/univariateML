module
public import Asymptotics.Families.GEVSeamEnvelope
public import Asymptotics.Families.GEVSeamInformation
public import Asymptotics.Families.GEVSeamConfine
public import Asymptotics.Local.Uniform
public import Asymptotics.Local.MovingSupport
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace ContDiff
namespace Asymptotics.GEVRegular.Seam
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "p" => (!₂[0,1,0] : V)
local notation "physicalV" => Frechet.physicalV
@[expose] def vectorInterior : Set V := {q | 0<q 1}
@[expose] def localBox : Set V := {q | |q 0|≤1 ∧ 1/2≤q 1 ∧ q 1≤2 ∧ |q 2|≤1/4}
@[expose] noncomputable def VUpper (x : ℝ) (q : V) : ℝ := seamUpper (-x) (physicalV q)
@[expose] noncomputable def VH (x : ℝ) (q h : V) : ℝ :=
  seamHessianD (-x) (physicalV q) (physicalV h)
theorem VH_smul (x : ℝ) (q h : V) (t : ℝ) :
    VH x q (t • h)=t^2*VH x q h := by
  unfold VH seamHessianD uDD uD wDD wD zDD zD
  simp only [Frechet.physicalV_smul,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
  ring
@[fun_prop] theorem continuous_slope : Continuous seamSlope := seamSlope_contDiff.continuous
@[fun_prop] theorem continuous_slopeD : Continuous (deriv seamSlope) :=
  seamSlope_contDiff.continuous_deriv (by norm_num)
@[fun_prop] theorem continuous_slopeDD : Continuous (deriv (deriv seamSlope)) := by
  have h := contDiff_succ_iff_deriv.mp (show ContDiff ℝ (1+1) seamSlope from by
    rw [show (1+1:ℕ∞ω)=2 by norm_num]; exact seamSlope_contDiff)
  exact (contDiff_one_iff_deriv.mp h.2.2).2
@[fun_prop] theorem continuous_logGapD : Continuous (deriv seamLogGap) :=
  seamLogGap_contDiff.continuous_deriv (by norm_num)
@[fun_prop] theorem continuous_logGapDD : Continuous (deriv (deriv seamLogGap)) := by
  have h := contDiff_succ_iff_deriv.mp (show ContDiff ℝ (1+1) seamLogGap from by
    rw [show (1+1:ℕ∞ω)=2 by norm_num]; exact seamLogGap_contDiff)
  exact (contDiff_one_iff_deriv.mp h.2.2).2
@[fun_prop] theorem measurable_slope : Measurable seamSlope := continuous_slope.measurable
@[fun_prop] theorem measurable_slopeD : Measurable (deriv seamSlope) := continuous_slopeD.measurable
@[fun_prop] theorem measurable_slopeDD : Measurable (deriv (deriv seamSlope)) := continuous_slopeDD.measurable
@[fun_prop] theorem measurable_logGapD : Measurable (deriv seamLogGap) := continuous_logGapD.measurable
@[fun_prop] theorem measurable_logGapDD : Measurable (deriv (deriv seamLogGap)) := continuous_logGapDD.measurable
theorem measurable_VH (q h : V) : Measurable (fun x ↦ VH x q h) := by
  unfold VH seamHessianD uDD uD u wDD wD zDD zD standardized
  fun_prop
theorem VH_continuousOn (x : ℝ) :
    ContinuousOn (fun v : V × V ↦ VH x v.1 v.2) (vectorInterior ×ˢ (univ : Set V)) := by
  intro v hv
  have hs : v.1 1≠0 := (show 0<v.1 1 from hv.1).ne'
  apply ContinuousAt.continuousWithinAt
  unfold VH seamHessianD uDD uD u wDD wD zDD zD standardized Frechet.physicalV
  have hcoord (i : Fin 3) : Continuous (fun w : V × V ↦ w.1 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_fst
  have hcoord' (i : Fin 3) : Continuous (fun w : V × V ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  fun_prop (disch := assumption)
theorem VH_mean (h : V) :
    (∫ x,VH x p h ∂Frechet.standardLaw)= -⟪op seamInformation h,h⟫_ℝ :=
  seam_mean_hessian h
theorem VH_local_envelope :
    ∃ ρ>0, Metric.closedBall p ρ ⊆ vectorInterior ∧
      (∀ q∈Metric.closedBall p ρ, q∈localBox) ∧
      ∃ E : ℝ→ℝ, Integrable E Frechet.standardLaw ∧
      ∀ᵐ x ∂Frechet.standardLaw, ∀ q∈Metric.closedBall p ρ, ∀ h : V, ‖h‖≤1 →
        ‖VH x q h‖≤E x := by
  obtain ⟨E,hi,hE⟩ := seamHessian_envelope
  have hb (q : V) (hq : q∈Metric.closedBall p (1/4:ℝ)) :
      q∈vectorInterior ∧ q∈localBox := by
    have hh (i : Fin 3) : |q i-p i|≤1/4 :=
      (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    have h0 : |q 0|≤1/4 := by simpa using hh 0
    have h1 : |q 1-1|≤1/4 := by simpa using hh 1
    have h2 : |q 2|≤1/4 := by simpa using hh 2
    change 0<q 1 ∧ (|q 0|≤1 ∧ 1/2≤q 1 ∧ q 1≤2 ∧ |q 2|≤1/4)
    exact ⟨by linarith [(abs_le.mp h1).1],by linarith,by linarith [(abs_le.mp h1).1],
      by linarith [(abs_le.mp h1).2],by linarith⟩
  refine ⟨1/4,by norm_num,fun q hq ↦ (hb q hq).1,fun q hq ↦ (hb q hq).2,E,hi,?_⟩
  apply ae_of_all
  intro x q hq h hh
  obtain ⟨h0,h1,h1',h2⟩ := (hb q hq).2
  have hd (i : Fin 3) : |h i|≤1 := (PiLp.norm_apply_le h i).trans hh
  rw [Real.norm_eq_abs]
  exact hE x (physicalV q) (physicalV h) h0 h1 h1' (h2.trans (by norm_num)) (hd 0) (hd 1) (hd 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem seam_curvature_lln
    (s : IIDSample P Frechet.standardLaw) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ vectorInterior ∧
      (∀ q∈Metric.closedBall p r, q∈localBox) ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ VH k q h) n w +
          ⟪op (seamInformation) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  let := Frechet.standardLaw_probability
  obtain ⟨ρ,hρ,hKD,hscale,E,hi,hbound⟩ := VH_local_envelope
  let K := Metric.closedBall p ρ
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let : CompactSpace S := isCompact_iff_compactSpace.mp hS
  let : Nonempty S := ⟨⟨(p,0),⟨Metric.mem_closedBall_self hρ.le,Metric.mem_closedBall_self zero_le_one⟩⟩⟩
  let f (k : ℝ) (v : S) := VH k v.1.1 v.1.2
  have hSD : S ⊆ vectorInterior ×ˢ (univ : Set V) := fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩
  have hfc : ∀ k, Continuous (f k) := fun k ↦ ((VH_continuousOn k).mono hSD).domRestrict
  have hfm : ∀ v, Measurable (fun k ↦ f k v) := fun v ↦ measurable_VH v.1.1 v.1.2
  have hb : ∀ᵐ k ∂Frechet.standardLaw, ∀ v : S, ‖f k v‖≤E k := by
    filter_upwards [hbound] with x hx
    intro v
    exact hx v.1.1 v.2.1 v.1.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using v.2.2)
  let M (v : S) := ∫ k,f k v ∂Frechet.standardLaw
  have hMc : Continuous M := continuous_of_dominated (bound:=E)
    (fun v ↦ (hfm v).aestronglyMeasurable) (fun v ↦ hb.mono fun x hx ↦ hx v)
    hi (ae_of_all _ hfc)
  obtain ⟨d,hd,hclose⟩ := Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous hMc) (ε/2) (by positivity)
  let r := min ρ (d/2)
  have hr : 0<r := lt_min hρ (by positivity)
  have hrsub : Metric.closedBall p r ⊆ K := Metric.closedBall_subset_closedBall (min_le_left _ _)
  let A (k : ℝ) : C(S,ℝ) := ⟨f k,hfc k⟩
  let B : C(S,ℝ) := ⟨M,hMc⟩
  let D (n : ℕ) (w : Ω) := empiricalMean s A n w-B
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ ‖D n w‖<ε/2}
  have hm : Measurable A := ContinuousMap.measurable_iff_eval.mpr hfm
  have hA : Integrable A (Frechet.standardLaw) := hi.mono' hm.aestronglyMeasurable
    (hb.mono fun x hx ↦ (ContinuousMap.norm_le _ ((norm_nonneg _).trans (hx (Classical.choice inferInstance)))).mpr hx)
  have heval (n : ℕ) (w : Ω) (v : S) :
      D n w v=empiricalMean s (fun k ↦ f k v) n w-M v := by
    let ev : C(S,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ v
    change ev (D n w)=_
    simp only [D,empiricalMean,map_sub,map_sum,map_smul]
    rfl
  refine ⟨r,hr,hrsub.trans hKD,fun q hq ↦ hscale q (hrsub hq),G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · have hD : AEMeasurable (D n) P :=
          ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
            (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const B
        simpa [G,hn,← Set.ofPred_and] using nullMeasurableSet_lt hD.norm aemeasurable_const
      · simp [G,hn]
    · have hmean : (∫ k,A k ∂Frechet.standardLaw)=B := by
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
          ⟪op (seamInformation) u,u⟫_ℝ| ≤ ε := by
      let v : S := ⟨(q,u),⟨hqK,by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      let v₀ : S := ⟨(p,u),⟨Metric.mem_closedBall_self hρ.le,
        by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      have hd' : dist v v₀<d := by
        change dist (q,u) (p,u)<d
        rw [Prod.dist_eq,dist_self,max_eq_left (dist_nonneg)]
        exact (Metric.mem_closedBall.mp hq).trans_lt ((min_le_right _ _).trans_lt (by linarith))
      have hm' := hclose hd'
      have hM : M v₀ = -⟪op (seamInformation) u,u⟫_ℝ := VH_mean u
      have hD := ContinuousMap.norm_coe_le_norm (D n w) v
      rw [heval] at hD
      change |empiricalMean s (fun k ↦ VH k q u) n w-M v|≤‖D n w‖ at hD
      rw [Real.dist_eq,hM] at hm'
      rw [sub_neg_eq_add] at hm'
      have htri := abs_add_le (empiricalMean s (fun k ↦ VH k q u) n w-M v)
        (M v+⟪op (seamInformation) u,u⟫_ℝ)
      have hh := hw.2
      rw [show empiricalMean s (fun k ↦ VH k q u) n w-M v+
        (M v+⟪op (seamInformation) u,u⟫_ℝ)=empiricalMean s (fun k ↦ VH k q u) n w+⟪op (seamInformation) u,u⟫_ℝ by ring] at htri
      linarith
    by_cases hh : h=0
    · subst h
      have hz (k : ℝ) : VH k q 0=0 := by
        simpa using VH_smul k q (0:V) 0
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
          funext k; conv_lhs => rw [he]; rw [VH_smul k q]]
        rw [← Finset.mul_sum]
        simp [smul_eq_mul]
        ring
      have hi : ⟪op (seamInformation) h,h⟫_ℝ =
          ‖h‖^2*⟪op (seamInformation) u,u⟫_ℝ := by
        conv_lhs => rw [he]
        rw [map_smul,real_inner_smul_left,real_inner_smul_right]
        ring
      rw [hmean,hi,← mul_add,abs_mul,abs_of_nonneg (sq_nonneg _)]
      nlinarith [mul_le_mul_of_nonneg_left hb' (sq_nonneg ‖h‖)]


end Asymptotics.GEVRegular.Seam
end
