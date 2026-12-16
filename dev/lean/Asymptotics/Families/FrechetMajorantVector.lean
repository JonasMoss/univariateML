module

public import Asymptotics.Families.FrechetInformationIdentity
public import Asymptotics.Local.Uniform
public import Asymptotics.Local.MovingSupport

set_option linter.style.header false

/-!
# Fréchet majorant curvature up to the fitted shape bound

## Deviations

The local extension and its curvature allow every positive shape
and scale. Domination of all feasible trials is a separate property
used only on the original fitted domain.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] def physicalV (p : V) : Param := (p 0,p 1,p 2)

@[expose] def vectorDomain : Set V := {p | 1≤p 0 ∧ 0<p 2}

@[expose] def vectorInterior : Set V := {p | 1<p 0 ∧ 0<p 2}

/-- The open shape and scale domain of the smooth majorant. -/
@[expose] def vectorAmbient : Set V := {p | 0 < p 0 ∧ 0 < p 2}

theorem vectorDomain_subset_ambient : vectorDomain ⊆ vectorAmbient :=
  fun _ h ↦ ⟨zero_lt_one.trans_le h.1, h.2⟩

theorem vectorAmbient_open : IsOpen vectorAmbient :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem physicalV_positive {p : V} : physicalV p ∈ positiveDomain ↔ p ∈ vectorAmbient := Iff.rfl

theorem physicalV_mem {p : V} : physicalV p ∈ fitDomain ↔ p∈vectorDomain := Iff.rfl

theorem vectorInterior_subset : vectorInterior ⊆ vectorDomain :=
  fun _ h ↦ ⟨h.1.le,h.2⟩

theorem vectorInterior_open : IsOpen vectorInterior :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem continuous_physicalV : Continuous physicalV :=
  (PiLp.continuous_apply 2 _ 0).prodMk
    ((PiLp.continuous_apply 2 _ 1).prodMk (PiLp.continuous_apply 2 _ 2))

theorem physicalV_add (p h : V) : physicalV (p+h)=physicalV p+physicalV h := rfl

theorem physicalV_smul (t : ℝ) (h : V) : physicalV (t • h)=t • physicalV h := rfl

theorem physicalV_vector (h : V) : (!₂[(physicalV h).1,(physicalV h).2.1,(physicalV h).2.2] : V)=h := by
  ext i
  fin_cases i <;> rfl

@[expose] noncomputable def VUpper (p : V) (x : ℝ) (q : V) : ℝ :=
  upperLog (physicalV p) x (physicalV q)

@[expose] noncomputable def VH (p : V) (x : ℝ) (q h : V) : ℝ :=
  if p 1<x then majorantHessianD (physicalV p) x (physicalV q) (physicalV h) else 0

theorem majorantHessianD_smul (p q : Param) (x : ℝ) (h : Param) (t : ℝ) :
    majorantHessianD p x q (t • h)=t^2*majorantHessianD p x q h := by
  unfold majorantHessianD majorantExponentDD majorantExponentD
    majorantLogGapDD majorantLogGapD majorantGapDD majorantGapD
  simp only [Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
  ring

theorem VH_smul (p : V) (x : ℝ) (q h : V) (t : ℝ) :
    VH p x q (t • h)=t^2*VH p x q h := by
  unfold VH
  split_ifs
  · rw [physicalV_smul,majorantHessianD_smul]
  · ring

theorem majorantHessianD_explicit {p : Param} (hp : p∈positiveDomain) {x : ℝ} (hx : p.2.1<x)
    (q h : Param) :
    majorantGapD p x q h = -h.2.1*(1-(5/2)*(1-(x-q.2.1)/cutoff p x)^(3/2:ℝ)) ∧
    majorantGapDD p x q h = h.2.1^2*((15/4)/(cutoff p x)*(1-(x-q.2.1)/cutoff p x)^(1/2:ℝ)) := by
  rw [majorantGapD,majorantGapDD,(smoothGap_hasDerivAt (cutoff_pos hp hx) _).deriv,
    (smoothGap_deriv_hasDerivAt (cutoff_pos hp hx) _).deriv]
  exact ⟨rfl,rfl⟩

theorem measurable_VH {p : V} (hp : p∈vectorAmbient) (q h : V) :
    Measurable (fun x ↦ VH p x q h) := by
  let P := physicalV p
  let Q := physicalV q
  let H := physicalV h
  let gap (x : ℝ) := majorantGap P x Q
  let gd (x : ℝ) := -H.2.1*(1-(5/2)*(1-(x-Q.2.1)/cutoff P x)^(3/2:ℝ))
  let gdd (x : ℝ) := H.2.1^2*((15/4)/(cutoff P x)*(1-(x-Q.2.1)/cutoff P x)^(1/2:ℝ))
  let l (x : ℝ) := Real.log (gap x)-Real.log Q.2.2
  let ld (x : ℝ) := gd x/gap x-H.2.2/Q.2.2
  let ldd (x : ℝ) := gdd x/gap x-(gd x/gap x)^2+(H.2.2/Q.2.2)^2
  let e (x : ℝ) := -Q.1*l x
  let ed (x : ℝ) := -H.1*l x-Q.1*ld x
  let edd (x : ℝ) := -2*H.1*ld x-Q.1*ldd x
  let f (x : ℝ) := -(H.1/Q.1)^2+(H.2.2/Q.2.2)^2-2*H.1*ld x-(1+Q.1)*ldd x-
    Real.exp (e x)*(edd x+(ed x)^2)
  have hf : Measurable f := by
    dsimp [f,e,ed,edd,l,ld,ldd,gd,gdd,gap,majorantGap,smoothGap,cutoff]
    fun_prop
  have he : (fun x ↦ VH p x q h) = fun x ↦ if p 1<x then f x else 0 := by
    funext x
    unfold VH
    split_ifs with hx
    · obtain ⟨hD,hDD⟩ := majorantHessianD_explicit (physicalV_positive.mpr hp) hx Q H
      unfold majorantHessianD majorantExponentDD majorantExponentD majorantExponent
        majorantLogGapDD majorantLogGapD majorantLogGap
      change _=f x
      rw [hD,hDD]
    · rfl
  rw [he]
  exact hf.ite measurableSet_Ioi measurable_const

theorem VH_continuousOn_ambient {p : V} (hp : p∈vectorAmbient) (x : ℝ) :
    ContinuousOn (fun v : V × V ↦ VH p x v.1 v.2)
      (vectorAmbient ×ˢ (univ : Set V)) := by
  by_cases hx : p 1<x
  · intro v hv
    let P := physicalV p
    let c := cutoff P x
    have hc : 0<c := cutoff_pos (physicalV_positive.mpr hp) hx
    have hshape : 0<v.1 0 := hv.1.1
    have hscale : 0<v.1 2 := hv.1.2
    have hgap : 0<majorantGap P x (physicalV v.1) := smoothGap_pos hc _
    let gap (w : V × V) := majorantGap P x (physicalV w.1)
    let gd (w : V × V) := -w.2 1*(1-(5/2)*(1-(x-w.1 1)/c)^(3/2:ℝ))
    let gdd (w : V × V) := (w.2 1)^2*((15/4)/c*(1-(x-w.1 1)/c)^(1/2:ℝ))
    let l (w : V × V) := Real.log (gap w)-Real.log (w.1 2)
    let ld (w : V × V) := gd w/gap w-w.2 2/w.1 2
    let ldd (w : V × V) := gdd w/gap w-(gd w/gap w)^2+(w.2 2/w.1 2)^2
    let f (w : V × V) := -(w.2 0/w.1 0)^2+(w.2 2/w.1 2)^2-2*w.2 0*ld w-(1+w.1 0)*ldd w-
      Real.exp (-w.1 0*l w)*(-2*w.2 0*ld w-w.1 0*ldd w+(-w.2 0*l w-w.1 0*ld w)^2)
    have hcoord (i : Fin 3) : Continuous (fun w : V × V ↦ w.1 i) :=
      (PiLp.continuous_apply 2 _ i).comp continuous_fst
    have hcoord' (i : Fin 3) : Continuous (fun w : V × V ↦ w.2 i) :=
      (PiLp.continuous_apply 2 _ i).comp continuous_snd
    have hgapc : Continuous gap := by
      change Continuous (fun w : V × V ↦ smoothGap c (x-w.1 1))
      exact (smoothGap_contDiff c).continuous.comp (continuous_const.sub (hcoord 1))
    have hgdc : Continuous gd := by
      unfold gd
      fun_prop (disch := norm_num)
    have hgddc : Continuous gdd := by
      unfold gdd
      fun_prop (disch := norm_num)
    have hf : ContinuousAt f v := by
      unfold f l ld ldd
      have h0 : gap v≠0 := hgap.ne'
      have h1 : v.1 0≠0 := hshape.ne'
      have h2 : v.1 2≠0 := hscale.ne'
      fun_prop (disch := assumption)
    have he : (fun w : V × V ↦ VH p x w.1 w.2)=f := by
      funext w
      unfold VH
      rw [ite_eq_left hx]
      obtain ⟨hd,hdd⟩ := majorantHessianD_explicit (physicalV_positive.mpr hp) hx
        (physicalV w.1) (physicalV w.2)
      unfold majorantHessianD majorantExponentDD majorantExponentD majorantExponent
        majorantLogGapDD majorantLogGapD majorantLogGap
      rw [hd,hdd]
      rfl
    rw [he]
    exact hf.continuousWithinAt
  · have he : (fun v : V × V ↦ VH p x v.1 v.2)=fun _ ↦ 0 := by
      funext v
      simp [VH,hx]
    rw [he]
    exact continuousOn_const

theorem VH_mean {p : V} (hp : p∈vectorAmbient) (h : V) :
    (∫ x,VH p x p h ∂law (physicalV p))=
      -⟪op (information (p 0) (p 2)) h,h⟫_ℝ := by
  have he : (∫ x,VH p x p h ∂law (physicalV p))=
      ∫ x,majorantHessianD (physicalV p) x (physicalV p) (physicalV h) ∂law (physicalV p) := by
    apply integral_congr_ae
    filter_upwards [ae_above_threshold (physicalV p)] with x hx
    exact ite_eq_left hx
  rw [he,majorant_mean_hessian (physicalV_positive.mpr hp),physicalV_vector]
  rfl

/-- A common compact-ball envelope in unit directions, with room for
the scale inequality needed by the upper comparison. -/
theorem VH_ambient_envelope {p : V} (hp : p ∈ vectorAmbient) :
    ∃ ρ>0, Metric.closedBall p ρ ⊆ vectorAmbient ∧
      (∀ q∈Metric.closedBall p ρ, p 2/2≤q 2) ∧
      ∃ E : ℝ→ℝ, Integrable E (law (physicalV p)) ∧
      ∀ᵐ x ∂law (physicalV p), ∀ q∈Metric.closedBall p ρ, ∀ h : V, ‖h‖≤1 →
        ‖VH p x q h‖≤E x := by
  have hk : 0 < p 0 := hp.1
  have hs : 0<p 2 := hp.2
  let ρ := min (1/2:ℝ) (min (p 0/2) (p 2/2))
  let m := ρ
  let M := max (p 0) (p 2)+1
  have hρ : 0<ρ := lt_min (by norm_num) (by positivity)
  have hm : 0<m := hρ
  have hM : m≤M := by
    have h0 : m ≤ 1/2 := min_le_left _ _
    have h1 : p 0≤max (p 0) (p 2) := le_max_left _ _
    dsimp [M]
    linarith
  have hbox (q : V) (hq : q∈Metric.closedBall p ρ) :
      q∈vectorAmbient ∧ p 2/2≤q 2 ∧ |q 1-p 1|≤1 ∧ m≤q 0 ∧ q 0≤M ∧ m≤q 2 ∧ q 2≤M := by
    have hb (i : Fin 3) : |q i-p i|≤ρ :=
      (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    have h0 := abs_le.mp (hb 0)
    have h1 := abs_le.mp (hb 1)
    have h2 := abs_le.mp (hb 2)
    have hr2 : ρ ≤ p 2/2 := (min_le_right _ _).trans (min_le_right _ _)
    have hr1 : ρ≤1/2 := min_le_left _ _
    have hm0 : m ≤ p 0/2 := (min_le_right _ _).trans (min_le_left _ _)
    have hm2 : m≤p 2/2 := hr2
    have hM0 : p 0+1≤M := add_le_add_left (le_max_left _ _) 1
    have hM2 : p 2+1≤M := add_le_add_left (le_max_right _ _) 1
    refine ⟨⟨by linarith [h0.1],by linarith [h2.1]⟩,by linarith [h2.1],(hb 1).trans (by linarith),
      by linarith [h0.1],by linarith [h0.2],by linarith [h2.1],by linarith [h2.2]⟩
  obtain ⟨E,hi,hE⟩ := majorantHessian_envelope (physicalV_positive.mpr hp) hm hM zero_le_one
  refine ⟨ρ,hρ,fun q hq ↦ (hbox q hq).1,fun q hq ↦ (hbox q hq).2.1,E,hi,?_⟩
  filter_upwards [hE,ae_above_threshold (physicalV p)] with x hx hx'
  intro q hq h hh
  obtain ⟨_,_,hμ,hkL,hkU,hsL,hsU⟩ := hbox q hq
  have hd (i : Fin 3) : |h i|≤1 := (PiLp.norm_apply_le h i).trans hh
  rw [Real.norm_eq_abs,VH,ite_eq_left (show p 1<x from hx')]
  exact hx (physicalV q) (physicalV h) hμ hkL hkU hsL hsU (hd 0) (hd 1) (hd 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem vector_curvature_ambient {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ vectorAmbient ∧
      (∀ q∈Metric.closedBall p r, p 2/2≤q 2) ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ VH p k q h) n w +
          ⟪op (information (p 0) (p 2)) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  let := law_probability_pos (physicalV_positive.mpr hp)
  obtain ⟨ρ,hρ,hKD,hscale,E,hi,hbound⟩ := VH_ambient_envelope hp
  let K := Metric.closedBall p ρ
  let S := K ×ˢ Metric.closedBall (0:V) 1
  have hS : IsCompact S := (isCompact_closedBall _ _).prod (isCompact_closedBall _ _)
  let : CompactSpace S := isCompact_iff_compactSpace.mp hS
  let : Nonempty S := ⟨⟨(p,0),⟨Metric.mem_closedBall_self hρ.le,Metric.mem_closedBall_self zero_le_one⟩⟩⟩
  let f (k : ℝ) (v : S) := VH p k v.1.1 v.1.2
  have hSD : S ⊆ vectorAmbient ×ˢ (univ : Set V) := fun _ hv ↦ ⟨hKD hv.1,mem_univ _⟩
  have hfc : ∀ k, Continuous (f k) := fun k ↦ ((VH_continuousOn_ambient hp k).mono hSD).domRestrict
  have hfm : ∀ v, Measurable (fun k ↦ f k v) := fun v ↦ measurable_VH hp v.1.1 v.1.2
  have hb : ∀ᵐ k ∂law (physicalV p), ∀ v : S, ‖f k v‖≤E k := by
    filter_upwards [hbound] with x hx
    intro v
    exact hx v.1.1 v.2.1 v.1.2 (by simpa [Metric.mem_closedBall,dist_zero_right] using v.2.2)
  let M (v : S) := ∫ k,f k v ∂law (physicalV p)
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
  have hA : Integrable A (law (physicalV p)) := hi.mono' hm.aestronglyMeasurable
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
    · have hmean : (∫ k,A k ∂law (physicalV p))=B := by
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
        |empiricalMean s (fun k ↦ VH p k q u) n w+
          ⟪op (information (p 0) (p 2)) u,u⟫_ℝ| ≤ ε := by
      let v : S := ⟨(q,u),⟨hqK,by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      let v₀ : S := ⟨(p,u),⟨Metric.mem_closedBall_self hρ.le,
        by simpa [Metric.mem_closedBall,dist_zero_right] using hu⟩⟩
      have hd' : dist v v₀<d := by
        change dist (q,u) (p,u)<d
        rw [Prod.dist_eq,dist_self,max_eq_left (dist_nonneg)]
        exact (Metric.mem_closedBall.mp hq).trans_lt ((min_le_right _ _).trans_lt (by linarith))
      have hm' := hclose hd'
      have hM : M v₀ = -⟪op (information (p 0) (p 2)) u,u⟫_ℝ := VH_mean hp u
      have hD := ContinuousMap.norm_coe_le_norm (D n w) v
      rw [heval] at hD
      change |empiricalMean s (fun k ↦ VH p k q u) n w-M v|≤‖D n w‖ at hD
      rw [Real.dist_eq,hM] at hm'
      rw [sub_neg_eq_add] at hm'
      have htri := abs_add_le (empiricalMean s (fun k ↦ VH p k q u) n w-M v)
        (M v+⟪op (information (p 0) (p 2)) u,u⟫_ℝ)
      have hh := hw.2
      rw [show empiricalMean s (fun k ↦ VH p k q u) n w-M v+
        (M v+⟪op (information (p 0) (p 2)) u,u⟫_ℝ)=empiricalMean s (fun k ↦ VH p k q u) n w+⟪op (information (p 0) (p 2)) u,u⟫_ℝ by ring] at htri
      linarith
    by_cases hh : h=0
    · subst h
      have hz (k : ℝ) : VH p k q 0=0 := by
        simpa using VH_smul p k q (0:V) 0
      simp [hz,empiricalMean]
    · let u := ‖h‖⁻¹ • h
      have hn : 0<‖h‖ := norm_pos_iff.mpr hh
      have hu' : ‖u‖≤1 := by
        unfold u
        rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hn.le),inv_mul_cancel₀ hn.ne']
      have he : h=‖h‖ • u := by unfold u; rw [smul_smul,mul_inv_cancel₀ hn.ne',one_smul]
      have hb' := hu u hu'
      have hmean : empiricalMean s (fun k ↦ VH p k q h) n w =
          ‖h‖^2*empiricalMean s (fun k ↦ VH p k q u) n w := by
        unfold empiricalMean
        rw [show (fun k ↦ VH p k q h) = fun k ↦ ‖h‖^2*VH p k q u by
          funext k; conv_lhs => rw [he]; rw [VH_smul p k q]]
        rw [← Finset.mul_sum]
        simp [smul_eq_mul]
        ring
      have hi : ⟪op (information (p 0) (p 2)) h,h⟫_ℝ =
          ‖h‖^2*⟪op (information (p 0) (p 2)) u,u⟫_ℝ := by
        conv_lhs => rw [he]
        rw [map_smul,real_inner_smul_left,real_inner_smul_right]
        ring
      rw [hmean,hi,← mul_add,abs_mul,abs_of_nonneg (sq_nonneg _)]
      nlinarith [mul_le_mul_of_nonneg_left hb' (sq_nonneg ‖h‖)]

theorem VH_continuousOn {p : V} (hp : p∈vectorDomain) (x : ℝ) :
    ContinuousOn (fun v : V × V ↦ VH p x v.1 v.2)
      (vectorInterior ×ˢ (univ : Set V)) :=
  (VH_continuousOn_ambient (vectorDomain_subset_ambient hp) x).mono
    (fun _ h ↦ ⟨vectorDomain_subset_ambient (vectorInterior_subset h.1), h.2⟩)

private theorem shrink_interior {p : V} (hp : p ∈ vectorInterior) {r : ℝ} (hr : 0 < r) :
    ∃ δ > 0, Metric.closedBall p δ ⊆ vectorInterior ∧
      Metric.closedBall p δ ⊆ Metric.closedBall p r := by
  obtain ⟨a, ha, hs⟩ := Metric.mem_nhds_iff.mp (vectorInterior_open.mem_nhds hp)
  refine ⟨min (a / 2) r, lt_min (half_pos ha) hr, ?_, Metric.closedBall_subset_closedBall
    (min_le_right _ _)⟩
  exact (Metric.closedBall_subset_ball ((min_le_left _ _).trans_lt (half_lt_self ha))).trans hs

theorem VH_local_envelope {p : V} (hp : p∈vectorInterior) :
    ∃ ρ>0, Metric.closedBall p ρ ⊆ vectorInterior ∧
      (∀ q∈Metric.closedBall p ρ, p 2/2≤q 2) ∧
      ∃ E : ℝ→ℝ, Integrable E (law (physicalV p)) ∧
      ∀ᵐ x ∂law (physicalV p), ∀ q∈Metric.closedBall p ρ, ∀ h : V, ‖h‖≤1 →
        ‖VH p x q h‖≤E x := by
  obtain ⟨r, hr, _, hscale, E, hi, hb⟩ :=
    VH_ambient_envelope (vectorDomain_subset_ambient (vectorInterior_subset hp))
  obtain ⟨δ, hδ, hsub, hle⟩ := shrink_interior hp hr
  exact ⟨δ, hδ, hsub, fun q hq ↦ hscale q (hle hq), E, hi,
    hb.mono fun _ hx q hq ↦ hx q (hle hq)⟩

theorem vector_curvature_lln {p : V} (hp : p ∈ vectorInterior)
    (s : IIDSample P (law (physicalV p))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, Metric.closedBall p r ⊆ vectorInterior ∧
      (∀ q∈Metric.closedBall p r, p 2/2≤q 2) ∧
      ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈Metric.closedBall p r, ∀ h : V,
        |empiricalMean s (fun k ↦ VH p k q h) n w +
          ⟪op (information (p 0) (p 2)) h,h⟫_ℝ| ≤ ε*‖h‖^2 := by
  obtain ⟨r, hr, _, hscale, G, hG, hb⟩ :=
    vector_curvature_ambient (vectorDomain_subset_ambient (vectorInterior_subset hp)) s hε
  obtain ⟨δ, hδ, hsub, hle⟩ := shrink_interior hp hr
  exact ⟨δ, hδ, hsub, fun q hq ↦ hscale q (hle hq), G, hG,
    fun n w hw ↦ ⟨(hb n w hw).1, fun q hq ↦ (hb n w hw).2 q (hle hq)⟩⟩

end Asymptotics.Frechet

end
