module

public import Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Endpoint.GEVNuisance
import all Asymptotics.LocScale.Gumbel
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix

namespace Asymptotics.Endpoint.GEV

/-- A convex local criterion uniformly close to its quadratic has its
directional derivative close to the derivative of that quadratic. Unlike
a Taylor theorem for the score, this requires only the likelihood LAN
expansion, and remains valid without a third derivative envelope. -/
theorem heldChord_secant_gradient {D : Set Nuisance} {F : Nuisance → ℝ}
    (hF : ConvexOn ℝ D F) (J : Nuisance →L[ℝ] Nuisance)
    (hJ : ∀ x y, ⟪J x,y⟫ = ⟪J y,x⟫)
    {x v : Nuisance} {g ε t : ℝ} (ht : 0<t)
    (hx : x∈D) (hp : x+t • v∈D) (hm : x-t • v∈D)
    (hder : HasDerivAt (fun u : ℝ ↦ F (x+u • v)) g 0)
    (h0 : |F x-⟪J x,x⟫/2|≤ε)
    (hplus : |F (x+t • v)-⟪J (x+t • v),x+t • v⟫/2|≤ε)
    (hminus : |F (x-t • v)-⟪J (x-t • v),x-t • v⟫/2|≤ε) :
    |g-⟪J x,v⟫| ≤ t*|⟪J v,v⟫|/2+2*ε/t := by
  let A : ℝ →ᵃ[ℝ] Nuisance :=
    { toFun := fun u ↦ x+u • v
      linear := LinearMap.id.smulRight v
      map_vadd' := by intro a b; simp [add_smul]; abel }
  have hc := hF.comp_affineMap A
  have hD0 : (0:ℝ)∈A ⁻¹' D := by simpa [A] using hx
  have hDt : t∈A ⁻¹' D := hp
  have hDm : -t∈A ⁻¹' D := by simpa [A,sub_eq_add_neg] using hm
  have hd : HasDerivAt (F ∘ A) g 0 := hder
  have hi := hc.le_slope_of_hasDerivAt hD0 hDt ht hd
  have hj := hc.slope_le_of_hasDerivAt hDm hD0 (neg_lt_zero.mpr ht) hd
  change g≤slope (F ∘ A) 0 t at hi
  change slope (F ∘ A) (-t) 0≤g at hj
  rw [slope_def_field] at hi hj
  simp only [Function.comp_apply,sub_zero,zero_sub,neg_neg] at hi hj
  have hA (u : ℝ) : A u=x+u • v := rfl
  rw [hA t,hA 0] at hi
  rw [hA 0,hA (-t)] at hj
  simp only [zero_smul,add_zero,neg_smul,← sub_eq_add_neg] at hi hj
  have hI := (le_div_iff₀ ht).mp hi
  have hJ' := (div_le_iff₀ ht).mp hj
  have hqplus : ⟪J (x+t • v),x+t • v⟫/2 =
      ⟪J x,x⟫/2+t*⟪J x,v⟫+t^2/2*⟪J v,v⟫ := by
    simp only [map_add,map_smul,inner_add_left,inner_add_right,real_inner_smul_left,
      real_inner_smul_right,hJ v x]
    ring
  have hqminus : ⟪J (x-t • v),x-t • v⟫/2 =
      ⟪J x,x⟫/2-t*⟪J x,v⟫+t^2/2*⟪J v,v⟫ := by
    simp only [map_sub,map_smul,inner_sub_left,inner_sub_right,real_inner_smul_left,
      real_inner_smul_right,hJ v x]
    ring
  rw [hqplus] at hplus
  rw [hqminus] at hminus
  have hq := mul_le_mul_of_nonneg_left (le_abs_self (⟪J v,v⟫ : ℝ)) (sq_nonneg t)
  apply abs_le.mpr
  constructor
  · apply le_of_mul_le_mul_left _ ht
    have he : t*(t*|⟪J v,v⟫|/2+2*ε/t)=t^2*|⟪J v,v⟫|/2+2*ε := by
      field_simp
    rw [mul_neg,he]
    linarith only [hJ',(abs_le.mp h0).1,(abs_le.mp hminus).2,hq]
  · apply le_of_mul_le_mul_left _ ht
    have he : t*(t*|⟪J v,v⟫|/2+2*ε/t)=t^2*|⟪J v,v⟫|/2+2*ε := by
      field_simp
    rw [he]
    linarith only [hI,(abs_le.mp h0).1,(abs_le.mp hplus).2,hq]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform directional score expansion from a regular concave likelihood's
pointwise LAN property. The direction is fixed, while the local parameter
can be any point in a compact ball, in particular a random constrained
oracle. -/
theorem heldChord_regular_gradient_uniform {X : Type*} [MeasurableSpace X]
    {ν : Measure X} {s : IIDSample P ν} {p : InteriorPoint Nuisance}
    {ℓ : X→Nuisance→ℝ} {S : X→Nuisance} {I : Matrix (Fin 2) (Fin 2) ℝ}
    (H : RegularConcaveLikelihood s p ℓ S I)
    (scoreAt : Nuisance→X→Nuisance)
    (hder : ∀ q∈p.domain,∀ x,HasFDerivAt (ℓ x) (innerSL ℝ (scoreAt q x)) q)
    (R : ℝ) (v : Nuisance) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {ω | ∃ h : Nuisance,‖h‖≤R ∧
      ε≤|⟪normalizedScore s S n ω -
        (Real.sqrt (n:ℝ))⁻¹ • (∑ i ∈ Finset.range n,
          scoreAt (p.truth+(Real.sqrt (n:ℝ))⁻¹ • h) (s.obs i ω)) -
        Matrix.toEuclideanCLM (𝕜:=ℝ) I h,v⟫|}) atTop (𝓝 0) := by
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let T := p.truth
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) I
  let A (n : ℕ) : Nuisance →ᵃ[ℝ] Nuisance :=
    { toFun := fun h ↦ T+(N n)⁻¹ • h
      linear := (N n)⁻¹ • LinearMap.id
      map_vadd' := by intro x y; simp [smul_add,add_left_comm] }
  let D n := A n ⁻¹' p.domain
  let L (n : ℕ) (ω : Ω) := (innerSL ℝ (normalizedScore s S n ω)).toLinearMap
  let F n ω h := (∑ i ∈ Finset.range n,(ℓ (s.obs i ω) T-ℓ (s.obs i ω) (A n h)))+L n ω h
  have hJ (x y : Nuisance) : ⟪J x,y⟫=⟪J y,x⟫ :=
    (information_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : Nuisance) : 0≤⟪J x,x⟫ := by
    by_cases hx : x=0
    · simp [hx]
    rw [real_inner_comm,inner_toEuclideanCLM]
    exact (H.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp x≠0 from fun h ↦ hx (WithLp.ofLp_injective 2 h))).le
  have hq := convex_quadratic J hJ hpos
  have hF (n : ℕ) (ω : Ω) : ConvexOn ℝ (D n) (F n ω) := by
    have hconc (s' : Finset ℕ) : ConcaveOn ℝ (D n)
        (fun h ↦ ∑ i ∈ s',ℓ (s.obs i ω) (A n h)) := by
      classical
      induction s' using Finset.induction_on with
      | empty =>
        have hc := (H.concave (s.obs 0 ω)).comp_affineMap (A n)
        simpa only [Finset.sum_empty] using (concaveOn_const (c:=(0:ℝ)) hc.1)
      | insert i s' hi ih =>
        apply (((H.concave (s.obs i ω)).comp_affineMap (A n)).add ih).congr
        intro q _
        simp only [Pi.add_apply,Function.comp_apply,Finset.sum_insert hi]
    have hL : ConvexOn ℝ (D n) (L n ω : Nuisance→ℝ) := by
      refine ⟨(hconc ∅).1,?_⟩
      intro x hx y hy a b ha hb hab
      simp only [map_add,map_smul,le_refl]
    apply (((hconc (Finset.range n)).neg.add_const
      (∑ i ∈ Finset.range n,ℓ (s.obs i ω) T)).add hL).congr
    intro h _
    simp [F,Finset.sum_add_distrib,Finset.sum_neg_distrib,sub_eq_add_neg,add_comm]
  have hN : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp
    (p.isOpen_domain.mem_nhds p.truth_mem)
  have hdom (K : ℝ) (hK : 0<K) :
      ∀ᶠ n in atTop, Metric.closedBall (0:Nuisance) K ⊆ D n := by
    filter_upwards [hN.eventually (eventually_gt_atTop (K/δ))] with n hn h hh
    have hn0 : 0<N n := (div_pos hK hδ).trans hn
    apply hball
    change T+(N n)⁻¹ • h∈Metric.ball T δ
    rw [Metric.mem_ball,dist_eq_norm,add_sub_cancel_left,norm_smul,
      Real.norm_of_nonneg (inv_nonneg.mpr hn0.le),← div_eq_inv_mul]
    have Hh : ‖h‖≤K := by simpa [Metric.mem_closedBall] using hh
    exact (div_le_div_of_nonneg_right Hh hn0.le).trans_lt
      ((div_lt_iff₀ hn0).mpr (by simpa [mul_comm] using (div_lt_iff₀ hδ).mp hn))
  have hpoint (h : Nuisance) : TendstoInMeasure P (fun n ω ↦ F n ω h)
      atTop (fun _ ↦ ⟪J h,h⟫/2) := H.pointwise h
  let t := min 1 (ε/(2*(|⟪J v,v⟫| +1)))
  have ht : 0<t := lt_min zero_lt_one (div_pos hε (by positivity))
  have ht1 : t≤1 := min_le_left _ _
  have hsmall : t*|⟪J v,v⟫|/2≤ε/4 := by
    have ht' := (le_div_iff₀ (show 0<2*(|⟪J v,v⟫| +1) by positivity)).mp (min_le_right 1 (ε/(2*(|⟪J v,v⟫| +1))))
    nlinarith only [ht',ht,abs_nonneg (⟪J v,v⟫ : ℝ)]
  let K := max 0 R+‖v‖+1
  have hK : 0<K := by dsimp [K]; positivity
  let e := ε*t/8
  have he : 0<e := by dsimp [e]; positivity
  have hu := convex_uniform_in_probability (D:=univ) isOpen_univ
    (Dₙ:=D) (fun x _ ↦ by
      filter_upwards [hdom (‖x‖+1) (by positivity)] with n hn
      apply hn; simp [Metric.mem_closedBall])
    hq hF (fun h _ ↦ hpoint h) (K:=Metric.closedBall (0:Nuisance) K)
    (isCompact_closedBall _ _) (subset_univ _) he
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hdom K hK] with n hn
  apply measure_mono
  rintro ω ⟨h,hh,hbad⟩
  by_contra hgood
  have hgood' (q : Nuisance) (hq : q ∈ Metric.closedBall (0:Nuisance) K) : |F n ω q-⟪J q,q⟫/2|<e :=
    lt_of_not_ge fun hbad ↦ hgood ⟨q,hq,hbad⟩
  have hnorm (u : ℝ) (hu : |u|≤1) : h+u • v∈Metric.closedBall (0:Nuisance) K := by
    rw [Metric.mem_closedBall,dist_zero_right]
    calc
      _ ≤ ‖h‖+‖u • v‖ := norm_add_le _ _
      _ ≤ K := by
        rw [norm_smul,Real.norm_eq_abs]
        dsimp [K]
        linarith only [hh,le_max_right (0:ℝ) R,mul_le_mul_of_nonneg_right hu (norm_nonneg v)]
  have h0 : h∈Metric.closedBall (0:Nuisance) K := by simpa using hnorm 0 (by norm_num)
  have hplus := hnorm t (by simpa [abs_of_pos ht] using ht1)
  have hminus : h-t • v∈Metric.closedBall (0:Nuisance) K := by
    simpa only [neg_smul,← sub_eq_add_neg] using hnorm (-t) (by simpa [abs_of_pos ht] using ht1)
  let q := A n h
  have hqmem : q∈p.domain := hn h0
  have hderF : HasDerivAt (fun u : ℝ ↦ F n ω (h+u • v))
      (⟪normalizedScore s S n ω - (N n)⁻¹ •
        (∑ i ∈ Finset.range n,scoreAt q (s.obs i ω)),v⟫) 0 := by
    have hpath : HasDerivAt (fun u : ℝ ↦ A n (h+u • v)) ((N n)⁻¹ • v) 0 := by
      have hA (u : ℝ) : A n (h+u • v)=q+u • ((N n)⁻¹ • v) := by
        change T+(N n)⁻¹ • (h+u • v)=(T+(N n)⁻¹ • h)+u • ((N n)⁻¹ • v)
        module
      simpa only [hA,id_eq,one_smul] using (((hasDerivAt_id (0:ℝ)).smul_const ((N n)⁻¹ • v)).const_add q)
    have hq0 : A n (h+(0:ℝ) • v)=q := by simp [q]
    have hs (i : ℕ) : HasDerivAt (fun u : ℝ ↦ ℓ (s.obs i ω) (A n (h+u • v)))
        ⟪scoreAt q (s.obs i ω),(N n)⁻¹ • v⟫ 0 := by
      have hd := hder q hqmem (s.obs i ω)
      rw [← hq0] at hd
      convert hd.comp_hasDerivAt 0 hpath using 1 <;> try rfl
      rw [hq0]
      rfl
    have hsum := HasDerivAt.fun_sum (fun i (_ : i∈Finset.range n) ↦
      (hs i).const_sub (ℓ (s.obs i ω) T))
    have hlin : HasDerivAt (fun u : ℝ ↦ L n ω (h+u • v))
        ⟪normalizedScore s S n ω,v⟫ 0 := by
      have hp : HasDerivAt (fun u : ℝ ↦ h+u • v) v 0 := by
        simpa only [id_eq,one_smul] using ((hasDerivAt_id (0:ℝ)).smul_const v).const_add h
      convert (innerSL ℝ (normalizedScore s S n ω)).hasFDerivAt.comp_hasDerivAt 0 hp using 1 <;> rfl
    convert hsum.add hlin using 1
    · simp only [inner_sub_left,real_inner_smul_left,sum_inner,real_inner_smul_right,Finset.sum_neg_distrib,← Finset.mul_sum]
      ring
  have hder0 : HasDerivAt (fun u : ℝ ↦ F n ω (h+u • v))
      (⟪normalizedScore s S n ω - (N n)⁻¹ •
        (∑ i ∈ Finset.range n,scoreAt q (s.obs i ω)),v⟫) 0 := hderF
  have Hbound := heldChord_secant_gradient (hF n ω) J hJ ht
    (hn h0) (hn hplus) (hn hminus) hder0
    (le_of_lt (hgood' h h0)) (le_of_lt (hgood' _ hplus)) (le_of_lt (hgood' _ hminus))
  have hE : 2*e/t=ε/4 := by dsimp [e]; field_simp; norm_num
  rw [hE] at Hbound
  change ε≤|⟪normalizedScore s S n ω - (N n)⁻¹ •
    (∑ i ∈ Finset.range n,scoreAt q (s.obs i ω)) - J h,v⟫| at hbad
  rw [inner_sub_left] at hbad
  linarith only [hbad,Hbound,hsmall,hε]


/-- Gumbel source regularity at the known negative-GEV endpoint. -/
theorem heldChord_source_regular {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) :
    RegularConcaveLikelihood (latentSample ha hα s)
      (LocScale.sourcePoint (LocScale.toSource (latentTruth a α))
        (LocScale.toSource_mapsTo (latentTruth_mem ha hα)))
      (LocScale.sourceLogDensity Gumbel.loss)
      (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)))
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) := by
  let p := latentTruth a α
  have hp : p∈LocScale.domain := latentTruth_mem ha hα
  let := Gumbel.isProbabilityMeasure_law hp
  have h := LocScale.scoreMoments_and_curvature Gumbel.contDiff_loss hp
    Gumbel.integrable_score_weight (fun z ↦ by rw [Gumbel.second_deriv]; positivity)
    (by rw [Gumbel.second_deriv]; positivity)
  exact LocScale.regular_of_local_second_deriv hp Gumbel.contDiff_loss Gumbel.convex_loss
    (latentSample ha hα s) h.1 (δ:=Gumbel.radius p)
    (fun v ↦ by unfold Gumbel.radius; positivity) (Gumbel.envelope_memLp hp)
    (Gumbel.segment_bound hp) h.2

noncomputable def heldChordSourceTangent (a α v : ℝ) : Nuisance :=
  !₂[1,-α/a*v-Real.log a]

noncomputable def heldChordLogSource (w β : ℝ) : Nuisance := !₂[β,-β*w]

theorem heldChordLogSource_truth {a α : ℝ} (ha : 0<a) (hα : 1<α) :
    heldChordLogSource (Real.log a) α=LocScale.toSource (latentTruth a α) := by
  rw [latentTruth_eq ha hα]
  ext i
  fin_cases i
  · exact (inv_inv α).symm
  · change -α*Real.log a=(-Real.log a)/α⁻¹
    rw [div_inv_eq_mul]
    ring

/-- Exact score identity for every positive distance in the log nuisance
chart, with the direction pushed to the known-endpoint Gumbel source. -/
theorem heldChordLogSource_score {d w β y z : ℝ} (hd : 0<d) (hβ : 0<β) :
    nuisanceScoreLog d (0,w,β) y z =
      ⟪LocScale.sourceScore Gumbel.loss (heldChordLogSource w β) (-Real.log d),
        (!₂[z,-β*y-w*z] : Nuisance)⟫ := by
  unfold nuisanceScoreLog heldChordLogSource LocScale.sourceScore
  simp only [zero_add,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,
    Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,Gumbel.deriv_loss,
    starRingEnd_apply,star_trivial]
  have he : -(β * -Real.log d - -β*w) = β*(Real.log d-w) := by ring
  rw [he]
  rw [div_eq_mul_inv]
  ring

/-- Projection of the source score at the truth equals the physical
held-coordinate score. -/
theorem heldChordSource_score {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ)
    (s : IIDSample P (distanceLaw a α)) (n : ℕ) :
    ∀ᵐ ω ∂P,
      v*normalizedScore s (nuisanceScore a α) n ω 0+
      normalizedScore s (nuisanceScore a α) n ω 1 =
      ⟪normalizedScore (latentSample ha hα s)
          (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α))) n ω,
        heldChordSourceTangent a α v⟫ := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun d ↦ 0<d) (by fun_prop)).mpr
      (edgeLaw ha (show 0<α by linarith)).distance_pos
  filter_upwards [hsupp] with ω hw
  let t : Nuisance := !₂[v,1]
  have h (i : ℕ) : ⟪nuisanceScore a α (s.obs i ω),t⟫ =
      ⟪LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α))
        ((latentSample ha hα s).obs i ω),heldChordSourceTangent a α v⟫ := by
    have H := nuisance_projection ha hα (-Real.log (s.obs i ω)) t
    rw [neg_neg,Real.exp_log (hw i)] at H
    have he : (!₂[t 1,-α/a*t 0-Real.log a*t 1] : Nuisance)=heldChordSourceTangent a α v := by
      ext i; fin_cases i <;> simp [t,heldChordSourceTangent]
    rw [he] at H
    exact H
  have h' : ⟪normalizedScore s (nuisanceScore a α) n ω,t⟫ =
      ⟪normalizedScore (latentSample ha hα s)
          (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α))) n ω,
        heldChordSourceTangent a α v⟫ := by
    unfold normalizedScore
    simp only [real_inner_smul_left,sum_inner,h]
  rw [← h']
  simp [t,PiLp.inner_apply,Fin.sum_univ_two,RCLike.inner_apply,mul_comm]

/-- The two information quadratic forms agree on the reported-coordinate
tangent, a direct consequence of the exact score projection. -/
theorem heldChordSource_information {a α : ℝ} (ha : 0<a) (hα : 1<α) (v : ℝ) :
    ⟪Matrix.toEuclideanCLM (𝕜:=ℝ)
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) (heldChordSourceTangent a α v),
      heldChordSourceTangent a α v⟫ = heldChordInformation a α v := by
  let t : Nuisance := !₂[v,1]
  let W := heldChordSourceTangent a α v
  let J := LocScale.sourceInformation Gumbel.loss (latentTruth a α)
  -- use the score second-moment identity in both charts
  change ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) J W,W⟫=heldChordInformation a α v
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  unfold heldChordInformation
  rw [nuisance_information_map ha hα]
  have hW : (scoreMap a α)ᵀ *ᵥ heldChordTangent v = WithLp.ofLp W := by
    ext i
    fin_cases i <;>
      simp [scoreMap,heldChordTangent,W,heldChordSourceTangent,Matrix.mulVec,dotProduct,Fin.sum_univ_two] <;> ring
  rw [← hW,← Matrix.mulVec_mulVec]
  rw [dotProduct_comm ((scoreMap a α)ᵀ *ᵥ heldChordTangent v),Matrix.dotProduct_transpose_mulVec]
  rw [Matrix.mulVec_mulVec]


/-- Held-coordinate tangent approximation in the concave Gumbel source
chart, measured by the exact nonlinear remainder. -/
theorem heldChord_location_source_error {a e β α : ℝ} (ha : 0<a)
    (he : |e|≤a/2) (hβ : 0<β) :
    ‖heldChordLogSource (Real.log (a+e)) β-heldChordLogSource (Real.log a) α-
      (β-α) • heldChordSourceTangent a α 0‖ ≤ 2*β*|e|/a := by
  have ha' : 0<a+e := by linarith [(abs_le.mp he).1]
  have hlog := heldChord_log_remainder ha ha'
  have hlog' : |Real.log (a+e)-Real.log a|≤2*|e|/a := by
    have h₁ := Real.log_le_sub_one_of_pos (div_pos ha' ha)
    have h₂ := Real.log_le_sub_one_of_pos (div_pos ha ha')
    rw [Real.log_div ha'.ne' ha.ne'] at h₁
    rw [Real.log_div ha.ne' ha'.ne'] at h₂
    apply abs_le.mpr
    constructor
    · have h : a/ (a+e)-1 ≤ 2*|e|/a := by
        apply (le_div_iff₀ ha).mpr
        have hdiff : (a/(a+e)-1)*a = (-e/(a+e))*a := by field_simp; ring
        rw [hdiff]
        have hh : (-e/(a+e))*a≤2*|e| := by
          rw [div_mul_eq_mul_div]
          apply (div_le_iff₀ ha').mpr
          have hlow : a/2≤a+e := by linarith [(abs_le.mp he).1]
          nlinarith only [mul_le_mul_of_nonneg_left hlow (abs_nonneg e),
            mul_le_mul_of_nonneg_right (neg_le_abs e) ha.le]
        exact hh
      linarith only [h,h₂]
    · have h : (a+e)/a-1≤2*|e|/a := by
        rw [add_div,div_self ha.ne']
        apply (le_div_iff₀ ha).mpr
        have h₀ := (div_mul_cancel₀ e ha.ne')
        nlinarith only [h₀,le_abs_self e,abs_nonneg e]
      linarith only [h,h₁]
  have hvec : heldChordLogSource (Real.log (a+e)) β-heldChordLogSource (Real.log a) α-
      (β-α) • heldChordSourceTangent a α 0 =
      EuclideanSpace.single 1 (-β*(Real.log (a+e)-Real.log a)) := by
    ext i
    fin_cases i <;>
      simp [heldChordLogSource,heldChordSourceTangent,EuclideanSpace.single] <;> ring
  rw [hvec,EuclideanSpace.single,PiLp.norm_single,Real.norm_eq_abs,abs_mul,abs_of_nonpos (by linarith : -β≤0),neg_neg]
  exact (mul_le_mul_of_nonneg_left hlog' hβ.le).trans_eq (by ring)

theorem heldChord_scale_source_error {a α β : ℝ} (ha : 0<a) (hα : 0<α) (hβ : 0<β) :
    ‖heldChordLogSource (Real.log ((a/α)*β)) β-heldChordLogSource (Real.log a) α-
      (β-α) • heldChordSourceTangent a α (a/α)‖ ≤ (β-α)^2/α := by
  have hlog : Real.log (a/α*β)-Real.log a=Real.log β-Real.log α := by
    rw [Real.log_mul (div_pos ha hα).ne' hβ.ne',Real.log_div ha.ne' hα.ne']
    ring
  have hW : -α/a*(a/α)=-1 := by field_simp
  have hvec : heldChordLogSource (Real.log ((a/α)*β)) β-heldChordLogSource (Real.log a) α-
      (β-α) • heldChordSourceTangent a α (a/α) =
      EuclideanSpace.single 1 (β*(Real.log α-Real.log β-(α-β)/β)) := by
    ext i
    fin_cases i
    · simp [heldChordLogSource,heldChordSourceTangent,EuclideanSpace.single]
    · simp [heldChordLogSource,heldChordSourceTangent,EuclideanSpace.single,hW]
      have he : β*((α-β)/β)=α-β := by field_simp
      have hmul := congrArg (fun t : ℝ ↦ β*t) hlog
      nlinarith only [he,hmul]
  rw [hvec,EuclideanSpace.single,PiLp.norm_single,Real.norm_eq_abs,abs_mul,abs_of_pos hβ]
  have H := mul_le_mul_of_nonneg_left (heldChord_log_remainder hβ hα) hβ.le
  refine H.trans_eq ?_
  field_simp
  ring

/-- Residual of a projected score after subtracting its information
linearization; it is small whenever the source displacement approximates
the projected tangent. -/
theorem heldChord_source_residual {a α v θ ε : ℝ} (ha : 0<a) (hα : 1<α)
    (U G h : Nuisance)
    (hθ : ⟪U,heldChordSourceTangent a α v⟫=heldChordInformation a α v*θ)
    (hgrad : |⟪U-G-Matrix.toEuclideanCLM (𝕜:=ℝ)
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) h,
      heldChordSourceTangent a α v⟫|≤ε) :
    |⟪G,heldChordSourceTangent a α v⟫| ≤ ε+
      ‖Matrix.toEuclideanCLM (𝕜:=ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))‖*
        ‖h-θ • heldChordSourceTangent a α v‖*‖heldChordSourceTangent a α v‖ := by
  let W := heldChordSourceTangent a α v
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))
  have hJ : ⟪J W,W⟫=heldChordInformation a α v := heldChordSource_information ha hα v
  change ⟪U,W⟫=heldChordInformation a α v*θ at hθ
  have he : ⟪G,W⟫ = -⟪U-G-J h,W⟫-⟪J (h-θ • W),W⟫ := by
    simp only [map_sub,map_smul,inner_sub_left,real_inner_smul_left]
    rw [hθ,hJ]
    ring
  rw [he]
  calc
    _ ≤ |⟪U-G-J h,W⟫| +|⟪J (h-θ • W),W⟫| := by
      rw [show -⟪U-G-J h,W⟫-⟪J (h-θ • W),W⟫ =
        -(⟪U-G-J h,W⟫+⟪J (h-θ • W),W⟫) by ring,abs_neg]
      exact abs_add_le _ _
    _ ≤ _ := add_le_add hgrad
      ((abs_real_inner_le_norm _ _).trans
        (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg W)))

theorem heldChord_cross_residual_bound {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+d i)
    (hS : ∀ q ∈ K,
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
        |Real.log (q.1+d i)-q.2.1|) ≤ C*(n:ℝ))
    (b w0 β0 wv βv : ℝ) (hb : (b,w0,β0) ∈ K) (hv : (0,wv,βv) ∈ K)
    (hh : (b,wv,βv) ∈ K)
    (hV0 : ∑ i ∈ Finset.range n,(d i)⁻¹ ≤ C0*(n:ℝ))
    (hE : ∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,w0,β0) = 0)
    (p : Param) :
    |(∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0) -
      (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) p.2.1 p.2.2)| ≤
      (C0+3*C/γ+13*C)*(n:ℝ)*
      (|p.1| *(|wv-w0| +|βv-β0|)+|b| *(|p.2.1| +|p.2.2|)) := by
  let L := C0+3*C/γ+13*C
  have hL : 0 ≤ L := by dsimp [L]; positivity
  have hVb := reciprocal_sum_at_stationary_below_three d (b,w0,β0) hγ (hfeas _ hb).1.1 (hfeas _ hb).1.2 hC
    (hfeas _ hb).2 (hS _ hb).1 hE
  have hbfeas : ∀ i < n, 0 < b+d i := (hfeas _ hb).2
  have h0feas : ∀ i < n, 0 < d i := fun i hi ↦ by simpa using (hfeas _ hv).2 i hi
  have hV (e : ℝ) (he : min 0 b ≤ e) :
      ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ (C0+3*C/γ)*(n:ℝ) := by
    have he' : 0 ≤ e ∨ b ≤ e := by
      rcases min_cases (0:ℝ) b with h|h
      · left; linarith only [he,h.1]
      · right; linarith only [he,h.1]
    rcases he' with he'|he'
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := h0feas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (add_pos_of_nonneg_of_pos he' hd) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg (show 0 ≤ 3*C/γ by positivity) (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hV0,hx]
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(b+d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := hbfeas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (by linarith only [he',hd]) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg hC0 (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hVb,hx]
  have hcross (q : Param) (hq : q ∈ K) (he : min 0 b ≤ q.1) (y z : ℝ) :
      |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ L*(n:ℝ)*(|y| +|z|) := by
    have hh := crossScore_sum_bound_below_three d q (by linarith [(hfeas q hq).1.1]) (hfeas q hq).1.2 (hfeas q hq).2 y z
    dsimp only at hh
    refine hh.trans (mul_le_mul_of_nonneg_right ?_ (by positivity))
    have hV := hV q.1 he
    have hS := hS q hq
    dsimp [L]
    linarith only [hV,hS.1,hS.2]
  have hpath1 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (b,w0+t*(wv-w0),β0+t*(βv-β0)) ∈ K := by
    have he : (b,w0+t*(wv-w0),β0+t*(βv-β0)) = (1-t) • (b,w0,β0)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hb hh (by linarith [ht.2]) ht.1 (by ring)
  have hpath2 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (t*b,wv,βv) ∈ K := by
    have he : (t*b,wv,βv) = (1-t) • (0,wv,βv)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hv hh (by linarith [ht.2]) ht.1 (by ring)
  have hE' := endpointScore_diff_bound d (b,w0,β0) (wv-w0) (βv-β0)
    (L*(n:ℝ)*(|wv-w0| +|βv-β0|)) hbfeas
    (fun t ht ↦ hcross _ (hpath1 t ht) (min_le_right _ _) _ _)
  simp only [add_sub_cancel, add_sub_cancel_left, hE, sub_zero] at hE'
  have hE'' : |∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)| ≤ L*(n:ℝ)*(|wv-w0| +|βv-β0|) := by
    have hew : w0+(wv-w0)=wv := by ring
    have heb : β0+(βv-β0)=βv := by ring
    simpa only [hew,heb,hE,sub_zero] using hE'
  have hN' := nuisanceScore_diff_bound d (0,wv,βv) b p.2.1 p.2.2
    (L*(n:ℝ)*(|p.2.1| +|p.2.2|))
    (fun t ht i hi ↦ by simpa only [zero_add] using (hfeas _ (hpath2 t ht)).2 i hi)
    (fun t ht ↦ by
      have he : min 0 b ≤ t*b := by
        by_cases hb' : 0 ≤ b
        · rw [min_eq_left hb']; exact mul_nonneg ht.1 hb'
        · rw [min_eq_right (le_of_not_ge hb')]
          have hh := mul_le_mul_of_nonpos_right ht.2 (le_of_not_ge hb')
          linarith only [hh]
      simpa only [zero_add] using hcross _ (hpath2 t ht) he p.2.1 p.2.2)
  simp only [zero_add] at hN'
  rw [show (∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0) =
      p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv))+
      ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2 by
      simp only [lineScore_zero,Finset.sum_add_distrib,← Finset.mul_sum]]
  rw [add_sub_assoc]
  calc
    _ ≤ |p.1| *|∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)| +
        |(∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2)-
          (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) p.2.1 p.2.2)| := by
      simpa only [abs_mul] using abs_add_le
        (p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)))
        ((∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2)-
          (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) p.2.1 p.2.2))
    _ ≤ |p.1| *(L*(n:ℝ)*(|wv-w0| +|βv-β0|))+|b| *(L*(n:ℝ)*(|p.2.1| +|p.2.2|)) :=
      add_le_add (mul_le_mul_of_nonneg_left hE'' (abs_nonneg _)) hN'
    _ = _ := by unfold L; ring



/-- Exact source-coordinate expression for the nuisance score on a chord. -/
theorem heldChordLogSource_sum {n : ℕ} (d : ℕ→ℝ) (hd : ∀ i<n,0<d i)
    {w β : ℝ} (hβ : 0<β) (v a α : ℝ) (p : Param) :
    (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,w,β) p.2.1 p.2.2) =
      p.2.2*⟪∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
        (heldChordLogSource w β) (-Real.log (d i)),heldChordSourceTangent a α v⟫ +
      (α/a*v*p.2.2-β*p.2.1-(w-Real.log a)*p.2.2)*
        (∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
          (heldChordLogSource w β) (-Real.log (d i))) 1 := by
  let Z (i : ℕ) := LocScale.sourceScore Gumbel.loss (heldChordLogSource w β) (-Real.log (d i))
  have he : (!₂[p.2.2,-β*p.2.1-w*p.2.2] : Nuisance) =
      p.2.2 • heldChordSourceTangent a α v+
      EuclideanSpace.single 1 (α/a*v*p.2.2-β*p.2.1-(w-Real.log a)*p.2.2) := by
    ext j
    fin_cases j <;> simp [heldChordSourceTangent,EuclideanSpace.single] <;> ring
  calc
    _ = ∑ i ∈ Finset.range n,⟪Z i,(!₂[p.2.2,-β*p.2.1-w*p.2.2] : Nuisance)⟫ := by
      apply Finset.sum_congr rfl
      intro i hi
      exact heldChordLogSource_score (hd i (Finset.mem_range.mp hi)) hβ
    _ = _ := by
      rw [← sum_inner,he,inner_add_right,real_inner_smul_right,EuclideanSpace.inner_single_right]
      simp [Z,starRingEnd_apply,star_trivial,mul_comm]

/-- Elementary bound on the logarithmic secant when both arguments are
bounded away from zero. -/
theorem heldChord_log_lipschitz {x y c : ℝ} (hc : 0<c) (hx : c≤x) (hy : c≤y) :
    |Real.log x-Real.log y|≤|x-y|/c := by
  have hx0 : 0<x := hc.trans_le hx
  have hy0 : 0<y := hc.trans_le hy
  have h1 := Real.log_le_sub_one_of_pos (div_pos hx0 hy0)
  have h2 := Real.log_le_sub_one_of_pos (div_pos hy0 hx0)
  rw [Real.log_div hx0.ne' hy0.ne',show x/y-1=(x-y)/y by field_simp] at h1
  rw [Real.log_div hy0.ne' hx0.ne',show y/x-1=(y-x)/x by field_simp] at h2
  have hA : (x-y)/y≤|x-y|/c :=
    (div_le_div_of_nonneg_right (le_abs_self _) hy0.le).trans
      (div_le_div_of_nonneg_left (abs_nonneg _) hc hy)
  have hB : (y-x)/x≤|x-y|/c := by
    rw [← abs_sub_comm]
    exact (div_le_div_of_nonneg_right (le_abs_self _) hx0.le).trans
      (div_le_div_of_nonneg_left (abs_nonneg _) hc hx)
  exact abs_le.mpr ⟨by linarith [hB],h1.trans hA⟩

/-- On the reported-location hold the log-scale chord is controlled
by the endpoint chord, not the slower shape direction. -/
theorem heldLocation_chord_log_bound {a e E β B t : ℝ} (ha : 0<a)
    (he : a/2≤a+e) (hE : a/2≤a+E) (ht : 0≤t) :
    |(t • (heldLocationCandidate a E B-heldLocationCandidate a e β)).2.1|≤
      (2/a)*|(t • (heldLocationCandidate a E B-heldLocationCandidate a e β)).1| := by
  have H := heldChord_log_lipschitz (half_pos ha) hE he
  change |t*(Real.log (a+E)-Real.log (a+e))|≤(2/a)*|t*(E-e)|
  rw [abs_mul,abs_mul,abs_of_nonneg ht]
  have heq : a+E-(a+e)=E-e := by ring
  rw [heq] at H
  exact (mul_le_mul_of_nonneg_left H ht).trans_eq (by field_simp <;> ring)

/-- On the reported-scale hold the coefficient of the source score normal
to the true tangent is a second-order secant remainder. -/
theorem heldScale_chord_normal_bound {a α e E β B t : ℝ} (ha : 0<a)
    (hα : 0<α) (hβ : 0<β) (hB : 0<B) (ht : 0≤t) :
    |β*(t • (heldScaleCandidate a α E B-heldScaleCandidate a α e β)).2.1-
      (t • (heldScaleCandidate a α E B-heldScaleCandidate a α e β)).2.2|≤
      (|B-β|/B)*|(t • (heldScaleCandidate a α E B-heldScaleCandidate a α e β)).2.2| := by
  have H := heldScaleCandidate_chord (e:=e) (e':=E) ha hα hβ hB
  change |Real.log (a/α*B)-Real.log (a/α*β)-(B-β)/β|≤_ at H
  change |β*(t*(Real.log (a/α*B)-Real.log (a/α*β)))-t*(B-β)|≤
      (|B-β|/B)*|t*(B-β)|
  rw [show β*(t*(Real.log (a/α*B)-Real.log (a/α*β)))-t*(B-β)=
    (β*t)*(Real.log (a/α*B)-Real.log (a/α*β)-(B-β)/β) by field_simp <;> ring]
  rw [abs_mul,abs_of_nonneg (mul_nonneg hβ.le ht),abs_mul,abs_of_nonneg ht]
  exact (mul_le_mul_of_nonneg_left H (mul_nonneg hβ.le ht)).trans_eq (by rw [← sq_abs]; field_simp <;> ring)


noncomputable def heldChordV (a α : ℝ) (scaleHeld : Bool) : ℝ :=
  if scaleHeld then a/α else 0

noncomputable def heldChordDomain (a α : ℝ) (scaleHeld : Bool) : Set Param :=
  if scaleHeld then heldScaleDomain a α else heldLocationDomain a

noncomputable def heldChordCandidate (a α : ℝ) (scaleHeld : Bool) (e β : ℝ) : Param :=
  if scaleHeld then heldScaleCandidate a α e β else heldLocationCandidate a e β

theorem heldChordCandidate_fst (a α : ℝ) (s : Bool) (e β : ℝ) :
    (heldChordCandidate a α s e β).1=e := by cases s <;> rfl

theorem heldChordCandidate_shape (a α : ℝ) (s : Bool) (e β : ℝ) :
    (heldChordCandidate a α s e β).2.2=β := by cases s <;> rfl

theorem heldChordCandidate_feasible {a α e β : ℝ} (ha : 0<a) (hα : 0<α)
    (he : 0<a+e) (hβ : 1<β) (hold : Bool) :
    logUnchart (heldChordCandidate a α hold e β)∈heldChordDomain a α hold := by
  cases hold
  · exact heldLocationCandidate_feasible he hβ
  · exact heldScaleCandidate_feasible ha hα hβ

theorem heldChord_chart_candidate {a α : ℝ} (ha : 0<a) (hα : 0<α)
    (hold : Bool) {p : Param} (hp : p∈heldChordDomain a α hold)
    (hξ : p.2.2<0) :
    logChart p=heldChordCandidate a α hold (logChart p).1 (logChart p).2.2 := by
  cases hold
  · change p∈heldLocationDomain a at hp
    have he : a+(chart p).1=(chart p).2.1 := by
      unfold chart
      have hp2 : p.1= -a := hp.2
      rw [hp2]
      ring
    unfold heldChordCandidate heldLocationCandidate logChart
    simp only [Bool.false_eq_true,ite_false,Prod.fst,Prod.snd,he]
  · change p∈heldScaleDomain a α at hp
    have he : a/α*(chart p).2.2=(chart p).2.1 := by
      unfold chart
      have hp2 : p.2.1=a/α := hp.2
      rw [hp2]
      ring
    unfold heldChordCandidate heldScaleCandidate logChart
    simp only [Bool.true_eq,ite_true,Prod.fst,Prod.snd,he]

noncomputable def heldChordSourceU {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) : ℕ→Ω→Nuisance :=
  normalizedScore (latentSample ha hα s)
    (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)))

theorem heldChordSourceU_tight {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) :
    BoundedInProbability P (heldChordSourceU ha hα s) := by
  let I := LocScale.sourceInformation Gumbel.loss (latentTruth a α)
  let op := Matrix.toEuclideanCLM (𝕜:=ℝ) I
  have H := latent_score_moments ha hα
  have Hlim := (H.inverse_information_clt (latentSample ha hα s)).continuous_comp op.continuous
  have he (x : Nuisance) : op (Matrix.toEuclideanCLM (𝕜:=ℝ) I⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _
      ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit),map_one]
    rfl
  apply boundedInProbability_of_limit (Z:=op) (Q:=multivariateGaussian 0 I⁻¹)
  exact Hlim.congr (fun n ↦ ae_of_all _ fun ω ↦ he _) (ae_of_all _ fun _ ↦ rfl)

noncomputable def heldChordTheta {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (hold : Bool) (n : ℕ) (ω : Ω) : ℝ :=
  ⟪heldChordSourceU ha hα s n ω,heldChordSourceTangent a α (heldChordV a α hold)⟫ /
    heldChordInformation a α (heldChordV a α hold)

theorem heldChordTheta_tight {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (hold : Bool) :
    BoundedInProbability P (heldChordTheta ha hα s hold) := by
  let W := heldChordSourceTangent a α (heldChordV a α hold)
  let J := heldChordInformation a α (heldChordV a α hold)
  have hJ : 0<J := heldChordInformation_pos ha hα _
  intro η hη
  obtain ⟨R,hR,hRtail⟩ := heldChordSourceU_tight ha hα s η hη
  refine ⟨R*‖W‖/J,by positivity,?_⟩
  filter_upwards [hRtail] with n ht
  apply (measure_mono (t:={ω | R<‖heldChordSourceU ha hα s n ω‖}) ?_).trans_lt ht
  intro ω hw
  by_contra H
  have H' : ‖heldChordSourceU ha hα s n ω‖≤R := le_of_not_gt H
  have hθ : |heldChordTheta ha hα s hold n ω|≤R*‖W‖/J := by
    unfold heldChordTheta
    change |⟪heldChordSourceU ha hα s n ω,W⟫/J|≤_
    rw [abs_div,abs_of_pos hJ]
    exact div_le_div_of_nonneg_right ((abs_real_inner_le_norm _ _).trans
      (mul_le_mul_of_nonneg_right H' (norm_nonneg W))) hJ.le
  exact not_lt_of_ge hθ (by simpa [Real.norm_eq_abs] using hw)

noncomputable def heldChordOracle {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hold : Bool) (n : ℕ) (ω : Ω) : Param :=
  heldChordCandidate a α hold (b.estimate n ω)
    (α+(Real.sqrt (n:ℝ))⁻¹*heldChordTheta ha hα s hold n ω)

theorem heldChordSourceU_measurable {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (n : ℕ) :
    AEMeasurable (heldChordSourceU ha hα s n) P := by
  unfold heldChordSourceU normalizedScore
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
    (latent_score_moments ha hα).measurable_score.comp_aemeasurable
      ((latentSample ha hα s).law i).aemeasurable).const_smul ((Real.sqrt (n:ℝ))⁻¹)

theorem heldChordTheta_measurable {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (hold : Bool) (n : ℕ) :
    AEMeasurable (heldChordTheta ha hα s hold n) P := by
  unfold heldChordTheta
  exact ((heldChordSourceU_measurable ha hα s n).inner aemeasurable_const).div_const _

theorem heldChordOracle_measurable {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (hold : Bool) (n : ℕ) : AEMeasurable (heldChordOracle ha hα s b hold n) P := by
  have hb : AEMeasurable (b.estimate n) P := (b.measurable_estimate n).aemeasurable
  have hθ := heldChordTheta_measurable ha hα s hold n
  have hβ := (hθ.const_mul (Real.sqrt (n:ℝ))⁻¹).const_add α
  cases hold
  · change AEMeasurable (fun ω ↦
      (b.estimate n ω,Real.log (a+b.estimate n ω),
        α+(Real.sqrt (n:ℝ))⁻¹*heldChordTheta ha hα s false n ω)) P
    exact hb.prodMk ((hb.const_add a).log.prodMk hβ)
  · change AEMeasurable (fun ω ↦ (b.estimate n ω,
      Real.log ((a/α)*(α+(Real.sqrt (n:ℝ))⁻¹*heldChordTheta ha hα s true n ω)),
        α+(Real.sqrt (n:ℝ))⁻¹*heldChordTheta ha hα s true n ω)) P
    exact hb.prodMk ((hβ.const_mul _).log.prodMk hβ)

/-- On bounded mixed-rate oracle coordinates, the feasible candidate
is close to truth and its source displacement is asymptotically tangent. -/
theorem heldChord_candidate_bounds {a α e θ N r R : ℝ} (ha : 0<a) (hα : 1<α)
    (hα2 : α≤2) (hN : 0<N) (hr : N≤r) (hR : 0≤R)
    (he : r*|e|≤R) (hθ : |θ|≤R)
    (hsmall : R/N < min (a/2) (min ((α-1)/2) 1))
    (hold : Bool) :
    let β := α+N⁻¹*θ
    let H := heldChordCandidate a α hold e β
    let W := heldChordSourceTangent a α (heldChordV a α hold)
    (1<β ∧ β<3 ∧ 0<a+e) ∧
    r*|e|≤R ∧ N*|H.2.1-Real.log a|≤(1+2/a)*R ∧ N*|β-α|≤R ∧
    ‖N • (heldChordLogSource H.2.1 β-heldChordLogSource (Real.log a) α)-θ • W‖≤
      6*R/a*(N/r)+R^2/(α*N) := by
  dsimp only
  let β := α+N⁻¹*θ
  let H := heldChordCandidate a α hold e β
  let W := heldChordSourceTangent a α (heldChordV a α hold)
  have hr0 : 0<r := hN.trans_le hr
  have hβerr : N*|β-α|=|θ| := by
    dsimp [β]
    rw [show α+N⁻¹*θ-α=N⁻¹*θ by ring,abs_mul,abs_of_pos (inv_pos.mpr hN),
      ← mul_assoc,mul_inv_cancel₀ hN.ne',one_mul]
  have hβR : |β-α|≤R/N := (le_div_iff₀ hN).mpr (by linarith [hβerr])
  have heR : |e|≤R/r := (le_div_iff₀ hr0).mpr (by linarith)
  have heN : |e|≤R/N := heR.trans (div_le_div_of_nonneg_left hR hN hr)
  have hehalf : |e|≤a/2 := heN.trans (hsmall.trans_le (min_le_left _ _)).le
  have hβ1 : 1<β := by
    have h₁ := hβR.trans_lt (hsmall.trans_le ((min_le_right _ _).trans (min_le_left _ _)))
    linarith only [(abs_lt.mp h₁).1,hα]
  have hβ3 : β<3 := by
    have h₁ := hβR.trans_lt (hsmall.trans_le ((min_le_right _ _).trans (min_le_right _ _)))
    linarith only [(abs_lt.mp h₁).2,hα2]
  have hea : 0<a+e := by linarith only [(abs_le.mp hehalf).1,ha]
  have hβN : N*(β-α)=θ := by dsimp [β]; field_simp; ring
  refine ⟨⟨hβ1,hβ3,hea⟩,he,?_,hβerr.trans_le hθ,?_⟩
  · cases hold
    · change N*|Real.log (a+e)-Real.log a|≤(1+2/a)*R
      have h := heldChord_log_lipschitz (half_pos ha)
        (show a/2≤a+e by linarith [(abs_le.mp hehalf).1]) (by linarith : a/2≤a)
      rw [show a+e-a=e by ring] at h
      have h' := mul_le_mul_of_nonneg_left (h.trans
        (div_le_div_of_nonneg_right heN (by positivity : 0≤a/2))) hN.le
      have heq : N*(R/N/(a/2))=2/a*R := by field_simp
      rw [heq] at h'
      linarith
    · change N*|Real.log ((a/α)*β)-Real.log a|≤(1+2/a)*R
      have heq : Real.log (a/α*β)-Real.log a=Real.log β-Real.log α := by
        rw [Real.log_mul (div_pos ha (by linarith : 0<α)).ne' (by linarith : β≠0),
          Real.log_div ha.ne' (by linarith : α≠0)]
        ring
      rw [heq]
      have h := heldChord_log_lipschitz (show 0<(1:ℝ) by norm_num) hβ1.le hα.le
      rw [div_one] at h
      exact (mul_le_mul_of_nonneg_left h hN.le).trans
        ((hβerr.trans_le hθ).trans (by nlinarith [mul_nonneg (show 0≤2/a by positivity) hR]))
  · have hsmul :
        N • (heldChordLogSource H.2.1 β-heldChordLogSource (Real.log a) α)-θ • W =
        N • (heldChordLogSource H.2.1 β-heldChordLogSource (Real.log a) α-(β-α) • W) := by
      simp only [smul_sub,smul_smul,hβN]
    change ‖N • (heldChordLogSource H.2.1 β-heldChordLogSource (Real.log a) α)-θ • W‖≤_
    rw [hsmul,norm_smul,Real.norm_eq_abs,abs_of_pos hN]
    cases hold
    · have h := heldChord_location_source_error (α:=α) ha hehalf (show 0<β by linarith)
      change N*‖heldChordLogSource (Real.log (a+e)) β-heldChordLogSource (Real.log a) α-
        (β-α) • heldChordSourceTangent a α 0‖≤_
      refine (mul_le_mul_of_nonneg_left h hN.le).trans ?_
      have hbound : 2*β*|e|/a≤6*R/(a*r) := by
        apply (div_le_div_iff₀ ha (mul_pos ha hr0)).mpr
        have hh := mul_le_mul hβ3.le heR (abs_nonneg e) (by norm_num : 0≤(3:ℝ))
        have hRr : 0≤R/r := div_nonneg hR hr0.le
        have hh' := mul_le_mul_of_nonneg_right hh hr0.le
        have heq : (3*(R/r))*r=3*R := by field_simp
        rw [heq] at hh'
        nlinarith only [mul_le_mul_of_nonneg_right hh' ha.le]
      have hh := mul_le_mul_of_nonneg_left hbound hN.le
      have heq : N*(6*R/(a*r))=6*R/a*(N/r) := by ring
      rw [heq] at hh
      exact hh.trans (le_add_of_nonneg_right (by positivity))
    · have h := heldChord_scale_source_error ha (show 0<α by linarith) (show 0<β by linarith)
      change N*‖heldChordLogSource (Real.log (a/α*β)) β-heldChordLogSource (Real.log a) α-
        (β-α) • heldChordSourceTangent a α (a/α)‖≤_
      refine (mul_le_mul_of_nonneg_left h hN.le).trans ?_
      have hsq := pow_le_pow_left₀ (abs_nonneg (β-α)) hβR 2
      rw [sq_abs] at hsq
      have hh := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right hsq (by linarith : 0≤α)) hN.le
      have heq : N*((R/N)^2/α)=R^2/(α*N) := by field_simp
      rw [heq] at hh
      exact hh.trans (le_add_of_nonneg_left (by positivity))


/-- Uniform vector score expansion in the latent Gumbel chart. The two
coordinate directions exhaust the Euclidean norm. -/
theorem heldChordSource_gradient_uniform {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (R : ℝ) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {ω | ∃ h : Nuisance,‖h‖≤R ∧
      ε≤‖heldChordSourceU ha hα s n ω -
        normalizedScore (latentSample ha hα s)
          (LocScale.sourceScore Gumbel.loss
            (LocScale.toSource (latentTruth a α)+(Real.sqrt (n:ℝ))⁻¹ • h)) n ω -
        Matrix.toEuclideanCLM (𝕜:=ℝ)
          (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) h‖}) atTop (𝓝 0) := by
  let H := heldChord_source_regular ha hα s
  let v (i : Fin 2) := EuclideanSpace.single i (1:ℝ)
  let Z n ω (h : Nuisance) := heldChordSourceU ha hα s n ω -
    normalizedScore (latentSample ha hα s)
      (LocScale.sourceScore Gumbel.loss
        (LocScale.toSource (latentTruth a α)+(Real.sqrt (n:ℝ))⁻¹ • h)) n ω -
    Matrix.toEuclideanCLM (𝕜:=ℝ)
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) h
  have hgrad (i : Fin 2) : Tendsto (fun n ↦ P {ω | ∃ h : Nuisance,‖h‖≤R ∧
      ε/2≤|⟪Z n ω h,v i⟫|}) atTop (𝓝 0) :=
    heldChord_regular_gradient_uniform H (LocScale.sourceScore Gumbel.loss)
      (fun q hq x ↦ LocScale.hasFDerivAt_sourceLogDensity hq
        (Gumbel.contDiff_loss.differentiable (by norm_num)) x)
      R (v i) (by positivity)
  have hu : Tendsto (fun n ↦ P ({ω | ∃ h : Nuisance,‖h‖≤R ∧ ε/2≤|⟪Z n ω h,v 0⟫|} ∪
      {ω | ∃ h : Nuisance,‖h‖≤R ∧ ε/2≤|⟪Z n ω h,v 1⟫|})) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [zero_add] using (hgrad 0).add (hgrad 1)) (fun _ ↦ bot_le)
      (fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  rintro ω ⟨h,hh,hbad⟩
  by_contra hnot
  have h0 : |Z n ω h 0|<ε/2 := by
    have H := lt_of_not_ge (fun H ↦ hnot (Or.inl ⟨h,hh,H⟩))
    simpa [v,EuclideanSpace.inner_single_right] using H
  have h1 : |Z n ω h 1|<ε/2 := by
    have H := lt_of_not_ge (fun H ↦ hnot (Or.inr ⟨h,hh,H⟩))
    simpa [v,EuclideanSpace.inner_single_right] using H
  change ε≤‖Z n ω h‖ at hbad
  have hsq := pow_le_pow_left₀ hε.le hbad 2
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two] at hsq
  have hs0 := pow_lt_pow_left₀ h0 (abs_nonneg (Z n ω h 0)) (by norm_num : (2:ℕ)≠0)
  have hs1 := pow_lt_pow_left₀ h1 (abs_nonneg (Z n ω h 1)) (by norm_num : (2:ℕ)≠0)
  rw [sq_abs] at hs0 hs1
  nlinarith only [hsq,hs0,hs1,sq_pos_of_pos hε]

noncomputable def heldChordSourceG {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ) (hold : Bool)
    (n : ℕ) (ω : Ω) : Nuisance :=
  let H := heldChordOracle ha hα s b hold n ω
  normalizedScore (latentSample ha hα s)
    (LocScale.sourceScore Gumbel.loss (heldChordLogSource H.2.1 H.2.2)) n ω

set_option maxHeartbeats 400000 in
theorem heldChordSourceG_measurable {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ) (hold : Bool)
    (n : ℕ) : AEMeasurable (heldChordSourceG ha hα s b hold n) P := by
  have hH := heldChordOracle_measurable ha hα s b hold n
  unfold heldChordSourceG normalizedScore
  apply AEMeasurable.const_smul _ ((Real.sqrt (n:ℝ))⁻¹)
  apply Finset.aemeasurable_fun_sum
  intro i hi
  let F (h : Param) (x : ℝ) := LocScale.sourceScore Gumbel.loss
    (heldChordLogSource h.2.1 h.2.2) x
  have hF : Measurable (fun hx : Param×ℝ ↦ F hx.1 hx.2) := by
    unfold F LocScale.sourceScore heldChordLogSource
    simp only [Gumbel.deriv_loss,Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one]
    apply (WithLp.measurable_toLp 2 (Fin 2→ℝ)).comp
    apply measurable_pi_iff.mpr
    intro j
    fin_cases j <;> simp <;> fun_prop
  exact hF.comp_aemeasurable (hH.prodMk ((latentSample ha hα s).law i).aemeasurable)

/-- The actual feasible comparison point has its full normalized
nuisance gradient equal to the residual of the information projection,
up to a term tending to zero. This establishes its stochastic
directional stationarity, even though it is not an exact nuisance
optimizer at the finite-sample endpoint. -/
theorem heldChordOracle_gradient_error {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (hα2 : α≤2) (s : IIDSample P (distanceLaw a α))
    (b : EstimatorSequence Ω ℝ) (hold : Bool) (r : ℕ→ℝ)
    (hrInf : Tendsto r atTop atTop)
    (hratio : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (hb : BoundedInProbability P (fun n ω ↦ r n*b.estimate n ω)) :
    TendstoInMeasure P (fun n ω ↦ heldChordSourceU ha hα s n ω -
      heldChordSourceG ha hα s b hold n ω -
      Matrix.toEuclideanCLM (𝕜:=ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))
        (heldChordTheta ha hα s hold n ω • heldChordSourceTangent a α (heldChordV a α hold)))
      atTop (fun _ ↦ 0) := by
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let W := heldChordSourceTangent a α (heldChordV a α hold)
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))
  let θ := heldChordTheta ha hα s hold
  let G := heldChordSourceG ha hα s b hold
  let U := heldChordSourceU ha hα s
  let H := heldChordOracle ha hα s b hold
  let T := LocScale.toSource (latentTruth a α)
  let h n ω := N n • (heldChordLogSource (H n ω).2.1 (H n ω).2.2-T)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hquarter : 0<η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  obtain ⟨R1,hR1,hB1⟩ := hb (η/2/2) hquarter
  obtain ⟨R2,hR2,hB2⟩ := heldChordTheta_tight ha hα s hold (η/2/2) hquarter
  let R := R1+R2+1
  have hR : 0<R := by dsimp [R]; positivity
  let K := R*‖W‖+1
  have hN : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have he : Tendsto (fun n ↦ 6*R/a*(N n/r n)+R^2/(α*N n)) atTop (𝓝 0) := by
    have hh := (tendsto_inv_atTop_zero.comp hN).const_mul (R^2/α)
    convert (hratio.const_mul (6*R/a)).add hh using 1
    · ext n; dsimp [N]; ring
    · simp
  have hsmall : Tendsto (fun n ↦ R/N n) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp hN).const_mul R
  have hmin : 0<min (a/2) (min ((α-1)/2) 1) := by positivity
  have heps : 0<min 1 (ε/(2*(‖J‖+1))) := lt_min zero_lt_one (div_pos hε (by positivity))
  let Bad n := {ω | ∃ x : Nuisance,‖x‖≤K ∧ ε/2≤‖U n ω-
    normalizedScore (latentSample ha hα s)
      (LocScale.sourceScore Gumbel.loss (T+(N n)⁻¹ • x)) n ω-J x‖}
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    heldChordSource_gradient_uniform ha hα s K (by positivity)
  filter_upwards [hB1,hB2,hBad.eventually (Iio_mem_nhds hhalf),
    eventually_gt_atTop (0:ℕ),hrInf.eventually (eventually_gt_atTop (0:ℝ)),
    hratio.eventually (Iio_mem_nhds (show 0<(1:ℝ) by norm_num)),
    he.eventually (Iio_mem_nhds heps),hsmall.eventually (Iio_mem_nhds hmin)]
    with n hb1 hb2 hbad hn hr hratio' he' hsmall'
  let B1 := {ω | R1<‖r n*b.estimate n ω‖}
  let B2 := {ω | R2<‖θ n ω‖}
  have hB12 : P (B1∪B2)<η/2 := (measure_union_le _ _).trans_lt (by
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hb1 hb2)
  apply (measure_mono (t:=(B1∪B2)∪Bad n) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hB12 hbad))
  intro ω hw
  by_contra hout
  have hrn : N n≤r n := by simpa only [one_mul] using ((div_lt_iff₀ hr).mp hratio').le
  have hNn : 0<N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hE : r n*|b.estimate n ω|≤R := by
    have h' : ‖r n*b.estimate n ω‖≤R1 := le_of_not_gt (fun h ↦ hout (Or.inl (Or.inl (show ω∈B1 from h))))
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos hr] at h'
    exact h'.trans (by dsimp [R]; linarith)
  have hΘ : |θ n ω|≤R := by
    have h : ‖θ n ω‖≤R2 := le_of_not_gt (fun h ↦ hout (Or.inl (Or.inr (show ω∈B2 from h))))
    simpa [Real.norm_eq_abs] using h.trans (show R2≤R by dsimp [R]; linarith)
  have hbound := heldChord_candidate_bounds ha hα hα2 hNn hrn hR.le hE hΘ hsmall' hold
  have happrox : ‖h n ω-θ n ω • W‖≤6*R/a*(N n/r n)+R^2/(α*N n) := by
    unfold h T
    rw [← heldChordLogSource_truth ha hα]
    simpa only [H,heldChordOracle,heldChordCandidate_shape] using hbound.2.2.2.2
  have hnorm : ‖h n ω‖≤K := by
    calc
      _ = ‖(h n ω-θ n ω • W)+θ n ω • W‖ := by rw [sub_add_cancel]
      _ ≤ ‖h n ω-θ n ω • W‖+‖θ n ω • W‖ := norm_add_le _ _
      _ ≤ K := by
        rw [norm_smul,Real.norm_eq_abs]
        dsimp [K]
        linarith only [happrox,(lt_min_iff.mp he').1,mul_le_mul_of_nonneg_right hΘ (norm_nonneg W)]
  have hq : T+(N n)⁻¹ • h n ω=heldChordLogSource (H n ω).2.1 (H n ω).2.2 := by
    unfold h
    rw [smul_smul,inv_mul_cancel₀ hNn.ne',one_smul,add_comm,sub_add_cancel]
  have hgrad : ‖U n ω-G n ω-J (h n ω)‖<ε/2 := by
    by_contra! hfail
    apply hout
    refine Or.inr ⟨h n ω,hnorm,?_⟩
    rw [hq]
    exact hfail
  have hbound2 : ‖J (h n ω-θ n ω • W)‖<ε/2 := by
    have hh := J.le_opNorm (h n ω-θ n ω • W)
    have he2 := (lt_min_iff.mp he').2
    have he3 := (lt_div_iff₀ (show 0<2*(‖J‖+1) by positivity)).mp he2
    have he4 := mul_le_mul_of_nonneg_left happrox (norm_nonneg J)
    have he5 := (norm_nonneg _).trans happrox
    nlinarith only [hh,he3,he4,he5]
  have hz : U n ω-G n ω-J (θ n ω • W) =
      (U n ω-G n ω-J (h n ω))+J (h n ω-θ n ω • W) := by
    rw [map_sub]
    abel
  change ε≤‖U n ω-G n ω-J (θ n ω • W)‖ at hw
  rw [hz] at hw
  linarith only [hw,norm_add_le (U n ω-G n ω-J (h n ω)) (J (h n ω-θ n ω • W)),hgrad,hbound2]


/-- Tightness of the full normalized score and vanishing tangent score
at the feasible oracle. -/
theorem heldChordOracle_controls {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (hα2 : α≤2) (s : IIDSample P (distanceLaw a α))
    (b : EstimatorSequence Ω ℝ) (hold : Bool) (r : ℕ→ℝ)
    (hrInf : Tendsto r atTop atTop)
    (hratio : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (hb : BoundedInProbability P (fun n ω ↦ r n*b.estimate n ω)) :
    BoundedInProbability P (heldChordSourceG ha hα s b hold) ∧
    TendstoInMeasure P (fun n ω ↦ ⟪heldChordSourceG ha hα s b hold n ω,
      heldChordSourceTangent a α (heldChordV a α hold)⟫) atTop (fun _ ↦ 0) := by
  let G := heldChordSourceG ha hα s b hold
  let U := heldChordSourceU ha hα s
  let θ := heldChordTheta ha hα s hold
  let W := heldChordSourceTangent a α (heldChordV a α hold)
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))
  let E n ω := U n ω-G n ω-J (θ n ω • W)
  have he : TendstoInMeasure P E atTop (fun _ ↦ 0) :=
    heldChordOracle_gradient_error ha hα hα2 s b hold r hrInf hratio hb
  constructor
  · intro η hη
    have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    have hq : 0<η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
    obtain ⟨R,hR,hRt⟩ := heldChordSourceU_tight ha hα s (η/2/2) hq
    obtain ⟨T,hT,hTt⟩ := heldChordTheta_tight ha hα s hold (η/2/2) hq
    let K := R+‖J‖*T*‖W‖+1
    refine ⟨K,by dsimp [K]; positivity,?_⟩
    have hE := (tendstoInMeasure_iff_norm.mp he) 1 (by norm_num)
    filter_upwards [hRt,hTt,hE.eventually (Iio_mem_nhds hhalf)] with n hn1 hn2 hn3
    let B := {ω | R<‖U n ω‖}
    let C := {ω | T<‖θ n ω‖}
    let D := {ω | (1:ℝ)≤‖E n ω‖}
    have hBC : P (B∪C)<η/2 := (measure_union_le _ _).trans_lt (by
      simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hn1 hn2)
    have hD : P D<η/2 := by simpa using hn3
    apply (measure_mono (t:=(B∪C)∪D) ?_).trans_lt
      ((measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hBC hD))
    intro ω hw
    by_contra hnot
    have hU : ‖U n ω‖≤R := le_of_not_gt fun H ↦ hnot (Or.inl (Or.inl H))
    have hθ : ‖θ n ω‖≤T := le_of_not_gt fun H ↦ hnot (Or.inl (Or.inr H))
    have hE' : ‖E n ω‖<1 := lt_of_not_ge fun H ↦ hnot (Or.inr H)
    have hG : G n ω=U n ω-J (θ n ω • W)-E n ω := by dsimp [E]; abel
    have hJ : ‖J (θ n ω • W)‖≤‖J‖*T*‖W‖ := by
      refine (J.le_opNorm _).trans ?_
      rw [norm_smul,mul_assoc]
      exact mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hθ (norm_nonneg W)) (norm_nonneg J)
    have hG' : ‖G n ω‖≤K := by
      rw [hG]
      have h := norm_sub_le (U n ω) (J (θ n ω • W))
      have h' := norm_sub_le (U n ω-J (θ n ω • W)) (E n ω)
      dsimp [K]
      linarith only [hU,hJ,hE',h,h']
    exact not_lt_of_ge hG' hw
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have hW : 0<‖W‖+1 := by positivity
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp he) (ε/(‖W‖+1)) (div_pos hε hW)) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω hw
    have hθ : ⟪U n ω,W⟫=heldChordInformation a α (heldChordV a α hold)*θ n ω := by
      dsimp [θ,heldChordTheta,U,W]
      field_simp [(heldChordInformation_pos ha hα (heldChordV a α hold)).ne']
    have hJ : ⟪J W,W⟫=heldChordInformation a α (heldChordV a α hold) :=
      heldChordSource_information ha hα _
    have heq : ⟪E n ω,W⟫= -⟪G n ω,W⟫ := by
      dsimp [E]
      rw [inner_sub_left,inner_sub_left,map_smul,real_inner_smul_left,hθ,hJ]
      ring
    change ε≤‖⟪G n ω,W⟫-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs,← abs_neg,← heq] at hw
    change ε/(‖W‖+1)≤‖E n ω-0‖
    rw [sub_zero]
    apply (div_le_iff₀ hW).mpr
    have hh := abs_real_inner_le_norm (E n ω) W
    nlinarith only [hw,hh,norm_nonneg (E n ω)]


/-- The nuisance score along a constrained chord: only the projected
gradient must vanish; the normal gradient can remain of regular size.
On the location hold the normal's contribution inherits the fast
endpoint rate; on the scale hold it is second order in the chord. -/
theorem heldChord_direction_bound {n : ℕ} (hn : 0<n) (d : ℕ→ℝ)
    (hd : ∀ i<n,0<d i) {a α e E β B N r R δ ζ : ℝ}
    (ha : 0<a) (hα : 1<α) (hN : 0<N) (hr : 0<r)
    (hR : 0≤R) (hδ : 0<δ) (hδa : δ≤a/2)
    (hζ : 0≤ζ) (hβ : 1<β) (hβ3 : β≤3) (hB : 1<B)
    (he : |e|<δ) (hE : |E|<δ) (hβnear : |β-α|<δ) (hBnear : |B-α|<δ)
    (hold : Bool)
    (hw : |(heldChordCandidate a α hold e β).2.1-Real.log a|<δ)
    (G : Nuisance)
    (hG : G=N⁻¹ • ∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
      (heldChordLogSource (heldChordCandidate a α hold e β).2.1 β) (-Real.log (d i)))
    (hGnorm : ‖G‖≤R)
    (hGtan : |⟪G,heldChordSourceTangent a α (heldChordV a α hold)⟫|≤ζ)
    (t : ℝ) (ht : 0≤t) :
    let H := heldChordCandidate a α hold e β
    let p := t • (heldChordCandidate a α hold E B-H)
    |∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,H.2.1,β) p.2.1 p.2.2| ≤
      (ζ+R*(3*δ+(6/a)*(N/r)))*mixedNorm r N p := by
  dsimp only
  let H := heldChordCandidate a α hold e β
  let p := t • (heldChordCandidate a α hold E B-H)
  let v := heldChordV a α hold
  let w := H.2.1
  have hw' : |w-Real.log a|<δ := hw
  let C := α/a*v*p.2.2-β*p.2.1-(w-Real.log a)*p.2.2
  let M := mixedNorm r N p
  have hM : 0≤M := (mul_nonneg hr.le (abs_nonneg p.1)).trans (mixedNorm_coords (r:=r) (N:=N) p).1
  have hC : |C|≤(6/a)*|p.1| +3*δ*|p.2.2| := by
    cases hold
    · have he' : a/2≤a+e := by linarith only [(abs_lt.mp he).1,hδa]
      have hE' : a/2≤a+E := by linarith only [(abs_lt.mp hE).1,hδa]
      have hh := heldLocation_chord_log_bound (β:=β) (B:=B) ha he' hE' ht
      change |p.2.1|≤(2/a)*|p.1| at hh
      have heq : C= -β*p.2.1-(w-Real.log a)*p.2.2 := by dsimp [C,v,heldChordV]; ring
      rw [heq]
      refine (abs_sub _ _).trans ?_
      rw [abs_mul,abs_mul,abs_of_nonpos (by linarith : -β≤0),neg_neg]
      have h1 := mul_le_mul hβ3 hh (abs_nonneg _) (by norm_num : 0≤(3:ℝ))
      have h2 := mul_le_mul_of_nonneg_right hw'.le (abs_nonneg p.2.2)
      have h1' : β*|p.2.1|≤(6/a)*|p.1| := h1.trans_eq (by ring)
      exact (add_le_add h1' h2).trans (by nlinarith [mul_nonneg hδ.le (abs_nonneg p.2.2)])
    · have hh := heldScale_chord_normal_bound (e:=e) (E:=E) (t:=t) ha
        (show 0<α by linarith) (show 0<β by linarith) (show 0<B by linarith) ht
      change |β*p.2.1-p.2.2|≤(|B-β|/B)*|p.2.2| at hh
      have hdist : |B-β|≤2*δ := (abs_sub_le B α β).trans (by
        rw [abs_sub_comm α β]; linarith only [hβnear,hBnear])
      have hratio : |B-β|/B≤2*δ := by
        apply (div_le_iff₀ (show 0<B by linarith)).mpr
        nlinarith only [hdist,mul_nonneg hδ.le (show 0≤B-1 by linarith)]
      have heq : C= -(β*p.2.1-p.2.2)-(w-Real.log a)*p.2.2 := by
        dsimp [C,v,heldChordV]
        field_simp
        ring
      rw [heq]
      refine (abs_sub _ _).trans ?_
      rw [abs_neg,abs_mul]
      have h1 := hh.trans (mul_le_mul_of_nonneg_right hratio (abs_nonneg p.2.2))
      have h2 := mul_le_mul_of_nonneg_right hw'.le (abs_nonneg p.2.2)
      nlinarith only [h1,h2,mul_nonneg (show 0≤6/a by positivity) (abs_nonneg p.1)]
  have hsum : (∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
      (heldChordLogSource w β) (-Real.log (d i)))=N • G := by
    rw [hG,smul_smul,mul_inv_cancel₀ hN.ne',one_smul]
  have hcoord : |G 1|≤R := by
    have hh := abs_real_inner_le_norm G (EuclideanSpace.single 1 (1:ℝ))
    rw [EuclideanSpace.inner_single_right,starRingEnd_apply,star_trivial,one_mul] at hh
    have he : ‖EuclideanSpace.single (1:Fin 2) (1:ℝ)‖=1 := by
      rw [EuclideanSpace.single,PiLp.norm_single]; norm_num
    rw [he,mul_one] at hh
    exact hh.trans hGnorm
  have h := heldChordLogSource_sum d hd (w:=w) (show 0<β by linarith) v a α p
  change (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,w,β) p.2.1 p.2.2)=
    p.2.2*⟪∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
      (heldChordLogSource w β) (-Real.log (d i)),heldChordSourceTangent a α v⟫+
      C*(∑ i ∈ Finset.range n,LocScale.sourceScore Gumbel.loss
      (heldChordLogSource w β) (-Real.log (d i))) 1 at h
  rw [hsum,real_inner_smul_left] at h
  change |∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,w,β) p.2.1 p.2.2|≤_ 
  rw [h]
  have heq : p.2.2*(N*⟪G,heldChordSourceTangent a α v⟫)+C*(N • G) 1 =
      N*(p.2.2*⟪G,heldChordSourceTangent a α v⟫+C*G 1) := by simp; ring
  rw [heq,abs_mul,abs_of_pos hN]
  have hpart : |p.2.2*⟪G,heldChordSourceTangent a α v⟫+C*G 1|≤
      |p.2.2| *ζ+((6/a)*|p.1| +3*δ*|p.2.2|)*R := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul]
    exact add_le_add (mul_le_mul_of_nonneg_left hGtan (abs_nonneg _))
      (mul_le_mul hC hcoord (abs_nonneg _) (by positivity))
  refine (mul_le_mul_of_nonneg_left hpart hN.le).trans ?_
  obtain ⟨hp1,_,hp2⟩ := mixedNorm_coords (r:=r) (N:=N) p
  have h1 : N*|p.1|≤(N/r)*M := by
    apply (le_of_mul_le_mul_left _ hr)
    have hh := mul_le_mul_of_nonneg_left hp1 hN.le
    have heq : r*(N/r*M)=N*M := by field_simp
    rw [heq]
    nlinarith only [hh]
  change N*(|p.2.2| *ζ+((6/a)*|p.1| +3*δ*|p.2.2|)*R)≤
    (ζ+R*(3*δ+(6/a)*(N/r)))*M
  have h2 := mul_le_mul_of_nonneg_right hp2 hζ
  have h3 := mul_le_mul_of_nonneg_right hp2 (show 0≤3*δ*R by positivity)
  have h4 := mul_le_mul_of_nonneg_right h1 (show 0≤(6/a)*R by positivity)
  nlinarith only [h2,h3,h4]


end Asymptotics.Endpoint.GEV
end
