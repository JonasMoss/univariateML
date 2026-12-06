module
public import Asymptotics.Families.FaceHessianCommon
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal InnerProductSpace
namespace Asymptotics.LeftFeasibleTaylor
open Face
variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} {ν : Measure X}
theorem mean_second_order (sample : IIDSample P ν) {L : X → E → ℝ}
    {g : X → E → E} {H : X → E → E →L[ℝ] E} {p q : E} {K : Set E} {ε : ℝ}
    (hK : Convex ℝ K) (hp : p∈K) (hε : 0 ≤ ε) (hq : q∈K)
    (hd : ∀ x w, w ∈ K →
      HasFDerivAt (L x) (innerSL ℝ (g x w)) w)
    (hg : ∀ x w, w ∈ K → HasFDerivAt (g x) (H x w) w)
    (n : ℕ) (ω : Ω) (J : E →L[ℝ] E)
    (hb : ∀ w ∈ K,
      ‖empiricalMean sample (fun x ↦ H x w) n ω-J‖ ≤ ε) :
    |empiricalMean sample (fun x ↦ L x q) n ω-
      empiricalMean sample (fun x ↦ L x p) n ω-
      ⟪empiricalMean sample (fun x ↦ g x p) n ω,q-p⟫_ℝ-
      ⟪J (q-p),q-p⟫_ℝ/2| ≤ ε*‖q-p‖^2 := by
  let d := q-p
  let A := empiricalMean sample (fun x ↦ g x p) n ω
  let F (w : E) := empiricalMean sample (fun x ↦ g x w) n ω-J w
  have hD (w : E) (hw : w ∈ K) :
      HasFDerivWithinAt F (empiricalMean sample (fun x ↦ H x w) n ω-J)
        (K) w :=
    ((GammaFace.mean_gradient_derivative sample hg n ω hw).sub J.hasFDerivAt).hasFDerivWithinAt
  have hgrad (w : E) (hw : w ∈ K) :
      ‖empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p)‖ ≤ ε*‖w-p‖ := by
    have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hD hb
      hK hp hw
    have he : F w-F p =
        empiricalMean sample (fun x ↦ g x w) n ω-A-J (w-p) := by
      simp only [F,A,map_sub]
      abel
    rwa [he] at h
  let line (t : ℝ) := p+t • d
  have hline (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : line t ∈ K := by
    have he : line t = (1-t) • p+t • q := by
      dsimp [line,d]
      rw [smul_sub,sub_smul,one_smul]
      abel
    rw [he]
    exact hK hp hq
      (sub_nonneg.mpr ht.2) ht.1 (by ring)
  let l (t : ℝ) := empiricalMean sample (fun x ↦ L x (line t)) n ω-
    t*⟪A,d⟫_ℝ-t^2*⟪J d,d⟫_ℝ/2
  have hd' (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt l
        (⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ)
        (Icc 0 1) t := by
    have hl : HasDerivAt line d t := by
      exact ((hasDerivAt_id t).smul_const d).const_add p |>.congr_deriv (by simp)
    have h := (GammaFace.mean_derivative sample hd n ω (hline t ht)).comp_hasDerivAt t hl
    have h' := (h.sub ((hasDerivAt_id t).mul_const ⟪A,d⟫_ℝ)).sub
      ((((hasDerivAt_id t).pow 2).mul_const ⟪J d,d⟫_ℝ).div_const 2)
    apply h'.hasDerivWithinAt.congr_deriv
    simp only [line,add_sub_cancel_left,map_smul,inner_sub_left,real_inner_smul_left,
      one_mul,id_eq, Nat.cast_ofNat,pow_one,innerSL_apply_apply]
    ring
  have hb' (t : ℝ) (ht : t ∈ Ico (0:ℝ) 1) :
      ‖⟪empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p),d⟫_ℝ‖ ≤
        ε*‖q-p‖^2 := by
    have hh := hgrad (line t) (hline t ⟨ht.1,ht.2.le⟩)
    have hnorm : ‖line t-p‖ ≤ ‖d‖ := by
      change ‖p+t • d-p‖ ≤ ‖d‖
      rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg ht.1]
      exact mul_le_of_le_one_left (norm_nonneg _) ht.2.le
    calc
      _ ≤ ‖empiricalMean sample (fun x ↦ g x (line t)) n ω-A-J (line t-p)‖*‖d‖ :=
        norm_inner_le_norm _ _
      _ ≤ ε*‖d‖*‖d‖ := mul_le_mul_of_nonneg_right
        (hh.trans (mul_le_mul_of_nonneg_left hnorm hε)) (norm_nonneg _)
      _ = _ := by unfold d; ring
  have h := norm_image_sub_le_of_norm_deriv_le_segment_01' hd' hb'
  have he1 : line 1 = q := by simp [line,d,add_comm p q]
  have he0 : line 0 = p := by simp [line]
  rw [Real.norm_eq_abs] at h
  simpa [l,he1,he0,d,A,sub_eq_add_neg,add_assoc,add_comm,add_left_comm] using h

variable {ℓ : X→E→ℝ} {g : X→E→E} {J : E→L[ℝ] E}
theorem contrast_bound {p : E} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {D : Set E}
    {ε r : ℝ} {h : E} (hh : h ∈ localDomain D p n)
    (hr : ‖h‖ ≤ Face.scale n*r)
    (hb : ∀ w∈D, ‖w-p‖ ≤ r →
      |empiricalMean sample (fun y ↦ ℓ y w) n ω-
        empiricalMean sample (fun y ↦ ℓ y p) n ω-
        ⟪empiricalMean sample (fun y ↦ g y p) n ω,w-p⟫_ℝ+
        ⟪J (w-p),w-p⟫_ℝ/2| ≤ ε*‖w-p‖^2) :
    |contrast sample ℓ p n ω h-
      criterion (J) (normalizedScore sample (fun y ↦ g y p) n ω) h| ≤
      ε*‖h‖^2 := by
  let w := localMap p n h
  have hdiff : w-p = (Face.scale n)⁻¹ • h := by simp [w,add_sub_cancel_left]
  have hnorm : ‖w-p‖ = ‖h‖/Face.scale n := by
    rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    ring
  have hnear : ‖w-p‖ ≤ r := by
    rw [hnorm]
    exact (div_le_iff₀ (Face.scale_pos n)).mpr (by simpa [mul_comm] using hr)
  have hE := hb w hh hnear
  let E := empiricalMean sample (fun y ↦ ℓ y w) n ω-
    empiricalMean sample (fun y ↦ ℓ y p) n ω-
    ⟪empiricalMean sample (fun y ↦ g y p) n ω,w-p⟫_ℝ+
    ⟪J (w-p),w-p⟫_ℝ/2
  have hsc : Face.scale n ^ 2 = n := by rw [Face.scale_eq hn,sq_sqrt (by positivity)]
  have hsc0 := (Face.scale_pos n).ne'
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have heq : contrast sample ℓ p n ω h-
      criterion (J) (normalizedScore sample (fun y ↦ g y p) n ω) h =
      -(n:ℝ)*E := by
    unfold contrast criterion E
    rw [FaceHessianCommon.normalizedScore_mean sample hn ω,hdiff]
    change sampleLogLikelihood sample ℓ n ω p -
      sampleLogLikelihood sample ℓ n ω w-
      (⟪J h,h⟫_ℝ/2-
        ⟪Face.scale n • empiricalMean sample (fun y ↦ g y p) n ω,h⟫_ℝ) = _
    simp only [empiricalMean,sampleLogLikelihood,smul_eq_mul,map_smul,
      real_inner_smul_left,real_inner_smul_right]
    field_simp
    ring_nf
    have hsc3 : Face.scale n ^ 3 = (n:ℝ)*Face.scale n := by rw [pow_succ,hsc]
    rw [hsc3,hsc]
    ring
  rw [heq,abs_mul,abs_neg,abs_of_nonneg hnR.le]
  calc
    _ ≤ (n:ℝ)*(ε*‖w-p‖^2) := mul_le_mul_of_nonneg_left hE hnR.le
    _ = _ := by rw [hnorm,div_pow,hsc]; field_simp

section Uniform
variable {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F] [CompleteSpace F]
  [SecondCountableTopology F] [MeasurableSpace F] [BorelSpace F] [IsProbabilityMeasure P]
theorem uniform_near (sample : IIDSample P ν) {p : E} {r : ℝ} (hr : 0 < r)
    {K : Set E} (hK : IsCompact K) (hp : p∈K)
    {f : X → E → F}
    (hc : ∀ x, ContinuousOn (f x) (K))
    (hm : ∀ q ∈ K, Measurable (fun x ↦ f x q))
    {B : X → ℝ} (hBi : Integrable B ν)
    (hb : ∀ x q, q ∈ K → ‖f x q‖ ≤ B x)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ρ ≤ r ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → 0 < n ∧
        ∀ q∈K, dist q p ≤ ρ → ‖empiricalMean sample (fun x ↦ f x q) n ω-
          ∫ x, f x p ∂ν‖ ≤ ε := by
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let : Nonempty K := ⟨⟨p,hp⟩⟩
  let t : K := ⟨p,hp⟩
  let g (x : X) (q : K) := f x q
  let M (q : K) := ∫ x, g x q ∂ν
  let v (x : X) : C(K,F) := ⟨g x,(hc x).domRestrict⟩
  have hMc : Continuous M := continuous_of_dominated (bound := B)
    (fun q ↦ (hm q q.prop).aestronglyMeasurable)
    (fun q ↦ ae_of_all _ fun x ↦ hb x q q.prop) hBi
    (ae_of_all _ fun x ↦ (hc x).domRestrict)
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr fun q ↦ hm q q.prop
  have hvi : Integrable v ν := hBi.mono' hv.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x) ((norm_nonneg _).trans (hb x p t.prop))).mpr fun q ↦ hb x q q.prop)
  let w : C(K,F) := ⟨M,hMc⟩
  have he (q : K) : (∫ x, v x ∂ν) q = w q := by
    let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q
    exact (ev.integral_comp_comm hvi).symm
  have heq : (∫ x, v x ∂ν) = w := ContinuousMap.ext he
  have hLLN := sample.empiricalMean_tendsto_ae hv hvi
  obtain ⟨ρ,hρ,hnear⟩ := Metric.continuousAt_iff.mp (hMc.continuousAt (x := t)) (ε/2) (half_pos hε)
  let R := min (ρ/2) r
  let G (n : ℕ) : Set Ω := {ω | 0 < n ∧ ‖empiricalMean sample v n ω-w‖ < ε/2}
  refine ⟨R,lt_min (half_pos hρ) hr,min_le_right _ _,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have hh : AEMeasurable (fun ω ↦ ‖empiricalMean sample v n ω-w‖) P := by
          exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
            (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const w).norm
        simpa [G,hn] using (nullMeasurableSet_lt hh (aemeasurable_const (b := ε/2)))
      · simp [G,hn]
    · filter_upwards [hLLN] with ω hω
      rw [heq] at hω
      filter_upwards [eventually_gt_atTop (0:ℕ),Metric.tendsto_nhds.mp hω _ (half_pos hε)]
        with n hn ht
      exact ⟨hn,by simpa [dist_eq_norm] using ht⟩
  · intro n ω hw
    refine ⟨hw.1,?_⟩
    intro q hqK hq
    let q' : K := ⟨q,hqK⟩
    have hq' : dist q' t < ρ := hq.trans_lt ((min_le_left _ _).trans_lt (half_lt_self hρ))
    have hpop : ‖M q'-M t‖ < ε/2 := by simpa [dist_eq_norm] using hnear hq' 
    have hmean : ‖empiricalMean sample (fun x ↦ f x q) n ω-M q'‖ < ε/2 := by
      let ev : C(K,F) →L[ℝ] F := ContinuousMap.evalCLM ℝ q'
      have heval : ev (empiricalMean sample v n ω-w) =
          empiricalMean sample (fun x ↦ f x q) n ω-M q' := by
        unfold empiricalMean
        simp only [map_sub,map_smul,map_sum]
        rfl
      rw [← heval]
      exact (ContinuousMap.norm_coe_le_norm _ q').trans_lt hw.2
    change ‖empiricalMean sample (fun x ↦ f x q) n ω-M t‖ ≤ ε
    have hsplit : empiricalMean sample (fun x ↦ f x q) n ω-M t =
        (empiricalMean sample (fun x ↦ f x q) n ω-M q')+(M q'-M t) := by abel
    rw [hsplit]
    exact (norm_add_le _ _).trans (by linarith)

end Uniform
theorem local_joint_event [IsProbabilityMeasure P] {p : E} {D : Set E} (hD : Convex ℝ D) (hp : p∈D)
    {Hess : X→E→E→L[ℝ] E} {r : ℝ} (hr : 0<r)
    (hK : IsCompact (D∩Metric.closedBall p r))
    (hd : ∀ x q, q∈D∩Metric.closedBall p r → HasFDerivAt (ℓ x) (innerSL ℝ (g x q)) q)
    (hg : ∀ x q, q∈D∩Metric.closedBall p r → HasFDerivAt (g x) (Hess x q) q)
    (hc : ∀ x,ContinuousOn (Hess x) (D∩Metric.closedBall p r))
    (hm : ∀ q∈D∩Metric.closedBall p r,Measurable (fun x ↦ Hess x q))
    {B : X→ℝ} (hBi : Integrable B ν)
    (hb : ∀ x q, q∈D∩Metric.closedBall p r → ‖Hess x q‖≤B x)
    (hmean : (∫ x,Hess x p ∂ν) = -J)
    (sample : IIDSample P ν) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ w∈D, ‖w-p‖ ≤ r →
      |empiricalMean sample (fun y ↦ ℓ y w) n ω-
        empiricalMean sample (fun y ↦ ℓ y p) n ω-
        ⟪empiricalMean sample (fun y ↦ g y p) n ω,w-p⟫_ℝ+
        ⟪J (w-p),w-p⟫_ℝ/2| ≤ ε*‖w-p‖^2 := by
  obtain ⟨ρ,hρ,hρr,G,hG,hbound⟩ := uniform_near sample hr hK
    ⟨hp,Metric.mem_closedBall_self hr.le⟩ hc hm hBi hb hε
  refine ⟨ρ,hρ,G,hG,?_⟩
  intro n ω hω w hw hnear
  let S := D∩Metric.closedBall p ρ
  have hsub : S ⊆ D∩Metric.closedBall p r :=
    fun q hq ↦ ⟨hq.1,Metric.closedBall_subset_closedBall hρr hq.2⟩
  have hmem : w ∈ S := ⟨hw,by simpa [Metric.mem_closedBall,dist_eq_norm] using hnear⟩
  have hB (q : E) (hq : q∈S) :
      ‖empiricalMean sample (fun x ↦ Hess x q) n ω - (-J)‖ ≤ ε := by
    rw [← hmean]
    exact (hbound n ω hω).2 q (hsub hq) (Metric.mem_closedBall.mp hq.2)
  have h := mean_second_order sample (hD.inter (convex_closedBall p ρ))
    (show p∈S from ⟨hp,Metric.mem_closedBall_self hρ.le⟩) hε.le hmem
    (fun x q hq ↦ hd x q (hsub hq)) (fun x q hq ↦ hg x q (hsub hq)) n ω (-J) hB
  simpa only [neg_apply,inner_neg_left,neg_div,sub_neg_eq_add] using h

theorem joint_expansions [IsProbabilityMeasure P] {p : E} {D : Set E} (hD : Convex ℝ D) (hp : p∈D)
    {Hess : X→E→E→L[ℝ] E} {r : ℝ} (hr : 0<r)
    (hK : IsCompact (D∩Metric.closedBall p r))
    (hd : ∀ x q, q∈D∩Metric.closedBall p r → HasFDerivAt (ℓ x) (innerSL ℝ (g x q)) q)
    (hg : ∀ x q, q∈D∩Metric.closedBall p r → HasFDerivAt (g x) (Hess x q) q)
    (hc : ∀ x,ContinuousOn (Hess x) (D∩Metric.closedBall p r))
    (hm : ∀ q∈D∩Metric.closedBall p r,Measurable (fun x ↦ Hess x q))
    {B : X→ℝ} (hBi : Integrable B ν)
    (hb : ∀ x q, q∈D∩Metric.closedBall p r → ‖Hess x q‖≤B x)
    (hmean : (∫ x,Hess x p ∂ν) = -J) (I : Information J)
    (sample : IIDSample P ν) :
    UniformExpansion P (localDomain D p) (contrast sample ℓ p)
      (J) (normalizedScore sample (fun y ↦ g y p)) ∧
    RelativeExpansion P (localDomain D p) (contrast sample ℓ p)
      (J) (normalizedScore sample (fun y ↦ g y p))
      I.curvature := by
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event hD hp hr hK hd hg hc hm hBi hb hmean sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/r))]
      with n hn hnr
    apply measure_mono
    rintro ω ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := contrast_bound sample hn ω hh hs (hbound n ω hw)
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let κ := I.curvature
    have hk : 0 < κ := I.positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event hD hp hr hK hd hg hc hm hBi hb hmean sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro ω ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := contrast_bound sample hn ω hh hsmall (hbound n ω hw)
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

#print axioms joint_expansions
end Asymptotics.LeftFeasibleTaylor
