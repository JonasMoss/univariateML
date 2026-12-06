module
public import Asymptotics.Families.HalfFaceMixed
public import Asymptotics.Families.HalfFaceJointLaw
public import Asymptotics.Families.HalfFaceGedBulk
public import Asymptotics.Families.RateupFunctionalLimit
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace BoundedContinuousFunction
open scoped ENNReal
namespace Asymptotics.HalfFacePathLaw

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Characteristic exponent of a signed compactly supported spatial mark.
The coefficient at zero is the physical half-density peak. -/
theorem signed_transform {p : ℝ→ℝ} {c D : ℝ}
    (hp : Measurable p) (hn : ∀ x,0≤p x) (hc : 0≤c)
    (hb : ∀ x>0,p x≤c) (hcont : ContinuousAt p 0) (hpc : p 0=c)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (F : ℝ→ℝ) (hF : Measurable F) (hz : ∀ x, D<x → F x=0) :
    Tendsto (fun n : ℕ ↦ ∫ w,Complex.exp ((↑(∑ i : Fin n,F ((n:ℝ)*s.obs i w)):ℂ)*Complex.I) ∂P)
      atTop (𝓝 (Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
        Complex.exp ((F x:ℂ)*Complex.I)-1)))) := by
  let A (x : ℝ) := Complex.exp ((F x:ℂ)*Complex.I)
  have hA : Measurable A := by unfold A; fun_prop
  have hAn (x : ℝ) : ‖A x‖=1 := by simp [A,Complex.norm_exp]
  have hz' (x : ℝ) (hx : D<x) : A x=1 := by simp [A,hz x hx]
  let g (n : ℕ) (x : ℝ) : ℂ := (p (x/n):ℂ)*(A x-1)
  have hG : Tendsto (fun n : ℕ ↦ ∫ x in Ioc (0:ℝ) D,g n x) atTop
      (𝓝 ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,A x-1))) := by
    rw [← integral_const_mul]
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ 2*c)
    · exact Eventually.of_forall fun n ↦ ((Complex.continuous_ofReal.measurable.comp
        (hp.comp (show Measurable (fun x : ℝ ↦ x/(n:ℝ)) by fun_prop))).mul
        (hA.sub_const _)).aestronglyMeasurable
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
      have hx' : 0<x := hx.1
      have ha : ‖A x-1‖≤2 := (norm_sub_le _ _).trans (by rw [hAn,norm_one]; norm_num)
      rw [show g n x=(p (x/n):ℂ)*(A x-1) from rfl,norm_mul,Complex.norm_real,
        Real.norm_of_nonneg (hn _)]
      exact (mul_le_mul (hb _ (div_pos hx' (Nat.cast_pos.mpr hn'))) ha (norm_nonneg _) hc).trans_eq (by ring)
    · exact integrable_const _
    · filter_upwards [] with x
      have hdiv : Tendsto (fun n : ℕ ↦ x/(n:ℝ)) atTop (𝓝 0) := by
        simpa [div_eq_mul_inv] using
          (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul x
      have h := ((Complex.continuous_ofReal.continuousAt.tendsto.comp
        (hcont.tendsto.comp hdiv)).mul_const (A x-1))
      simpa [g,hpc,Function.comp_def] using h
  have hscaled : Tendsto (fun n : ℕ ↦ (n:ℂ)*(∫ x,A ((n:ℝ)*x)-1 ∂ν))
      atTop (𝓝 ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,A x-1))) := by
    apply hG.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn'
    have hn'' : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
    rw [hν,integral_withDensity_eq_integral_toReal_smul hp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [ENNReal.toReal_ofReal (hn _),Complex.real_smul]
    have he : (fun x : ℝ ↦ (p x:ℂ)*(A ((n:ℝ)*x)-1)) =
        (Iic (D/n)).indicator (fun x ↦ (p x:ℂ)*(A ((n:ℝ)*x)-1)) := by
      funext x
      by_cases hx : x≤D/n
      · rw [indicator_of_mem hx]
      · rw [indicator_of_notMem hx,hz' _ (by
          have h := (div_lt_iff₀ hn'').mp (lt_of_not_ge hx)
          linarith)]
        simp
    rw [he,integral_indicator measurableSet_Iic,Measure.restrict_restrict measurableSet_Iic,
      show Iic (D/n)∩Ioi (0:ℝ)=Ioc 0 (D/n) by ext x; simp [and_comm]]
    let f (x : ℝ) := x/(n:ℝ)
    have him : f '' Ioc (0:ℝ) D=Ioc 0 (D/n) := by
      ext x
      constructor
      · rintro ⟨y,hy,rfl⟩
        exact ⟨div_pos hy.1 hn'',div_le_div_of_nonneg_right hy.2 hn''.le⟩
      · intro hx
        refine ⟨(n:ℝ)*x,⟨mul_pos hn'' hx.1,?_⟩,?_⟩
        · have h := (le_div_iff₀ hn'').mp hx.2
          linarith
        · dsimp [f]; field_simp [hn''.ne']
    have hder (x : ℝ) : HasDerivAt f (n:ℝ)⁻¹ x := by
      simpa [f,one_div] using (hasDerivAt_id x).div_const (n:ℝ)
    have hinj : InjOn f (Ioc 0 D) := by
      intro x hx y hy h
      exact (div_left_inj₀ hn''.ne').mp h
    have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioc
      (fun x _ ↦ (hder x).hasDerivWithinAt) hinj (fun x ↦ (p x:ℂ)*(A ((n:ℝ)*x)-1))
    rw [him] at h
    simp only [abs_of_pos (inv_pos.mpr hn''),Complex.real_smul,Complex.ofReal_inv,Complex.ofReal_natCast,integral_const_mul] at h
    rw [h,← mul_assoc,mul_inv_cancel₀ (Nat.cast_ne_zero.mpr hn'.ne'),one_mul]
    apply setIntegral_congr_fun measurableSet_Ioc
    intro x hx
    have he : (n:ℝ)*f x=x := by dsimp [f]; field_simp [hn''.ne']
    simp [g,f,he]
  have hpow := Complex.tendsto_one_add_pow_exp_of_tendsto hscaled
  apply hpow.congr
  intro n
  have hme : Measurable (fun x : ℝ ↦ A ((n:ℝ)*x)) := hA.comp (by fun_prop)
  have hI : Integrable (fun x : ℝ ↦ A ((n:ℝ)*x)) ν :=
    ⟨hme.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ fun x ↦ (hAn _).le)⟩
  rw [integral_sub hI (integrable_const _),integral_const,probReal_univ,one_smul,
    show (1:ℂ)+((∫ x,A ((n:ℝ)*x) ∂ν)-1)=∫ x,A ((n:ℝ)*x) ∂ν by ring]
  rw [← HalfFaceMixed.iid_product s _ hme n]
  apply integral_congr_ae
  exact ae_of_all _ fun w ↦ by
    simp [A,← Complex.exp_sum,Complex.ofReal_sum,Finset.sum_mul]

section Path
variable {T : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]

noncomputable def markPath (s : IIDSample P ν) (mark : ℝ→C(T,ℝ)) (n : ℕ) (w : Ω) :=
  ∑ i : Fin n,mark ((n:ℝ)*s.obs i w)

noncomputable def projection (I : Finset T) (a : I→ℝ) (f : C(T,ℝ)) :=
  ∑ t : I,a t*f t

theorem projection_continuous (I : Finset T) (a : I→ℝ) :
    Continuous (projection I a) :=
  continuous_finsetSum _ fun t _ ↦ (continuous_eval_const (t:T)).const_mul _

/-- Tight marked paths have a unique limiting law as soon as the
characteristic functions of their scalar finite projections converge.
This form does not require constructing a separate compound-Poisson
probability space before using Prokhorov. -/
theorem identified_path_limit (μ : ℕ→ProbabilityMeasure C(T,ℝ))
    (ht : IsTightMeasureSet (range fun n ↦ (μ n : Measure C(T,ℝ))))
    (z : (I : Finset T) → (I→ℝ) → ℂ)
    (hz : ∀ I a, Tendsto (fun n ↦ charFun ((μ n : Measure C(T,ℝ)).map (projection I a)) 1)
      atTop (𝓝 (z I a))) :
    ∃ Q : ProbabilityMeasure C(T,ℝ), Tendsto μ atTop (𝓝 Q) ∧
      ∀ I a, charFun ((Q : Measure C(T,ℝ)).map (projection I a)) 1=z I a := by
  let K := closure (range μ)
  have hK : IsCompact K := by
    apply isCompact_closure_of_isTightMeasureSet
    convert ht using 1
    ext x; constructor
    · rintro ⟨u,⟨n,rfl⟩,rfl⟩; exact ⟨n,rfl⟩
    · rintro ⟨n,rfl⟩; exact ⟨μ n,⟨n,rfl⟩,rfl⟩
  have hm : ∀ᶠ n in atTop, μ n∈K := Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  obtain ⟨Q,hQ,hcluster⟩ := hK.exists_mapClusterPt_of_frequently hm.frequently
  have hChar (R : ProbabilityMeasure C(T,ℝ)) (hR : MapClusterPt R atTop μ)
      (I : Finset T) (a : I→ℝ) :
      charFun ((R : Measure C(T,ℝ)).map (projection I a)) 1=z I a := by
    let F (M : ProbabilityMeasure C(T,ℝ)) := charFun ((M : Measure C(T,ℝ)).map (projection I a)) 1
    have hF : Continuous F := by
      apply continuous_iff_continuousAt.mpr
      intro M
      have h := (ProbabilityMeasure.continuous_map (projection_continuous I a)).continuousAt (x:=M)
      have H := (ProbabilityMeasure.tendsto_iff_forall_integral_rclike_tendsto ℂ).mp h (innerProbChar (1:ℝ))
      change Tendsto F (𝓝 M) (𝓝 (F M))
      simpa [F,charFun_eq_integral_innerProbChar] using H
    have hh := hR.continuousAt_comp hF.continuousAt
    let l := 𝓝 (F R) ⊓ Filter.map (F ∘ μ) atTop
    let : NeBot l := hh
    exact tendsto_nhds_unique (f:=id) (show Tendsto id l (𝓝 (F R)) from tendsto_id'.2 inf_le_left)
      (show Tendsto id l (𝓝 (z I a)) from inf_le_right.trans (hz I a))
  refine ⟨Q,hK.tendsto_nhds_of_unique_mapClusterPt hm ?_,hChar Q hcluster⟩
  intro R hRK hR
  apply Subtype.ext
  let _ : IsProbabilityMeasure (R : Measure C(T,ℝ)) := R.property
  let _ : IsProbabilityMeasure (Q : Measure C(T,ℝ)) := Q.property
  change (R : Measure C(T,ℝ)) = (Q : Measure C(T,ℝ))
  exact RateupFunctionalLimit.measure_ext_evaluations _ _ (by
    intro I
    let e (f : C(T,ℝ)) : EuclideanSpace ℝ I := WithLp.toLp 2 (fun i ↦ f i)
    have he : Measurable e := (PiLp.continuous_toLp 2 _).measurable.comp
      (Measurable.of_eval fun i : I ↦ ContinuousMap.measurable_eval (i:T))
    have heq : (R : Measure C(T,ℝ)).map e = (Q : Measure C(T,ℝ)).map e := by
      apply Measure.ext_of_charFun
      funext v
      let a : I→ℝ := fun i ↦ v i
      have hproj := (hChar R hR I a).trans (hChar Q hcluster I a).symm
      rw [charFun_apply,charFun_apply,integral_map he.aemeasurable (by fun_prop),
        integral_map he.aemeasurable (by fun_prop)]
      have hInner (f : C(T,ℝ)) : ⟪e f,v⟫=projection I a f := by
        simp [e,a,projection,PiLp.inner_apply,Real.inner_apply,mul_comm]
      simp_rw [hInner]
      rw [charFun_apply_real,charFun_apply_real,
        integral_map (projection_continuous I a).measurable.aemeasurable (by fun_prop),
        integral_map (projection_continuous I a).measurable.aemeasurable (by fun_prop)] at hproj
      simpa using hproj
    let d : EuclideanSpace ℝ I → (I→ℝ) := fun v i ↦ v i
    have hd : Measurable d := Measurable.of_eval fun i ↦ (PiLp.continuous_apply 2 _ i).measurable
    have H := congrArg (fun m : Measure (EuclideanSpace ℝ I) ↦ m.map d) heq
    rw [Measure.map_map hd he,Measure.map_map hd he] at H
    exact H)

/-- Actual compact-window weak convergence of marked edge paths. The
limiting characteristic functional is the marked Poisson exponent;
no marginal finite-vector limit hypothesis is needed. -/
theorem marked_path_limit {p : ℝ→ℝ} {c D : ℝ}
    (hp : Continuous p) (hn : ∀ x,0≤p x) (hc : 0<c) (hpc : p 0=c)
    (hb : ∀ x>0,p x≤c) (hD : 0<D)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (mark : ℝ→C(T,ℝ)) (hm : Measurable mark)
    (hcont : ContinuousOn mark (Icc 0 D)) (hz : ∀ x,D<x → mark x=0) :
    ∃ Q : ProbabilityMeasure C(T,ℝ),
      TendstoInDistribution (markPath s mark) atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(T,ℝ)).map (projection I a)) 1 =
        Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (mark x):ℂ)*Complex.I)-1)) := by
  have edge : Edge.EdgeLaw ν c 1 := by
    rw [← hpc]
    exact Twopiece2PoissonWindows.half_density_edge hp hn (by rw [hpc]; exact hc) ν hν
  let m (u : ℝ) := mark (u/c)
  have hmm : Measurable m := hm.comp (by fun_prop)
  have hmc : ContinuousOn m (Icc 0 (c*D)) := by
    apply hcont.comp (continuous_id.div_const c).continuousOn
    intro x hx
    exact ⟨div_nonneg hx.1 hc.le,(div_le_iff₀ hc).mpr (by simpa [mul_comm] using hx.2)⟩
  have he (n : ℕ) (w : Ω) : (∑ i ∈ Finset.range n,m (Edge.scale c 1 n*s.obs i w))=markPath s mark n w := by
    rw [markPath,Finset.sum_fin_eq_sum_range]
    apply Finset.sum_congr rfl
    intro i hi
    have h : Edge.scale c 1 n*s.obs i w/c=(n:ℝ)*s.obs i w := by
      simp [Edge.scale]
      field_simp [hc.ne']
    simp [m,h,Finset.mem_range.mp hi]
  have ht := Twopiece2PoissonWindows.edge_mark_path_tight edge s (D:=c*D)
    (mul_nonneg hc.le hD.le) m hmm hmc (fun u hu ↦ hz _ ((lt_div_iff₀ hc).mpr (by linarith)))
  have hG (n : ℕ) : AEMeasurable (markPath s mark n) P := by
    unfold markPath
    exact Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable ((s.law i).aemeasurable.const_mul _)
  let μ (n : ℕ) : ProbabilityMeasure C(T,ℝ) := ⟨P.map (markPath s mark n),inferInstance⟩
  have ht' : IsTightMeasureSet (range fun n ↦ (μ n : Measure C(T,ℝ))) := by
    change IsTightMeasureSet (range fun n ↦ P.map (markPath s mark n))
    simpa only [he] using ht
  let z (I : Finset T) (a : I→ℝ) := Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (mark x):ℂ)*Complex.I)-1))
  have hlim (I : Finset T) (a : I→ℝ) :
      Tendsto (fun n ↦ charFun ((μ n : Measure C(T,ℝ)).map (projection I a)) 1) atTop (𝓝 (z I a)) := by
    let F (x : ℝ) := projection I a (mark x)
    have hf : Measurable F := (projection_continuous I a).measurable.comp hm
    have h := signed_transform (D:=D) hp.measurable hn hc.le hb hp.continuousAt hpc hν s F hf
      (fun x hx ↦ by simp [F,hz x hx,projection])
    apply h.congr
    intro n
    change _=charFun ((P.map (markPath s mark n)).map (projection I a)) 1
    rw [AEMeasurable.map_map_of_aemeasurable (projection_continuous I a).measurable.aemeasurable (hG n),
      charFun_apply_real,integral_map ((projection_continuous I a).measurable.comp_aemeasurable (hG n)) (by fun_prop)]
    apply integral_congr_ae
    exact ae_of_all _ fun w ↦ by
      have h : (∑ i : Fin n,F ((n:ℝ)*s.obs i w))=projection I a (markPath s mark n w) := by
        simp_rw [F,projection,markPath,ContinuousMap.sum_apply,Finset.mul_sum]
        exact Finset.sum_comm
      simp [h,Function.comp_def]
  obtain ⟨Q,hQ,hzQ⟩ := identified_path_limit μ ht' z hlim
  refine ⟨Q,⟨hG,measurable_id.aemeasurable,?_⟩,hzQ⟩
  have htarget : (⟨(Q : Measure C(T,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(T,ℝ))=Q := by
    apply Subtype.ext
    exact Measure.map_id
  rw [htarget]
  exact hQ
/-- Joint compact crossing path and scalar ordinary score. The marked
Poisson path law is identified by its characteristic functional; only
the marginal bulk CLT is required from a family instance. -/
theorem marked_path_score_limit {p : ℝ→ℝ} {c D : ℝ}
    (hp : Continuous p) (hn : ∀ x,0≤p x) (hc : 0<c) (hpc : p 0=c)
    (hb : ∀ x>0,p x≤c) (hD : 0<D)
    (hν : ν=(volume.restrict (Ioi (0:ℝ))).withDensity (fun x ↦ ENNReal.ofReal (p x)))
    (s : IIDSample P ν) (mark : ℝ→C(T,ℝ)) (hm : Measurable mark)
    (hcont : ContinuousOn mark (Icc 0 D)) (hz : ∀ x,D<x → mark x=0)
    {S : ℝ→ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (N : ProbabilityMeasure ℝ)
    (hCLT : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure ℝ)) :
    ∃ Q : ProbabilityMeasure C(T,ℝ),
      TendstoInDistribution (fun n w ↦ (markPath s mark n w,normalizedScore s S n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(T,ℝ)).map (projection I a)) 1 =
        Complex.exp ((c:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (mark x):ℂ)*Complex.I)-1)) := by
  obtain ⟨Q,hQ,hchar⟩ := marked_path_limit hp hn hc hpc hb hD hν s mark hm hcont hz
  let f (n : ℕ) (x : ℝ) : C(T,ℝ) := if n=0 then 0 else mark ((n:ℝ)*x)
  have hf (n : ℕ) (t : T) : Measurable (fun x ↦ f n x t) := by
    by_cases h : n=0
    · simp [f,h]
    · simp only [f,h,ite_false]
      exact (ContinuousMap.measurable_eval t).comp (hm.comp (by fun_prop))
  have hfz (n : ℕ) (x : ℝ) (hx : D/(n:ℝ)<x) : f n x=0 := by
    by_cases h : n=0
    · simp [f,h]
    · have hp : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero h)
      have hh := (div_lt_iff₀ hp).mp hx
      have hzero : mark ((n:ℝ)*x)=0 := hz _ (by linarith)
      simp [f,h,hzero]
  have he (n : ℕ) (w : Ω) : HalfFaceJointLaw.samplePath s f n w=markPath s mark n w := by
    by_cases h : n=0
    · subst n; simp [HalfFaceJointLaw.samplePath,markPath]
    · simp [HalfFaceJointLaw.samplePath,markPath,f,h]
  have hQ' := hQ.congr (fun n ↦ ae_of_all _ fun w ↦ (he n w).symm) (ae_of_all _ fun _ ↦ rfl)
  have edge : Edge.EdgeLaw ν c 1 := by
    rw [← hpc]
    exact Twopiece2PoissonWindows.half_density_edge hp hn (by rw [hpc]; exact hc) ν hν
  have h := HalfFaceJointLaw.functional_coupling edge hD s f hf hfz hs hS Q N hQ' hCLT
  refine ⟨Q, h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl), hchar⟩
  rw [he]

end Path

section FamilyMarks
abbrev Window (D lo hi : ℝ) := Icc (-D) D × Icc lo hi

noncomputable def gedMark {D lo hi : ℝ} (hlo : 0<lo) (v : ℝ) (hv : 0<v)
    (x : ℝ) : C(Window D lo hi,ℝ) where
  toFun t := (max ((t.1:ℝ)-x) 0/(t.2:ℝ))^v
  continuous_toFun := by
    apply (continuous_rpow_const hv.le).comp
    exact ((continuous_subtype_val.comp continuous_fst).sub continuous_const |>.max continuous_const).div
      (continuous_subtype_val.comp continuous_snd) (fun t ↦ (hlo.trans_le t.2.prop.1).ne')

theorem gedMark_cont {D lo hi : ℝ} (hlo : 0<lo) (v : ℝ) (hv : 0<v) :
    Continuous (gedMark (D:=D) (hi:=hi) hlo v hv) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : ℝ×Window D lo hi ↦ (max ((z.2.1:ℝ)-z.1) 0/(z.2.2:ℝ))^v)
  apply (continuous_rpow_const hv.le).comp
  exact (((continuous_subtype_val.comp (continuous_fst.comp continuous_snd)).sub continuous_fst).max continuous_const).div
    (continuous_subtype_val.comp (continuous_snd.comp continuous_snd)) (fun z ↦ (hlo.trans_le z.2.2.prop.1).ne')

theorem gedMark_zero {D lo hi : ℝ} (hlo : 0<lo) (v : ℝ) (hv : 0<v) {x : ℝ} (hx : D<x) :
    gedMark (D:=D) (hi:=hi) hlo v hv x=0 := by
  ext t
  change (max ((t.1:ℝ)-x) 0/(t.2:ℝ))^v=0
  rw [max_eq_right (sub_nonpos.mpr (t.1.prop.2.trans hx.le)),zero_div,zero_rpow hv.ne']

open SgedHalfFaceExperiment in
theorem ged_path_limit {v b D lo hi : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D) (hlo : 0<lo)
    (s : IIDSample P (halfLaw v b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (markPath s (gedMark hlo v hv)) atTop id (fun _ ↦ P) (Q : Measure C(Window D lo hi,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((peak v b:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (gedMark hlo v hv x):ℂ)*Complex.I)-1)) := by
  let _ := half_probability hv hb
  have hcont : Continuous (halfDensity v b) := by
    unfold halfDensity
    exact continuous_const.mul (((Real.continuous_rpow_const hv.le).comp
      (continuous_id.div_const b)).neg.rexp)
  exact marked_path_limit (ν:=halfLaw v b) hcont (halfDensity_nonneg hv hb) (peak_pos hv hb)
    (by simp [halfDensity,zero_rpow hv.ne']) (fun x hx ↦ by
      unfold halfDensity
      exact mul_le_of_le_one_right (peak_pos hv hb).le
        (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _))))
    hD rfl s _ (gedMark_cont hlo v hv).measurable (gedMark_cont hlo v hv).continuousOn
    (fun _ hx ↦ gedMark_zero hlo v hv hx)

open Twopiece2HalfJoint in
theorem studentLoss_cont {t : ℝ} (ht : 0≤t) : Continuous (studentLoss t) := by
  by_cases h : t=0
  · change Continuous (fun z : ℝ ↦ if t=0 then z^2/2 else (1+t)/(2*t)*log (1+t*z^2))
    simp only [h,ite_true]
    exact (continuous_id.pow 2).div_const _
  · change Continuous (fun z : ℝ ↦ if t=0 then z^2/2 else (1+t)/(2*t)*log (1+t*z^2))
    simp only [h,ite_false]
    have hc : Continuous (fun z : ℝ ↦ 1+t*z^2) := by fun_prop
    exact (hc.log (fun z ↦ by have h : 0≤t*z^2 := mul_nonneg ht (sq_nonneg z); linarith)).const_mul _

open Twopiece2HalfJoint in
noncomputable def studentMark {D lo hi : ℝ} (hlo : 0<lo) (t : ℝ) (ht : 0≤t)
    (x : ℝ) : C(Window D lo hi,ℝ) :=
  ⟨fun z ↦ studentLoss t (gedMark hlo 1 one_pos x z),
    (studentLoss_cont ht).comp (gedMark hlo 1 one_pos x).continuous⟩

theorem studentMark_cont {D lo hi : ℝ} (hlo : 0<lo) (t : ℝ) (ht : 0≤t) :
    Continuous (studentMark (D:=D) (hi:=hi) hlo t ht) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  exact (studentLoss_cont ht).comp
    (continuous_eval.comp (((gedMark_cont (D:=D) (hi:=hi) hlo 1 one_pos).comp continuous_fst).prodMk continuous_snd))

theorem studentMark_zero {D lo hi : ℝ} (hlo : 0<lo) (t : ℝ) (ht : 0≤t) {x : ℝ} (hx : D<x) :
    studentMark (D:=D) (hi:=hi) hlo t ht x=0 := by
  ext z
  change Twopiece2HalfJoint.studentLoss t (gedMark hlo 1 one_pos x z)=0
  rw [gedMark_zero hlo 1 one_pos hx]
  exact Twopiece2HalfJoint.studentLoss_zero t

open Twopiece2HalfJoint in
theorem student_path_limit {t b D lo hi : ℝ} (ht : t∈Icc (0:ℝ) 1) (hb : 0<b)
    (hD : 0<D) (hlo : 0<lo) (s : IIDSample P (halfStudentLaw t b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (markPath s (studentMark hlo t ht.1)) atTop id (fun _ ↦ P)
        (Q : Measure C(Window D lo hi,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity t b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (studentMark hlo t ht.1 x):ℂ)*Complex.I)-1)) := by
  let _ := halfStudent_probability ht hb
  have hpos : 0<halfStudentDensity t b 0 := by
    rw [halfStudentDensity_eq ht,SkewStudentNormalCDF.kernelExt]
    positivity
  exact marked_path_limit (ν:=halfStudentLaw t b) (halfStudentDensity_cont ht)
    (halfStudentDensity_nonneg ht hb) hpos rfl (fun x _ ↦ halfStudentDensity_peak ht hb x)
    hD rfl s _ (studentMark_cont hlo t ht.1).measurable (studentMark_cont hlo t ht.1).continuousOn
    (fun _ hx ↦ studentMark_zero hlo t ht.1 hx)

/-- Squared positive-part marks on the mode interval alone. This is the
SNORM profiled edge statistic, so includes the zero narrow-width seam
without treating inverse leakage as a continuous coordinate there. -/
noncomputable def squareMark (D x : ℝ) : C(Icc (-D) D,ℝ) :=
  ⟨fun d ↦ (max ((d:ℝ)-x) 0)^2,
    (((continuous_subtype_val.sub continuous_const).max continuous_const).pow 2)⟩

theorem squareMark_cont (D : ℝ) : Continuous (squareMark D) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : ℝ×Icc (-D) D ↦ (max ((z.2:ℝ)-z.1) 0)^2)
  exact (((continuous_subtype_val.comp continuous_snd).sub continuous_fst).max continuous_const).pow 2

theorem squareMark_zero {D x : ℝ} (hx : D<x) : squareMark D x=0 := by
  ext d
  change (max ((d:ℝ)-x) 0)^2=0
  rw [max_eq_right (sub_nonpos.mpr (d.prop.2.trans hx.le))]
  norm_num

open Twopiece2HalfJoint in
theorem normal_profile_path_limit {b D : ℝ} (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    ∃ Q : ProbabilityMeasure C(Icc (-D) D,ℝ),
      TendstoInDistribution (markPath s (squareMark D)) atTop id (fun _ ↦ P)
        (Q : Measure C(Icc (-D) D,ℝ)) ∧
      ∀ I a, charFun ((Q : Measure C(Icc (-D) D,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity 0 b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (squareMark D x):ℂ)*Complex.I)-1)) := by
  have ht : (0:ℝ)∈Icc 0 1 := by norm_num
  let _ := halfStudent_probability ht hb
  have hpos : 0<halfStudentDensity 0 b 0 := by
    rw [halfStudentDensity_eq ht,SkewStudentNormalCDF.kernelExt]
    positivity
  exact marked_path_limit (ν:=halfStudentLaw 0 b) (halfStudentDensity_cont ht)
    (halfStudentDensity_nonneg ht hb) hpos rfl (fun x _ ↦ halfStudentDensity_peak ht hb x)
    hD rfl s _ (squareMark_cont D).measurable (squareMark_cont D).continuousOn
    (fun _ hx ↦ squareMark_zero hx)

open SgedHalfFaceExperiment HalfFaceGedBulk in
/-- Fixed-shape half-GED crossing path coupled to the actual surviving
width score CLT, without an assumed marginal bulk limit. -/
theorem ged_width_joint {v b D lo hi : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D) (hlo : 0<lo)
    (s : IIDSample P (halfLaw v b)) :
    ∃ Q : ProbabilityMeasure C(Window D lo hi,ℝ),
      TendstoInDistribution (fun n w ↦
        (markPath s (gedMark hlo v hv) n w,normalizedScore s (score v b) n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(Window D lo hi,ℝ)).prod (gaussianReal 0 (v/b^2).toNNReal)) ∧
      ∀ I a, charFun ((Q : Measure C(Window D lo hi,ℝ)).map (projection I a)) 1 =
        Complex.exp ((peak v b:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (gedMark hlo v hv x):ℂ)*Complex.I)-1)) := by
  let _ := half_probability hv hb
  let N : ProbabilityMeasure ℝ := ⟨gaussianReal 0 (v/b^2).toNNReal,inferInstance⟩
  have hcont : Continuous (halfDensity v b) := by
    unfold halfDensity
    exact continuous_const.mul (((Real.continuous_rpow_const hv.le).comp
      (continuous_id.div_const b)).neg.rexp)
  exact marked_path_score_limit (ν:=halfLaw v b) hcont (halfDensity_nonneg hv hb) (peak_pos hv hb)
    (by simp [halfDensity,zero_rpow hv.ne']) (fun x hx ↦ by
      unfold halfDensity
      exact mul_le_of_le_one_right (peak_pos hv hb).le
        (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _))))
    hD rfl s _ (gedMark_cont hlo v hv).measurable (gedMark_cont hlo v hv).continuousOn
    (fun _ hx ↦ gedMark_zero hlo v hv hx) (score_measurable v b) (score_memLp hv hb) N (score_clt hv hb s)

open Twopiece2HalfJoint HalfFaceGedBulk in
/-- Half-normal profiled crossing path jointly with the actual ordinary
scale score, including the zero-width edge in the square-mark profile. -/
theorem normal_profile_joint {b D : ℝ} (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfStudentLaw 0 b)) :
    ∃ Q : ProbabilityMeasure C(Icc (-D) D,ℝ),
      TendstoInDistribution (fun n w ↦
        (markPath s (squareMark D) n w,normalizedScore s (normalScore b) n w))
        atTop id (fun _ ↦ P) ((Q : Measure C(Icc (-D) D,ℝ)).prod (gaussianReal 0 (2/b^2).toNNReal)) ∧
      ∀ I a, charFun ((Q : Measure C(Icc (-D) D,ℝ)).map (projection I a)) 1 =
        Complex.exp ((halfStudentDensity 0 b 0:ℂ)*(∫ x in Ioc (0:ℝ) D,
          Complex.exp ((projection I a (squareMark D x):ℂ)*Complex.I)-1)) := by
  have ht : (0:ℝ)∈Icc 0 1 := by norm_num
  let _ := halfStudent_probability ht hb
  let N : ProbabilityMeasure ℝ := ⟨gaussianReal 0 (2/b^2).toNNReal,inferInstance⟩
  have hpos : 0<halfStudentDensity 0 b 0 := by
    rw [halfStudentDensity_eq ht,SkewStudentNormalCDF.kernelExt]
    positivity
  exact marked_path_score_limit (ν:=halfStudentLaw 0 b) (halfStudentDensity_cont ht)
    (halfStudentDensity_nonneg ht hb) hpos rfl (fun x _ ↦ halfStudentDensity_peak ht hb x)
    hD rfl s _ (squareMark_cont D).measurable (squareMark_cont D).continuousOn
    (fun _ hx ↦ squareMark_zero hx) (by unfold normalScore; fun_prop) (normalScore_memLp hb) N
    (normalScore_clt hb s)

end FamilyMarks

#print axioms ged_width_joint
#print axioms normal_profile_joint
#print axioms student_path_limit
#print axioms normal_profile_path_limit
#print axioms ged_path_limit
#print axioms marked_path_score_limit
#print axioms marked_path_limit
#print axioms signed_transform
end Asymptotics.HalfFacePathLaw
end
