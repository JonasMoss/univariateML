module

public import Asymptotics.Families.RateupArgmax
public import Asymptotics.Families.RateupFunctionalLimit
public import Asymptotics.Families.RateupGaussianProcess
import all Asymptotics.Families.RateupGaussianProcess
public import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Independence
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupArgmaxUnique

variable {T : Type*} [MetricSpace T] [CompactSpace T]

/-- Except for countably many slopes, a continuous criterion tilted
in an injective continuous direction has at most one maximizer.
For two slopes, the tilt values of their maximizers are ordered. -/
theorem exceptional_slopes_countable (h g : T→ℝ) (hg : Function.Injective g) :
    ({a : ℝ | ∃ s t : T, s≠t ∧ IsMaxOn (fun u ↦ h u+a*g u) univ s ∧
      IsMaxOn (fun u ↦ h u+a*g u) univ t}).Countable := by
  let E (r : ℚ) := {a : ℝ | ∃ s t : T, g s<(r:ℝ) ∧ (r:ℝ)<g t ∧
      IsMaxOn (fun u ↦ h u+a*g u) univ s ∧ IsMaxOn (fun u ↦ h u+a*g u) univ t}
  have ht (a b : ℝ) (hab : a<b) (s t : T)
      (hs : IsMaxOn (fun u ↦ h u+a*g u) univ s)
      (ht : IsMaxOn (fun u ↦ h u+b*g u) univ t) : g s≤g t := by
    have h₁ := hs (mem_univ t)
    have h₂ := ht (mem_univ s)
    change h t+a*g t≤h s+a*g s at h₁
    change h s+b*g s≤h t+b*g t at h₂
    by_contra! h
    nlinarith [mul_pos (sub_pos.mpr hab) (sub_pos.mpr h)]
  have hE (r : ℚ) : (E r).Subsingleton := by
    intro a ha b hb
    obtain ⟨s,t,hs,hr,hsmax,htmax⟩ := ha
    obtain ⟨u,v,hu,hv,humax,hvmax⟩ := hb
    rcases lt_trichotomy a b with h|h|h
    · have hle := ht a b h t u htmax humax
      linarith
    · exact h
    · have hle := ht b a h v s hvmax hsmax
      linarith
  apply (countable_iUnion fun r ↦ (hE r).countable).mono
  intro a ha
  obtain ⟨s,t,hst,hs,ht'⟩ := ha
  have he : g s≠g t := fun h ↦ hst (hg h)
  rcases lt_or_gt_of_ne he with h|h
  · obtain ⟨r,hr,hr'⟩ := exists_rat_btwn h
    exact mem_iUnion.mpr ⟨r,s,t,hr,hr',hs,ht'⟩
  · obtain ⟨r,hr,hr'⟩ := exists_rat_btwn h
    exact mem_iUnion.mpr ⟨r,t,s,hr,hr',ht',hs⟩

/-- Nonuniqueness of a maximizer is a Borel condition on compact
continuous criteria. -/
theorem measurable_nonunique_max :
    MeasurableSet {f : C(T,ℝ) | ∃ s t : T, s≠t ∧ IsMaxOn f univ s ∧ IsMaxOn f univ t} := by
  let A (n : ℕ) : Set C(T,ℝ) := {f | ∃ s t : T, 1/(n+1:ℝ)≤dist s t ∧
    IsMaxOn f univ s ∧ IsMaxOn f univ t}
  have hA (n : ℕ) : IsClosed (A n) := by
    let B : Set (C(T,ℝ) × (T×T)) := {q | 1/(n+1:ℝ)≤dist q.2.1 q.2.2 ∧
      IsMaxOn q.1 univ q.2.1 ∧ IsMaxOn q.1 univ q.2.2}
    have he : B={q | 1/(n+1:ℝ)≤dist q.2.1 q.2.2} ∩
      (⋂ u : T, {q | q.1 u≤q.1 q.2.1}) ∩ (⋂ u : T, {q | q.1 u≤q.1 q.2.2}) := by
      ext q; simp [B,isMaxOn_iff,and_assoc]
    have hB : IsClosed B := by
      rw [he]
      exact ((isClosed_le continuous_const ((continuous_fst.comp continuous_snd).dist
        (continuous_snd.comp continuous_snd))).inter
        (isClosed_iInter fun u ↦ isClosed_le ((continuous_eval_const u).comp continuous_fst)
          (continuous_eval.comp (continuous_fst.prodMk (continuous_fst.comp continuous_snd))))).inter
        (isClosed_iInter fun u ↦ isClosed_le ((continuous_eval_const u).comp continuous_fst)
          (continuous_eval.comp (continuous_fst.prodMk (continuous_snd.comp continuous_snd))))
    have h : A n=Prod.fst '' B := by
      ext f
      constructor
      · rintro ⟨s,t,hs,ht,hm⟩; exact ⟨(f,s,t),⟨hs,ht,hm⟩,rfl⟩
      · rintro ⟨⟨f,s,t⟩,⟨hs,ht,hm⟩,rfl⟩; exact ⟨s,t,hs,ht,hm⟩
    rw [h]
    exact isClosedMap_fst_of_compactSpace B hB
  have he : {f : C(T,ℝ) | ∃ s t : T, s≠t ∧ IsMaxOn f univ s ∧ IsMaxOn f univ t}=⋃ n,A n := by
    ext f
    constructor
    · rintro ⟨s,t,hst,h₁,h₂⟩
      have hd : 0<dist s t := dist_pos.mpr hst
      obtain ⟨n,hn⟩ := exists_nat_gt (1/dist s t)
      have hh : 1/(n+1:ℝ)≤dist s t := by
        apply (div_le_iff₀ (by positivity)).mpr
        have H := (div_lt_iff₀ hd).mp hn
        nlinarith
      exact mem_iUnion.mpr ⟨n,s,t,hh,h₁,h₂⟩
    · intro hf
      obtain ⟨n,s,t,hh,h₁,h₂⟩ := mem_iUnion.mp hf
      exact ⟨s,t,dist_pos.mp ((by positivity : 0<1/(n+1:ℝ)).trans_le hh),h₁,h₂⟩
  rw [he]
  exact MeasurableSet.iUnion fun n ↦ (hA n).measurableSet

/-- Non-atomic independent slope noise resolves all ties, regardless
of the distribution of the remaining continuous path. -/
theorem independent_tilt_unique (g drift : C(T,ℝ)) (hg : Function.Injective g)
    (μ : Measure C(T,ℝ)) [IsProbabilityMeasure μ] (ν : Measure ℝ) [IsProbabilityMeasure ν]
    [NullSingletonClass ν] :
    ∀ᵐ z ∂μ.prod ν, ∀ s t : T, IsMaxOn (fun u ↦ z.1 u+drift u+z.2*g u) univ s →
      IsMaxOn (fun u ↦ z.1 u+drift u+z.2*g u) univ t → s=t := by
  let bad : Set C(T,ℝ) := {f | ∃ s t : T, s≠t ∧ IsMaxOn f univ s ∧ IsMaxOn f univ t}
  let F : C(T,ℝ)×ℝ→C(T,ℝ) := fun z ↦ z.1+drift+z.2 • g
  have hF : Continuous F := (continuous_fst.add continuous_const).add (continuous_snd.smul continuous_const)
  have hm : MeasurableSet {z : C(T,ℝ)×ℝ | F z∉bad} :=
    measurable_nonunique_max.compl.preimage hF.measurable
  have ha : ∀ᵐ z ∂μ.prod ν, F z∉bad := by
    apply (Measure.ae_prod_iff_ae_ae hm).mpr
    apply ae_of_all
    intro f
    have h := exceptional_slopes_countable (fun u ↦ f u+drift u) g hg
    apply ae_iff.mpr
    rw [show {a | ¬F (f,a)∉bad}={a : ℝ | ∃ s t : T, s≠t ∧ IsMaxOn (fun u ↦ f u+drift u+a*g u) univ s ∧ IsMaxOn (fun u ↦ f u+drift u+a*g u) univ t} by ext a; simp [F,bad,IsMaxOn,Pi.add_def,Pi.smul_def,smul_eq_mul]]
    exact h.measure_zero ν
  filter_upwards [ha] with z hz s t hs ht
  by_contra hh
  exact hz ⟨s,t,hh,hs,ht⟩

/-- Gaussian regression in an injective covariance direction gives
almost-sure uniqueness. The deterministic drift is arbitrary. -/
theorem gaussian_tilt_unique (Q : Measure C(T,ℝ)) [IsProbabilityMeasure Q]
    (hG : IsGaussianProcess (fun t (f : C(T,ℝ)) ↦ f t) Q)
    (a b : T) (g drift : C(T,ℝ)) (hg : Function.Injective g)
    (hvar : 0<Var[fun f : C(T,ℝ) ↦ f b-f a;Q])
    (hcov : ∀ t : T, cov[fun f : C(T,ℝ) ↦ f t, fun f ↦ f b-f a;Q]=
      g t*Var[fun f : C(T,ℝ) ↦ f b-f a;Q]) :
    ∀ᵐ f ∂Q, ∀ s t : T, IsMaxOn ((f+drift : C(T,ℝ)) : T→ℝ) univ s → IsMaxOn ((f+drift : C(T,ℝ)) : T→ℝ) univ t → s=t := by
  classical
  let Z (f : C(T,ℝ)) := f b-f a
  let R (f : C(T,ℝ)) := f-Z f • g
  have hz : Continuous Z := (continuous_eval_const b).sub (continuous_eval_const a)
  have hr : Continuous R := continuous_id.sub (hz.smul continuous_const)
  have hZ : HasGaussianLaw Z Q := hG.hasGaussianLaw_fun_sub
  have hZlaw : Q.map Z=gaussianReal (∫ f,Z f ∂Q) (Var[Z;Q]).toNNReal := hZ.map_eq_gaussianReal
  let : NullSingletonClass (Q.map Z) := by
    rw [hZlaw]
    exact nullSingletonClass_gaussianReal (Real.toNNReal_pos.mpr hvar).ne'
  let X (t : T) (f : C(T,ℝ)) := R f t
  let Y (_ : Unit) (f : C(T,ℝ)) := Z f
  have hXY : IsGaussianProcess (Sum.elim X Y) Q := by
    apply hG.of_isGaussianProcess
    intro s
    cases s with
    | inl t =>
      let I : Finset T := {t,a,b}
      let L : (I→ℝ) →L[ℝ] ℝ :=
        { toFun := fun q ↦ q ⟨t,by simp [I]⟩-(q ⟨b,by simp [I]⟩-q ⟨a,by simp [I]⟩)*g t
          map_add' := by intro x y; simp; ring
          map_smul' := by intro c x; simp [smul_eq_mul]; ring }
      exact ⟨I,L,fun f ↦ by simp [X,R,Z,L,Finset.restrict_def,smul_eq_mul,mul_comm]⟩
    | inr u =>
      let I : Finset T := {a,b}
      let L : (I→ℝ) →L[ℝ] ℝ :=
        { toFun := fun q ↦ q ⟨b,by simp [I]⟩-q ⟨a,by simp [I]⟩
          map_add' := by intro x y; simp; ring
          map_smul' := by intro c x; simp [smul_eq_mul]; ring }
      exact ⟨I,L,fun f ↦ rfl⟩
  have hI : IndepFun (fun f t ↦ X t f) (fun f (_ : Unit) ↦ Z f) Q := by
    apply hXY.indepFun_of_covariance_eq_zero
      (fun t ↦ ((continuous_eval_const t).comp hr).measurable.aemeasurable)
      (fun _ ↦ hz.measurable.aemeasurable)
    intro t u
    have he : X t = (fun f : C(T,ℝ) ↦ f t-Z f*g t) := by ext f; simp [X,R,smul_eq_mul]
    rw [he]
    change cov[fun f : C(T,ℝ) ↦ f t-Z f*g t,Z;Q]=0
    rw [covariance_fun_sub_left (hG.hasGaussianLaw_eval t).memLp_two (hZ.memLp_two.mul_const _) hZ.memLp_two,
      covariance_mul_const_left,covariance_self,hcov t]
    all_goals try exact hz.measurable.aemeasurable
    ring
  have hI' : IndepFun (fun f : C(T,ℝ) ↦ (R f : T→ℝ)) Z Q := by
    exact hI.comp measurable_id (measurable_pi_apply ())
  have hRZ : IndepFun R Z Q := by
    apply indepFun_iff_measure_inter_preimage_eq_mul.mpr
    intro A B hA hB
    let coeF : C(T,ℝ)→T→ℝ := fun f ↦ f
    have hcomap : (inferInstance : MeasurableSpace C(T,ℝ)) =
        MeasurableSpace.comap coeF (inferInstance : MeasurableSpace (T→ℝ)) := by
      apply le_antisymm
      · rw [ContinuousMap.measurableSpace_eq_iSup_comap_eval]
        apply iSup_le
        intro t
        exact MeasurableSpace.comap_le_comap_of_eq_comp (fun g : T→ℝ ↦ g t) (measurable_pi_apply t) rfl
      · exact (Measurable.of_eval fun t ↦ ContinuousMap.measurable_eval t).comap_le
    have hA' : MeasurableSet[MeasurableSpace.comap coeF inferInstance] A := hcomap ▸ hA
    obtain ⟨A',hAm,he⟩ := MeasurableSpace.measurableSet_comap.mp hA'
    rw [← he]
    exact hI'.measure_inter_preimage_eq_mul A' B hAm hB
  have hprod := hRZ.map_prod_eq_prod_map_map hr.measurable.aemeasurable hz.measurable.aemeasurable
  let bad : Set C(T,ℝ) := {f | ∃ s t : T,s≠t ∧ IsMaxOn f univ s ∧ IsMaxOn f univ t}
  let F : C(T,ℝ)×ℝ→C(T,ℝ) := fun z ↦ z.1+drift+z.2 • g
  have hF : Continuous F := (continuous_fst.add continuous_const).add (continuous_snd.smul continuous_const)
  have hgood : ∀ᵐ z ∂(Q.map R).prod (Q.map Z), F z∉bad := by
    have hh := independent_tilt_unique g drift hg (Q.map R) (Q.map Z)
    filter_upwards [hh] with z hz'
    rintro ⟨s,t,hst,hs,ht⟩
    exact hst (hz' s t hs ht)
  rw [← hprod] at hgood
  have hgood' : ∀ᵐ f ∂Q, F (R f,Z f)∉bad :=
    (ae_map_iff (hr.measurable.prodMk hz.measurable).aemeasurable
      (measurable_nonunique_max.compl.preimage hF.measurable)).mp hgood
  filter_upwards [hgood'] with f hf s t hs ht
  have he : F (R f,Z f)=f+drift := by dsimp [F,R]; abel
  rw [he] at hf
  by_contra hh
  exact hf ⟨s,t,hh,hs,ht⟩

/-- Recover the Gaussian process and its pointwise covariance from
the exact finite-dimensional marginal law on continuous paths. -/
theorem gaussian_marginals_process [DecidableEq T] (Q : Measure C(T,ℝ)) [IsProbabilityMeasure Q]
    (C : T→T→ℝ) (hPSD : ∀ I : Finset T,(Matrix.of (fun s t : I ↦ C s t)).PosSemidef)
    (hF : ∀ I : Finset T, Q.map (fun f : C(T,ℝ) ↦ I.restrict (f : T→ℝ)) =
      RateupGaussianProcess.gaussianMarginal C I) :
    IsGaussianProcess (fun t (f : C(T,ℝ)) ↦ f t) Q ∧
      ∀ s t, cov[fun f : C(T,ℝ) ↦ f s,fun f ↦ f t;Q]=C s t := by
  classical
  have hG : IsGaussianProcess (fun t (f : C(T,ℝ)) ↦ f t) Q := by
    constructor
    intro I
    refine ⟨(continuous_pi fun t : I ↦ continuous_eval_const (t:T)).measurable.aemeasurable,?_⟩
    rw [hF I]
    unfold RateupGaussianProcess.gaussianMarginal
    let μ := multivariateGaussian (0:EuclideanSpace ℝ I) (Matrix.of (fun s t : I ↦ C s t))
    have H : HasGaussianLaw id μ := IsGaussian.hasGaussianLaw_id
    let L : EuclideanSpace ℝ I →L[ℝ] (I→ℝ) :=
      { toFun := fun x ↦ WithLp.ofLp x
        map_add' := by simp
        map_smul' := by simp }
    exact (H.map L).isGaussian_map
  refine ⟨hG,?_⟩
  intro s t
  let I : Finset T := {s,t}
  let r : C(T,ℝ)→I→ℝ := fun f ↦ I.restrict (f:T→ℝ)
  let i : I := ⟨s,by simp [I]⟩
  let j : I := ⟨t,by simp [I]⟩
  have hr : Measurable r := (continuous_pi fun u : I ↦ continuous_eval_const (u:T)).measurable
  have hem (i : I) : AEStronglyMeasurable (fun v : I→ℝ ↦ v i) (Q.map r) :=
    (continuous_apply i).measurable.aestronglyMeasurable
  have H := covariance_map_fun (X:=fun v : I→ℝ ↦ v i) (Y:=fun v : I→ℝ ↦ v j)
    (hem i) (hem j) hr.aemeasurable
  change cov[fun v : I→ℝ ↦ v i,fun v ↦ v j;Q.map r]=cov[fun f : C(T,ℝ) ↦ f s,fun f ↦ f t;Q] at H
  rw [show Q.map r=RateupGaussianProcess.gaussianMarginal C I from hF I] at H
  rw [← H]
  unfold RateupGaussianProcess.gaussianMarginal
  let μ := multivariateGaussian (0:EuclideanSpace ℝ I) (Matrix.of (fun s t : I ↦ C s t))
  have H' := covariance_map_fun (μ:=μ) (Z:=fun v : EuclideanSpace ℝ I ↦ WithLp.ofLp v)
    (X:=fun v : I→ℝ ↦ v i) (Y:=fun v : I→ℝ ↦ v j)
    ((continuous_apply i).measurable.aestronglyMeasurable)
    ((continuous_apply j).measurable.aestronglyMeasurable) ((PiLp.continuous_ofLp 2 _).measurable.aemeasurable)
  change cov[fun v : I→ℝ ↦ v i,fun v ↦ v j;μ.map (fun v : EuclideanSpace ℝ I ↦ WithLp.ofLp v)]=_ at H'
  rw [show ((MeasurableEquiv.toLp 2 (I→ℝ)).symm : EuclideanSpace ℝ I→I→ℝ)=(fun v ↦ WithLp.ofLp v) from rfl,H']
  exact covariance_eval_multivariateGaussian (hPSD I) i j

section Fractional
local notation "K" => Metric.closedBall (0:ℝ) 1

/-- On the unit interval, fractional-Brownian covariance admits a
strictly increasing regression direction from the end-to-end increment. -/
theorem fractional_argmax_unique (Q : Measure C(K,ℝ)) [IsProbabilityMeasure Q]
    {q J : ℝ} (hq : 0<q) (hJ : 0<J)
    (hG : IsGaussianProcess (fun t (f : C(K,ℝ)) ↦ f t) Q)
    (hCov : ∀ s t : K, cov[fun f : C(K,ℝ) ↦ f s,fun f ↦ f t;Q]=
      J*(|(s:ℝ)|^q+|(t:ℝ)|^q-|(s:ℝ)-(t:ℝ)|^q)/2)
    (drift : C(K,ℝ)) :
    ∀ᵐ f ∂Q, ∀ s t : K, IsMaxOn ((f+drift : C(K,ℝ)) : K→ℝ) univ s →
      IsMaxOn ((f+drift : C(K,ℝ)) : K→ℝ) univ t → s=t := by
  let a : K := ⟨-1,by norm_num [mem_closedBall,Real.dist_eq]⟩
  let b : K := ⟨1,by norm_num [mem_closedBall,Real.dist_eq]⟩
  let g : C(K,ℝ) :=
    ⟨fun t ↦ (|(t:ℝ)+1|^q-|(t:ℝ)-1|^q)/(2*2^q),
      (((continuous_rpow_const hq.le).comp (continuous_subtype_val.add continuous_const).abs).sub
        ((continuous_rpow_const hq.le).comp (continuous_subtype_val.sub continuous_const).abs)).div_const _⟩
  have hmono : StrictMono (fun t : K ↦ g t) := by
    intro s t hst
    have hst' : (s:ℝ)<(t:ℝ) := hst
    have hs : |(s:ℝ)|≤1 := by have H : dist (s:ℝ) 0≤1 := s.property; simpa [Real.dist_eq] using H
    have ht : |(t:ℝ)|≤1 := by have H : dist (t:ℝ) 0≤1 := t.property; simpa [Real.dist_eq] using H
    have hs' := abs_le.mp hs
    have ht' := abs_le.mp ht
    change (|(s:ℝ)+1|^q-|(s:ℝ)-1|^q)/(2*2^q)<(_- _)/(2*2^q)
    rw [abs_of_nonneg (by linarith : 0≤(s:ℝ)+1),abs_of_nonneg (by linarith : 0≤(t:ℝ)+1),
      abs_of_nonpos (by linarith : (s:ℝ)-1≤0),abs_of_nonpos (by linarith : (t:ℝ)-1≤0)]
    apply (div_lt_div_iff_of_pos_right (by positivity : 0<2*(2:ℝ)^q)).mpr
    have h₁ := rpow_lt_rpow (by linarith : 0≤(s:ℝ)+1) (by linarith : (s:ℝ)+1<(t:ℝ)+1) hq
    have h₂ := rpow_lt_rpow (by linarith : 0≤-((t:ℝ)-1)) (by linarith : -((t:ℝ)-1)< -((s:ℝ)-1)) hq
    linarith
  have hvar : Var[fun f : C(K,ℝ) ↦ f b-f a;Q]=J*2^q := by
    rw [← covariance_self (by fun_prop : AEMeasurable (fun f : C(K,ℝ) ↦ f b-f a) Q)]
    have hh := covariance_sub_sub (hG.hasGaussianLaw_eval b).memLp_two (hG.hasGaussianLaw_eval a).memLp_two
        (hG.hasGaussianLaw_eval b).memLp_two (hG.hasGaussianLaw_eval a).memLp_two
    simp only [Pi.sub_def] at hh
    rw [hh,hCov b b,hCov b a,hCov a b,hCov a a]
    norm_num [a,b,zero_rpow hq.ne']
    ring
  apply gaussian_tilt_unique Q hG a b g drift hmono.injective (by rw [hvar]; positivity)
  intro t
  rw [covariance_fun_sub_right (hG.hasGaussianLaw_eval t).memLp_two (hG.hasGaussianLaw_eval b).memLp_two
    (hG.hasGaussianLaw_eval a).memLp_two,hCov t b,hCov t a,hvar]
  change J*(|(t:ℝ)|^q+|(1:ℝ)|^q-|(t:ℝ)-1|^q)/2-
    J*(|(t:ℝ)|^q+|(-1:ℝ)|^q-|(t:ℝ)-(-1)|^q)/2=
    ((|(t:ℝ)+1|^q-|(t:ℝ)-1|^q)/(2*2^q))*(J*2^q)
  rw [sub_neg_eq_add]
  norm_num
  field_simp
  ring

end Fractional

end Asymptotics.RateupArgmaxUnique
end
