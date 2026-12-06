module

public import Asymptotics.Families.LeftGammaRace
public import Asymptotics.Families.SupportCompactSelector
import all Asymptotics.Families.Gamma

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGammaSelect
open LeftGammaRace Twopiece4GedProfilePath

noncomputable def clamp (a : ℝ) (q : ℝ×ℝ) := (max (a/2) q.1,max 0 q.2)

theorem normalizedLog_continuous {n : ℕ} (hn : 0<n) :
    Continuous (fun z : (Fin n→ℝ)×ℝ ↦ max 0 z.2*log (normalizedSum hn z.1 (max 0 z.2))) := by
  apply continuous_iff_continuousAt.mpr
  intro z
  let t : (Fin n→ℝ)×ℝ→ℝ := fun z ↦ max 0 z.2
  have ht : Continuous t := continuous_const.max continuous_snd
  change ContinuousAt (fun z ↦ t z*log (normalizedSum hn z.1 (t z))) z
  by_cases hz : t z=0
  · change Tendsto _ _ (𝓝 (t z*log (normalizedSum hn z.1 (t z))))
    rw [hz,zero_mul]
    have hlim := ht.continuousAt (x:=z) |>.tendsto.mul_const (log (n:ℝ))
    rw [hz,zero_mul] at hlim
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    · exact Eventually.of_forall fun w ↦ mul_nonneg (le_max_left _ _) (log_nonneg (normalizedSum_bounds hn w.1 (le_max_left 0 w.2)).1)
    · exact Eventually.of_forall fun w ↦ mul_le_mul_of_nonneg_left
        (log_le_log (zero_lt_one.trans_le (normalizedSum_bounds hn w.1 (le_max_left 0 w.2)).1)
          (normalizedSum_bounds hn w.1 (le_max_left 0 w.2)).2) (le_max_left _ _)
  · have hs : ContinuousAt (fun w : (Fin n→ℝ)×ℝ ↦ normalizedSum hn w.1 (t w)) z := by
      unfold normalizedSum
      change Tendsto _ _ _
      apply tendsto_finsetSum
      intro i _
      apply continuous_exp.continuousAt.comp
      exact (((first_continuous hn).comp continuous_fst).continuousAt.sub
        ((continuous_apply i).comp continuous_fst).continuousAt).div ht.continuousAt hz
    exact ht.continuousAt.mul (hs.log (zero_lt_one.trans_le (normalizedSum_bounds hn z.1 (le_max_left 0 z.2)).1).ne')

theorem clamped_continuous {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) :
    Continuous (fun z : (Fin n→ℝ)×(ℝ×ℝ) ↦ profiled hn a z.1 (clamp a z.2)) := by
  let A : (Fin n→ℝ)×(ℝ×ℝ)→ℝ := fun z ↦ max (a/2) z.2.1
  let e : (Fin n→ℝ)×(ℝ×ℝ)→ℝ := fun z ↦ max 0 z.2.2
  let marks : (Fin n→ℝ)×(ℝ×ℝ)→(Fin n→ℝ) := fun z ↦ rawMarks a z.1
  have hA : Continuous A := continuous_const.max continuous_snd.fst
  have he : Continuous e := continuous_const.max continuous_snd.snd
  have hm : Continuous marks := by
    apply continuous_pi
    intro i
    exact continuous_const.mul ((continuous_apply i).comp continuous_fst)
  have hAp (z : (Fin n→ℝ)×(ℝ×ℝ)) : 0<A z := (half_pos ha).trans_le (le_max_left _ _)
  have hc := hA.div_const a
  have hr := hc.mul he
  have hg : Continuous (fun z ↦ gammaTerm n (A z/a*e z)) := by
    apply continuous_iff_continuousAt.mpr
    intro z
    unfold gammaTerm
    have hp : 0<1+(A z/a*e z)/(n:ℝ) := by
      have H := div_nonneg (mul_nonneg (div_pos (hAp z) ha).le (le_max_left 0 z.2.2)) (Nat.cast_nonneg n)
      linarith
    have H : ContinuousAt (log ∘ Gamma) (1+A z/a*e z/n) := (Asymptotics.Gamma.analyticAt_logGamma hp).continuousAt
    have hh : ContinuousAt (fun w : (Fin n→ℝ)×(ℝ×ℝ) ↦ 1+A w/a*e w/n) z := ((hr.div_const (n:ℝ)).const_add 1).continuousAt
    exact (H.comp (f:=fun w : (Fin n→ℝ)×(ℝ×ℝ) ↦ 1+A w/a*e w/n) hh).const_mul _
  have hs : Continuous (fun z ↦ ∑ i : Fin n,(log (A z)-A z*z.1 i)) :=
    continuous_finsetSum _ fun i _ ↦ (hA.log fun z ↦ (hAp z).ne').sub (hA.mul ((continuous_apply i).comp continuous_fst))
  have hlog : Continuous (fun z ↦ e z*log (normalizedSum hn (marks z) (e z))) :=
    (normalizedLog_continuous hn).comp (hm.prodMk continuous_snd.snd)
  unfold profiled localCriterion
  change Continuous (fun z ↦ (∑ i : Fin n,(log (A z)-A z*z.1 i)) +
    (A z/a*first hn (marks z)+gammaTerm n (A z/a*e z)+A z/a*e z*log (A z/a*e z)-
      A z/a*e z-A z/a*e z*log (normalizedSum hn (marks z) (e z))))
  simp_rw [mul_assoc (A _/a) (e _) (log (normalizedSum hn _ _))]
  exact hs.add (((((hc.mul ((first_continuous hn).comp hm)).add hg).add
    (continuous_mul_log.comp hr)).sub hr).sub (hc.mul hlog))

#print axioms clamped_continuous

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {a : ℝ}

noncomputable def rectangle (a : ℝ) (n : ℕ) : Set (ℝ×ℝ) := Icc (a/2) (2*a) ×ˢ Icc (0:ℝ) (4*(n:ℝ))

theorem rectangle_mem {n : ℕ} (ha : 0<a) :
    (a,0)∈rectangle a n := by
  unfold rectangle
  exact ⟨⟨by linarith,by linarith⟩,⟨le_rfl,by positivity⟩⟩

theorem rectangle_subset (ha : 0<a) (n : ℕ) : rectangle a n⊆profileDomain :=
  fun _ h ↦ ⟨(half_pos ha).trans_le h.1.1,h.2.1⟩

theorem clamp_eq {n : ℕ} {q : ℝ×ℝ} (hq : q∈rectangle a n) : clamp a q=q :=
  Prod.ext (max_eq_right hq.1.1) (max_eq_right hq.2.1)

theorem sharp_max {n : ℕ} (hn : 0<n) (ha : 0<a) (s : IIDSample P (expMeasure a))
    (w : Ω) (hB : 0<Threshold.exponentialShape s n w) {A : ℝ} (hA : 0<A) :
    profiled hn a (fun i : Fin n ↦ s.obs i w) (A,0)≤
      profiled hn a (fun i : Fin n ↦ s.obs i w) (Threshold.exponentialShape s n w,0) := by
  let B := Threshold.exponentialShape s n w
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  let M := contact hn a d
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hgap : B⁻¹=(∑ i,d i)/(n:ℝ)+M := by
    unfold B Threshold.exponentialShape Threshold.exponentialGapMean
    rw [inv_inv]
    unfold empiricalMean M
    rw [contact_sample hn ha s w,Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ s.obs i w)]
    simp only [id_eq,smul_eq_mul]
    ring
  have hsum : (∑ i,d i)+(n:ℝ)*M=(n:ℝ)/B := by
    have H := congrArg (fun z : ℝ ↦ (n:ℝ)*z) hgap
    change (n:ℝ)*B⁻¹=(n:ℝ)*((∑ i,d i)/(n:ℝ)+M) at H
    rw [mul_add,mul_div_cancel₀ _ hnR.ne'] at H
    linarith only [H,show (n:ℝ)/B=n*B⁻¹ by rfl]
  have hB' : 0<B := hB
  have hlog := log_le_sub_one_of_pos (div_pos hA hB')
  rw [log_div hA.ne' hB'.ne'] at hlog
  simp only [profile_sharp hn ha,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum,Finset.sum_neg_distrib]
  change (n:ℝ)*log A+A*(-(∑ i,d i)-(n:ℝ)*M)≤
    (n:ℝ)*log B+B*(-(∑ i,d i)-(n:ℝ)*M)
  rw [show -(∑ i,d i)-(n:ℝ)*M= -(n:ℝ)/B by linarith only [hsum,show -(n:ℝ)/B= -((n:ℝ)/B) by ring]]
  have h := mul_le_mul_of_nonneg_left hlog hnR.le
  have he : B*(-(n:ℝ)/B)= -n := by have h : B≠0 := hB'.ne'; field_simp [h]
  rw [he]
  linarith only [h,show (n:ℝ)*(A/B-1)= -(A*(-(n:ℝ)/B))-n by ring]

/-- Uniform localization for all competitive positive-width points,
not only pre-existing maximizers. Together with the sharp maximum
this supplies a deterministic compact search set with high probability. -/
theorem compact_search (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n), w∈G n → ∀ q∈rectangle a n,
        IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) (rectangle a n) q →
        IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) profileDomain q := by
  obtain ⟨G,hG,hb⟩ := GenGammaFreePowerConfine.free_competitors_near ha s (a/2) 2 (by positivity) (by norm_num)
  obtain ⟨H,hH,ho⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let J (n : ℕ) := {w | |Threshold.exponentialShape s n w-a|<a/2}
  have hj : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (sharp_consistent ha s) (a/2) (by positivity)
    simpa only [J,Set.compl_setOf,not_lt,Real.dist_eq] using h
  refine ⟨fun n ↦ (G n∩H n)∩J n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hH) hj,?_⟩
  intro n w hn hw q hq hfit z hz
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  have hB := abs_lt.mp (show |Threshold.exponentialShape s n w-a|<a/2 from hw.2)
  have hBpos : 0<Threshold.exponentialShape s n w := by linarith [hB.1]
  have hBrect : (Threshold.exponentialShape s n w,0)∈rectangle a n :=
    ⟨⟨by linarith [hB.1],by linarith [hB.2]⟩,⟨le_rfl,by positivity⟩⟩
  change profiled hn a d z≤profiled hn a d q
  rcases lt_or_eq_of_le hz.2 with he|he
  · by_contra! hbad
    have htrue : (∑ i,(log a-a*d i))≤profiled hn a d q := by
      have H := hfit (rectangle_mem (n:=n) ha)
      change profiled hn a d (a,0)≤profiled hn a d q at H
      apply le_trans _ H
      rw [profile_sharp hn ha]
      have hc : contact hn a d≤0 := by
        unfold contact
        apply div_nonpos_of_nonpos_of_nonneg _ (by positivity)
        obtain ⟨j,hj⟩ := first_witness hn (rawMarks a d)
        rw [hj]
        exact neg_nonpos.mpr (mul_nonneg (by positivity) ((ho n w hw.1.2).1 j).le)
      apply Finset.sum_le_sum
      intro i _
      nlinarith [mul_nonpos_of_nonneg_of_nonpos ha.le hc]
    have hval := htrue.trans hbad.le
    rw [profiled_finite hn ha d hz he] at hval
    have hp := finiteParam_domain hn ha d hz he
    have hh := hb n w hn hw.1.1 _ hp.1 hval
    have hc := finiteParam_coordinates hn ha d hz he
    have hA : |z.1-a|<a/2 := by simpa only [hc.1] using hh.2.2
    have hA' := abs_lt.mp hA
    have hk : z.1/a*z.2/(n:ℝ)≤1 := by
      rw [← hc.2]
      exact (div_le_iff₀ (sq_pos_of_pos hp.2)).mpr (by nlinarith [hh.1,sq_nonneg ((finiteParam hn a d z) 2-2)])
    have hzA : a/2≤z.1 := by linarith [hA'.1]
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have heq : z.1/a*z.2≤n := (div_le_iff₀ hnR).mp hk |>.trans_eq (one_mul _)
    have hc' : 1/2≤z.1/a := (le_div_iff₀ ha).mpr (by linarith)
    have hzE : z.2≤4*n := by
      nlinarith only [mul_le_mul_of_nonneg_right hc' he.le,heq,hnR]
    have hzrect : z∈rectangle a n := ⟨⟨hzA,by linarith [hA'.2]⟩,⟨he.le,hzE⟩⟩
    exact hbad.not_ge (hfit hzrect)
  · have hzz : z=(z.1,0) := Prod.ext rfl he.symm
    rw [hzz]
    exact (sharp_max hn ha s w hBpos hz.1).trans (hfit hBrect)

#print axioms compact_search

/-- A measurable maximizing estimator exists for the closed profile,
with probability tending to one. This is not an assumption about a
selection from a noncompact argmax correspondence. -/
theorem exists_closed_fit (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω (ℝ×ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) := by
  classical
  have H (n : ℕ) (hn : 0<n) : ∃ f : (Fin n→ℝ)→(ℝ×ℝ),Measurable f ∧
      ∀ d, f d∈rectangle a n ∧ IsMaxOn (profiled hn a d) (rectangle a n) (f d) := by
    obtain ⟨f,hf,hmax⟩ := SupportCompactSelector.exists_measurable_argmax
      (L:=fun d q ↦ profiled hn a d (clamp a q))
      (isCompact_Icc.prod isCompact_Icc : IsCompact (rectangle a n))
      ⟨(a,0),rectangle_mem ha⟩ (clamped_continuous hn ha)
    refine ⟨f,hf,fun d ↦ ⟨(hmax d).1,?_⟩⟩
    intro q hq
    have hh := (hmax d).2 hq
    change profiled hn a d (clamp a q)≤profiled hn a d (clamp a (f d)) at hh
    change profiled hn a d q≤profiled hn a d (f d)
    simpa only [clamp_eq hq,clamp_eq (hmax d).1] using hh
  let D (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w
  have hD (n : ℕ) : AEMeasurable (D n) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let m : EstimatorSequence Ω (ℝ×ℝ) :=
    ⟨fun n w ↦ if hn : 0<n then (H n hn).choose ((hD n).mk (D n) w) else (a,0),
      fun n ↦ by
        split
        · exact (H n ‹0<n›).choose_spec.1.comp (hD n).measurable_mk
        · exact measurable_const⟩
  refine ⟨m,?_⟩
  obtain ⟨G,hG,hB⟩ := compact_search ha s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hDae := (hD n).ae_eq_mk
  have hnull : P {w | D n w≠(hD n).mk (D n) w}=0 := by
    rw [EventuallyEq,ae_iff] at hDae
    exact hDae
  have hU := measure_union_le (μ:=P) (G n)ᶜ {w | D n w≠(hD n).mk (D n) w}
  rw [hnull,add_zero] at hU
  apply le_trans _ hU
  apply measure_mono
  intro w hw
  by_contra! hh
  have hg : w∈G n := not_not.mp (fun h ↦ hh (Or.inl h))
  have hd : D n w=(hD n).mk (D n) w := not_not.mp (fun h ↦ hh (Or.inr h))
  have he : m.estimate n w=(H n hn).choose (D n w) := by
    simp only [m,dif_pos hn,← hd]
  have hfit := (H n hn).choose_spec.2 (D n w)
  exact hw (fun h ↦ by rw [he]; exact ⟨rectangle_subset ha n hfit.1,hB n w hn hg _ hfit.1 hfit.2⟩)

#print axioms exists_closed_fit
end Asymptotics.LeftGammaSelect
