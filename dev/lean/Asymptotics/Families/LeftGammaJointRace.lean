module

public import Asymptotics.Families.LeftGammaRace
public import TauCeti.Probability.StrongLaw
public import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
public import TauCeti.Probability.Independence.InfinitePi

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGammaJointRace
open LeftGammaRace Twopiece4GedPathLaw Twopiece4GedProfilePath Twopiece4GedRaceConvergence
open Twopiece4UniformSoftmin Twopiece4ExponentialRace

def even (w : ℕ→ℝ) : ℕ→ℝ := fun j ↦ w (2*j)
def odd (w : ℕ→ℝ) : ℕ→ℝ := fun j ↦ w (2*j+1)

def splice (n : ℕ) (w : ℕ→ℝ) : ℕ→ℝ :=
  fun j ↦ if j<Nat.sqrt n then even w j else odd w j

theorem even_meas : Measurable even := Measurable.of_eval fun j ↦ measurable_pi_apply (2*j)
theorem odd_meas : Measurable odd := Measurable.of_eval fun j ↦ measurable_pi_apply (2*j+1)
theorem splice_meas (n : ℕ) : Measurable (splice n) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i<Nat.sqrt n <;> simp [splice,h,even,odd,measurable_pi_apply]

theorem even_law : stdExpSpace.map even=stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  unfold even
  rw [stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj (show Function.Injective (fun j : ℕ ↦ 2*j) by intro i j h; dsimp at h; omega)]
theorem odd_law : stdExpSpace.map odd=stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  unfold odd
  rw [stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj (show Function.Injective (fun j : ℕ ↦ 2*j+1) by intro i j h; dsimp at h; omega)]

theorem even_odd_law : stdExpSpace.map (fun w ↦ (even w,odd w))=stdExpSpace.prod stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have H := TauCeti.Probability.infinitePi_map_pair_comp (fun _ : ℕ ↦ expMeasure 1)
    (e:=fun j : ℕ ↦ 2*j) (g:=fun j : ℕ ↦ 2*j+1)
    (by intro i j h; dsimp at h; omega) (by rw [Set.disjoint_left]; rintro z ⟨i,rfl⟩ ⟨j,h⟩; dsimp at h ⊢; omega)
  have he := even_law
  rw [stdExpSpace_def] at he ⊢
  unfold even at he ⊢
  unfold odd
  rw [he] at H
  exact H

theorem splice_law (n : ℕ) : stdExpSpace.map (splice n)=stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  let f (j : ℕ) := if j<Nat.sqrt n then 2*j else 2*j+1
  have hf : Function.Injective f := by
    intro i j h
    unfold f at h
    split at h <;> split at h <;> omega
  have he : splice n=fun w j ↦ w (f j) := by
    funext w j; unfold splice f even odd; split <;> simp_all
  rw [he,stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj hf]

theorem sqrt_tends : Tendsto (fun n : ℕ ↦ Nat.sqrt n) atTop atTop := by
  refine tendsto_atTop.2 fun k ↦ ?_
  filter_upwards [eventually_ge_atTop (k*k)] with n hn
  exact Nat.le_sqrt.mpr hn

theorem splice_gap_eq (n : ℕ) (w : ℕ→ℝ) (i : ℕ) (hi : i+1<Nat.sqrt n) :
    raceGap n (splice n w) i=raceGap n (even w) i := by
  unfold raceGap
  apply Finset.sum_congr rfl
  intro j hj
  have hj' := Finset.mem_range.mp hj
  simp [splice,show j+1<Nat.sqrt n by omega]

theorem splice_prefix_gap (n : ℕ) (w : ℕ→ℝ) (i : ℕ) (hi : i+1<Nat.sqrt n) :
    gap (splice n w) i=gap (even w) i := by
  unfold gap
  apply Finset.sum_congr rfl
  intro j hj
  have hj' := Finset.mem_range.mp hj
  simp [splice,show j+1<Nat.sqrt n by omega]

theorem gap_mono {x : ℕ→ℝ} (hx : ∀ j,0<x j) : Monotone (gap x) := by
  intro i j hij
  unfold gap
  exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_subset_range.mpr (by omega))
    (fun i _ _ ↦ (hx _).le)

theorem race_tail_diff {n : ℕ} {R : ℝ} (hR : 0<R) (w : ℕ→ℝ)
    (hw : ∀ j,0<w j) (hk : 2≤Nat.sqrt n) {τ : ℝ} (hτ : τ∈Icc 0 R) :
    |raceTail n (splice n w) τ-raceTail n (even w) τ|≤
        n*exp (-gap (even w) (Nat.sqrt n-2)/R) := by
  let k := Nat.sqrt n
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<splice n w j := by intro j; unfold splice even odd; split <;> apply hw
  have he : gap (splice n w) (k-2)=gap (even w) (k-2) :=
    splice_prefix_gap n w _ (by omega)
  unfold raceTail
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ i∈Finset.range (n-1),exp (-gap (even w) (k-2)/R) := by
      apply Finset.sum_le_sum
      intro i hi
      by_cases h : i+1<k
      · have H := splice_gap_eq n w i h
        simp [raceTerm,H, (exp_pos _).le]
      · have hb : k - 2 ≤ i := by omega
        have heven := (raceTerm_bound hx hR n i hτ)
        have hsplice := (raceTerm_bound hy hR n i hτ)
        have h1 : raceTerm n (even w) i τ≤exp (-gap (even w) (k-2)/R) :=
          (heven.2.1.trans heven.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (gap_mono hx hb)) hR.le))
        have h2 : raceTerm n (splice n w) i τ≤exp (-gap (even w) (k-2)/R) :=
          (hsplice.2.1.trans hsplice.2.2).trans (exp_le_exp.mpr
            (div_le_div_of_nonneg_right (neg_le_neg (by rw [← he]; exact gap_mono hy hb)) hR.le))
        exact abs_le.mpr ⟨by linarith [heven.1,hsplice.1],by linarith [heven.1,hsplice.1]⟩
    _ ≤ _ := by simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]; gcongr; exact Nat.sub_le _ _

#print axioms race_tail_diff

theorem splice_tail_vanishes {R : ℝ} (hR : 0<R) (w : ℕ→ℝ)
    (hw : ∀ j,0<w j) (hg : (headTail (even w)).1∈goodTail) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-gap (even w) (Nat.sqrt n-2)/R)) atTop (𝓝 0) := by
  have hK := (tendsto_natCast_atTop_atTop (R:=ℝ)).comp sqrt_tends
  let u (n : ℕ) := (Nat.sqrt n:ℝ)/(2*R)
  have hu : Tendsto u atTop atTop := hK.atTop_div_const (by positivity)
  have hlim := (tendsto_pow_mul_exp_neg_atTop_nhds_zero 2).comp hu
  have hlim' : Tendsto (fun n : ℕ ↦ (16*R^2*exp (1/R))*(u n)^2*exp (-u n)) atTop (𝓝 0) := by
    have H := hlim.const_mul (16*R^2*exp (1/R))
    rw [mul_zero] at H
    refine H.congr fun n ↦ ?_
    simp only [Function.comp_apply]
    ring
  obtain ⟨N,hN⟩ := hg
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim'
    (Eventually.of_forall fun _ ↦ by positivity)
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop (N+2))] with n hn
  let k := Nat.sqrt n
  have hk : 2≤k := by omega
  have hgap : ((k:ℝ)-2)/2≤gap (even w) (k-2) := by
    rw [gap_eq (even w) (fun j ↦ hw (2*j)) (k-2)]
    have H := hN (k-2) (by omega)
    rw [Nat.cast_sub hk] at H
    have hh : 0<even w 1 := hw 2
    linarith
  have hkpos : (1:ℝ)≤k := by exact_mod_cast (show 1≤k by omega)
  have hnk : n < (k+1)^2 := by
    simpa [k,pow_two,Nat.succ_eq_add_one] using Nat.lt_succ_sqrt n 
  have hnk' : (n:ℝ)≤(k+1:ℝ)^2 := by exact_mod_cast hnk.le
  have hn' : (n:ℝ)≤4*(k:ℝ)^2 := by nlinarith only [hnk',hkpos,sq_nonneg ((k:ℝ)-1)]
  have he : exp (-gap (even w) (k-2)/R)≤exp (1/R)*exp (-u n) := by
    rw [← exp_add]
    apply exp_le_exp.mpr
    unfold u
    change -gap (even w) (k-2)/R≤1/R- (k:ℝ)/(2*R)
    apply (le_trans (div_le_div_of_nonneg_right (neg_le_neg hgap) hR.le))
    field_simp
    ring_nf
    rfl
  calc
    _ ≤ 4*(k:ℝ)^2*(exp (1/R)*exp (-u n)) :=
      mul_le_mul hn' he (exp_pos _).le (by positivity)
    _ = _ := by unfold u; change _=16*R^2*exp (1/R)*((k:ℝ)/(2*R))^2*exp (-((k:ℝ)/(2*R))); field_simp; ring

theorem splice_path_limit {R : ℝ} (hR : 0<R) :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ racePath R n (splice n w)) atTop
      (𝓝 (poissonPath R hR (headTail (even w)))) := by
  have hgood : ∀ᵐ w ∂stdExpSpace,(headTail (even w)).1∈goodTail := by
    exact ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ (headTail x).1∈goodTail) even_meas.aemeasurable (by rw [even_law]; exact tail_good)
  have hC : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ racePath R n (even w)) atTop
      (𝓝 (poissonPath R hR (headTail (even w)))) := by
    exact ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ Tendsto (fun n ↦ racePath R n x) atTop (𝓝 (poissonPath R hR (headTail x)))) even_meas.aemeasurable (by rw [even_law]; exact coupled_path_limit hR)
  filter_upwards [raw_positive,hgood,hC] with w hw hg hconv
  apply hconv.congr_dist
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hvan := splice_tail_vanishes hR w hw hg
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop 2),
    hvan.eventually (Iio_mem_nhds (show 0<ε/(2*R) by positivity)),
    eventually_gt_atTop (0:ℕ)] with n hk hn hn0
  rw [Real.dist_eq,sub_zero,abs_of_nonneg dist_nonneg,dist_comm,dist_eq_norm]
  apply lt_of_le_of_lt _ (half_lt_self hε)
  rw [ContinuousMap.norm_le _ (half_pos hε).le]
  intro τ
  have hx : ∀ j,0<even w j := fun j ↦ hw _
  have hy : ∀ j,0<splice n w j := by intro j; unfold splice even odd; split <;> apply hw
  have he : splice n w 0=even w 0 := by unfold splice; rw [if_pos (by omega)]
  rw [ContinuousMap.sub_apply,racePath,path_eval hn0,racePath,path_eval hn0,Real.norm_eq_abs]
  by_cases hz : (τ:ℝ)=0
  · simp only [hz,criterion_zero,first_race hn0 _ hx,first_race hn0 _ hy,he,sub_self,abs_zero]
    positivity
  have ht : 0<(τ:ℝ) := lt_of_le_of_ne τ.property.1 (Ne.symm hz)
  rw [criterion,first_race hn0 _ hy,race_normalized hn0 _ hy ht,criterion,first_race hn0 _ hx,
    race_normalized hn0 _ hx ht,he]
  rw [show even w 0+gammaTerm n τ+τ*log τ-τ-τ*log (1+raceTail n (splice n w) τ)-
    (even w 0+gammaTerm n τ+τ*log τ-τ-τ*log (1+raceTail n (even w) τ)) =
      -(τ*(log (1+raceTail n (splice n w) τ)-log (1+raceTail n (even w) τ))) by ring]
  rw [abs_neg,abs_mul,abs_of_pos ht]
  have ha : 0≤raceTail n (splice n w) τ := Finset.sum_nonneg fun i _ ↦ (raceTerm_bound hy hR n i τ.property).1
  have hb : 0≤raceTail n (even w) τ := Finset.sum_nonneg fun i _ ↦ (raceTerm_bound hx hR n i τ.property).1
  have h := (normalized_log_lip ha hb).trans (race_tail_diff hR w hw hk τ.property)
  apply le_of_lt
  calc
    _ ≤ R*((n:ℝ)*exp (-gap (even w) (Nat.sqrt n-2)/R)) :=
      mul_le_mul τ.property.2 h (abs_nonneg _) hR.le
    _ < R*(ε/(2*R)) := mul_lt_mul_of_pos_left hn hR
    _ = _ := by field_simp

#print axioms splice_path_limit

noncomputable def bulk (n : ℕ) (x : ℕ→ℝ) := (sqrt n)⁻¹*(∑ i∈Finset.range n,x i-(n:ℝ))
theorem bulk_meas (n : ℕ) : Measurable (bulk n) := by
  unfold bulk
  exact ((Finset.measurable_fun_sum _ fun i _ ↦ measurable_pi_apply i).sub_const _).const_mul _

theorem arrival_total {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) :
    ∑ i,arrivals n (1/(n:ℝ)) x i=(n:ℝ)*∑ i,x i := by
  simp_rw [arrivals_sum]
  rw [Finset.sum_comm,Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro j _
  rw [← Finset.sum_filter,Finset.sum_const,nsmul_eq_mul]
  have he : Finset.univ.filter (fun i : Fin n ↦ j ≤ i)=Finset.Ici j := by ext i; simp
  rw [he,Fin.card_Ici]
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hj : 0<((n-j.val:ℕ):ℝ) := Nat.cast_pos.mpr (Nat.sub_pos_of_lt j.isLt)
  field_simp [hnR.ne',hj.ne']

theorem raw_mean_ae : ∀ᵐ x ∂stdExpSpace,
    Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹*∑ i∈Finset.range n,x i) atTop (𝓝 1) := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure 1) := by
    simpa [id] using TauCeti.Probability.integrable_pow_expMeasure (r:=1) one_pos 1
  have H := TauCeti.Probability.strong_law_ae_infinitePi (expMeasure 1) hi
  rw [TauCeti.Probability.integral_id_expMeasure one_pos,inv_one] at H
  simpa only [stdExpSpace_def,id_eq,smul_eq_mul] using H

theorem splice_bulk_diff (n : ℕ) (w : ℕ→ℝ) :
    bulk n (splice n w)-bulk n (odd w)=
      (sqrt n)⁻¹*(∑ i∈Finset.range (Nat.sqrt n),(even w i-odd w i)) := by
  unfold bulk
  rw [← mul_sub]
  congr 1
  rw [sub_sub_sub_cancel_right,← Finset.sum_sub_distrib]
  rw [← Finset.sum_subset (Finset.range_subset_range.mpr (Nat.sqrt_le_self n))]
  · apply Finset.sum_congr rfl
    intro i hi
    simp [splice,Finset.mem_range.mp hi]
  · intro i hi hnot
    simp [splice,show ¬i<Nat.sqrt n from fun h ↦ hnot (Finset.mem_range.mpr h)]

theorem splice_bulk_ae : ∀ᵐ w ∂stdExpSpace,
    Tendsto (fun n ↦ bulk n (splice n w)-bulk n (odd w)) atTop (𝓝 0) := by
  let F (w : ℕ→ℝ) := fun n : ℕ ↦ (n:ℝ)⁻¹*∑ i∈Finset.range n,w i
  have he : ∀ᵐ w ∂stdExpSpace,Tendsto (F (even w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ Tendsto (F x) atTop (𝓝 1)) even_meas.aemeasurable (by rw [even_law]; exact raw_mean_ae)
  have ho : ∀ᵐ w ∂stdExpSpace,Tendsto (F (odd w)) atTop (𝓝 1) :=
    ae_of_ae_map (μ:=stdExpSpace) (p:=fun x ↦ Tendsto (F x) atTop (𝓝 1)) odd_meas.aemeasurable (by rw [odd_law]; exact raw_mean_ae)
  filter_upwards [he,ho] with w hw hv
  have H := (hw.sub hv).comp sqrt_tends
  rw [sub_self] at H
  apply tendsto_zero_iff_norm_tendsto_zero.mpr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (show Tendsto _ _ (𝓝 (0:ℝ)) from by simpa only [norm_zero] using H.norm)
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [sqrt_tends.eventually (eventually_ge_atTop 1),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hk : 0<(Nat.sqrt n:ℝ) := Nat.cast_pos.mpr hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hk' : (Nat.sqrt n:ℝ)≤sqrt (n:ℝ) := by
    apply le_sqrt (by positivity) (by positivity) |>.mpr
    have h := Nat.sqrt_le' n
    exact_mod_cast h
  have hEq : bulk n (splice n w)-bulk n (odd w)=
      ((Nat.sqrt n:ℝ)/sqrt (n:ℝ))*(F (even w) (Nat.sqrt n)-F (odd w) (Nat.sqrt n)) := by
    rw [splice_bulk_diff]
    unfold F
    rw [Finset.sum_sub_distrib]
    field_simp [hk.ne',hs.ne']
  rw [hEq,norm_mul,Real.norm_eq_abs,abs_of_nonneg (div_nonneg hk.le hs.le)]
  exact mul_le_of_le_one_left (norm_nonneg _) ((div_le_one hs).mpr hk')

#print axioms arrival_total
#print axioms splice_bulk_ae

noncomputable def stdSample : IIDSample stdExpSpace (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  refine ⟨fun i w ↦ w i,?_,?_⟩
  · rw [stdExpSpace_def]; exact TauCeti.Probability.iIndepFun_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1)
  · intro i
    rw [stdExpSpace_def]; exact (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) i).hasLaw

theorem bulk_rootN (n : ℕ) (w : ℕ→ℝ) :
    bulk n w=rootNError (empiricalMean stdSample id) 1 n w := by
  by_cases hn : n=0
  · simp [bulk,rootNError,hn]
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  have hS : sqrt (n:ℝ)^2=n := sq_sqrt hnR.le
  unfold bulk rootNError empiricalMean
  simp only [stdSample,id_eq,smul_eq_mul]
  field_simp [hs.ne']
  rw [hS]

theorem bulk_clt : TendstoInDistribution bulk atTop id (fun _ ↦ stdExpSpace) (gaussianReal 0 1) := by
  have H := Threshold.exponential_mean_limit (a:=1) (by norm_num : 0<(1:ℝ)) stdSample
  simp only [inv_one,one_pow,Real.toNNReal_one] at H
  exact H.congr (fun n ↦ ae_of_all _ fun w ↦ (bulk_rootN n w).symm) (ae_of_all _ fun _ ↦ rfl)

noncomputable def jointLaw : Measure (Z×ℝ) := law.prod (gaussianReal 0 1)
instance : IsProbabilityMeasure jointLaw := by unfold jointLaw; infer_instance

noncomputable def target (R : ℝ) (hR : 0<R) (z : Z×ℝ) := (poissonPath R hR z.1,z.2)

theorem target_meas (R : ℝ) (hR : 0<R) : Measurable (target R hR) :=
  ((poissonPath_measurable R hR).comp measurable_fst).prodMk measurable_snd

/-- In the exponential race with independent prefix and bulk blocks,
the whole local path and centered bulk statistic converge jointly
to independent limits. -/
theorem splice_joint {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ (racePath R n (splice n w),bulk n (splice n w)))
      atTop (target R hR) (fun _ ↦ stdExpSpace) jointLaw := by
  let A (w : ℕ→ℝ) := poissonPath R hR (headTail (even w))
  let B (n : ℕ) (w : ℕ→ℝ) := bulk n (odd w)
  have hA : Measurable A := (poissonPath_measurable R hR).comp (headTail_measurable.comp even_meas)
  have hB (n : ℕ) : Measurable (B n) := (bulk_meas n).comp odd_meas
  have hAlaw : stdExpSpace.map A=law.map (poissonPath R hR) := by
    unfold A
    change stdExpSpace.map ((poissonPath R hR ∘ headTail) ∘ even)=_
    rw [← Measure.map_map ((poissonPath_measurable R hR).comp headTail_measurable) even_meas,
      even_law,← Measure.map_map (poissonPath_measurable R hR) headTail_measurable,headTail_law]
  have hBlaw (n : ℕ) : stdExpSpace.map (B n)=stdExpSpace.map (bulk n) := by
    change stdExpSpace.map (bulk n ∘ odd)=_
    rw [← Measure.map_map (bulk_meas n) odd_meas,odd_law]
  have hAB (n : ℕ) : stdExpSpace.map (fun w ↦ (A w,B n w))=
      (law.map (poissonPath R hR)).prod (stdExpSpace.map (bulk n)) := by
    let f := poissonPath R hR ∘ headTail
    have hf : Measurable f := (poissonPath_measurable R hR).comp headTail_measurable
    change stdExpSpace.map ((Prod.map f (bulk n)) ∘ (fun w ↦ (even w,odd w)))=_
    rw [← Measure.map_map (hf.prodMap (bulk_meas n)) (even_meas.prodMk odd_meas),
      even_odd_law,← Measure.map_prod_map _ _ hf (bulk_meas n),← Measure.map_map (poissonPath_measurable R hR) headTail_measurable,headTail_law]
  have hT : jointLaw.map (target R hR)=(law.map (poissonPath R hR)).prod (gaussianReal 0 1) := by
    unfold jointLaw target
    change (law.prod (gaussianReal 0 1)).map (Prod.map (poissonPath R hR) id)=_
    rw [← Measure.map_prod_map _ _ (poissonPath_measurable R hR) measurable_id,Measure.map_id]
  have hlim : TendstoInDistribution (fun n w ↦ (A w,B n w)) atTop (target R hR)
      (fun _ ↦ stdExpSpace) jointLaw := by
    refine ⟨fun n ↦ (hA.prodMk (hB n)).aemeasurable,(target_meas R hR).aemeasurable,?_⟩
    let Q : ProbabilityMeasure C(↑(Icc (0:ℝ) R),ℝ) :=
      ⟨law.map (poissonPath R hR),(Measure.isProbabilityMeasure_map_iff (poissonPath_measurable R hR).aemeasurable).mpr inferInstance⟩
    have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
      ((tendsto_const_nhds (x:=Q) (f:=atTop)).prodMk_nhds bulk_clt.tendsto)
    have hEq : (⟨jointLaw.map (target R hR),inferInstance⟩ : ProbabilityMeasure (C(↑(Icc (0:ℝ) R),ℝ)×ℝ))=
        ProbabilityMeasure.prod Q (⟨(gaussianReal 0 1).map id,inferInstance⟩ : ProbabilityMeasure ℝ) := by
      apply Subtype.ext
      change jointLaw.map (target R hR)=(law.map (poissonPath R hR)).prod ((gaussianReal 0 1).map id)
      rw [hT,Measure.map_id]
    rw [hEq]
    apply H.congr
    intro n
    apply Subtype.ext
    exact (hAB n).symm
  have hma (n : ℕ) : Measurable (fun w ↦ (racePath R n (splice n w),bulk n (splice n w))) :=
    ((racePath_measurable R n).comp (splice_meas n)).prodMk ((bulk_meas n).comp (splice_meas n))
  apply limit_of_sub_tendstoInMeasure hlim (fun n ↦ (hma n).aemeasurable)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hma n).sub (hA.prodMk (hB n))).aestronglyMeasurable
  filter_upwards [splice_path_limit hR,splice_bulk_ae] with w hw hb
  have h : Tendsto (fun n ↦ racePath R n (splice n w)-A w) atTop (𝓝 (0:C(↑(Icc (0:ℝ) R),ℝ))) := by
    have H := hw.sub (tendsto_const_nhds (x:=A w) (f:=atTop))
    change Tendsto _ _ (𝓝 (A w-A w)) at H
    simpa only [sub_self] using H
  exact h.prodMk_nhds hb

#print axioms splice_joint

noncomputable def markBulk {n : ℕ} (x : Fin n→ℝ) :=
    (sqrt n)⁻¹*((∑ i,x i)/(n:ℝ)-n)

theorem markBulk_meas (n : ℕ) : Measurable (markBulk (n:=n)) := by
  unfold markBulk
  exact (((Finset.measurable_fun_sum _ fun i _ ↦ measurable_pi_apply i).div_const _).sub_const _).const_mul _

theorem markBulk_perm {n : ℕ} (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) :
    markBulk (x ∘ e)=markBulk x := by
  unfold markBulk
  simp only [Function.comp_apply]
  rw [Equiv.sum_comp e x]

theorem markBulk_arrival {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) :
    markBulk (arrivals n (1/(n:ℝ)) (fun i ↦ x i.val))=bulk n x := by
  unfold markBulk bulk
  rw [arrival_total hn,mul_div_cancel_left₀ _ (by exact_mod_cast hn.ne' : (n:ℝ)≠0),
    Fin.sum_univ_eq_sum_range]

noncomputable def markJoint (R : ℝ) (n : ℕ) (x : Fin n→ℝ) := (path R n x,markBulk x)

theorem markJoint_meas (R : ℝ) (n : ℕ) : Measurable (markJoint R n) :=
  (path_measurable R n).prodMk (markBulk_meas n)

theorem race_joint_law (R : ℝ) {n : ℕ} (hn : 0<n) :
    stdExpSpace.map (fun w ↦ (racePath R n w,bulk n w))=
      (product n (1/(n:ℝ))).map (markJoint R n) := by
  let f (x : Fin n→ℝ) := markJoint R n (arrivals n (1/(n:ℝ)) x)
  have hf : Measurable f := (markJoint_meas R n).comp (arrivals_measurable n _)
  have hp : Measurable (fun x : ℕ→ℝ ↦ fun i : Fin n ↦ x i.val) :=
    Measurable.of_eval fun i ↦ measurable_pi_apply i.val
  have he : (fun w ↦ (racePath R n w,bulk n w))=f ∘ (fun w i ↦ w i.val) := by
    funext w
    exact Prod.ext rfl (markBulk_arrival hn w).symm
  rw [he,← Measure.map_map hf hp,prefix_law]
  ext A hA
  rw [Measure.map_apply hf hA,Measure.map_apply (markJoint_meas R n) hA]
  let F (x : Fin n→ℝ) := ((markJoint R n) ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) x
  have hF : Measurable F := measurable_const.indicator ((markJoint_meas R n) hA)
  have hsym (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : F (x ∘ e)=F x := by
    have he : markJoint R n (x ∘ e)=markJoint R n x :=
      Prod.ext (path_perm R n e x) (markBulk_perm e x)
    have hmem : (x ∘ e)∈markJoint R n ⁻¹' A ↔ x∈markJoint R n ⁻¹' A := by
      change markJoint R n (x ∘ e)∈A ↔ markJoint R n x∈A
      rw [he]
    by_cases hx : x∈markJoint R n ⁻¹' A
    · unfold F; rw [indicator_of_mem hx,indicator_of_mem (hmem.mpr hx)]; rfl
    · unfold F; rw [indicator_of_notMem hx,indicator_of_notMem (fun h ↦ hx (hmem.mp h))]
  have H := arrivals_lintegral n (show 0<1/(n:ℝ) by positivity) F hF hsym
  have he : (fun x ↦ F (arrivals n (1/(n:ℝ)) x))=
      (f ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) := by funext x; rfl
  rw [he,lintegral_indicator_one (hf hA)] at H
  rw [show F=(markJoint R n ⁻¹' A).indicator (1 : (Fin n→ℝ)→ℝ≥0∞) by rfl,
    lintegral_indicator_one ((markJoint_meas R n) hA)] at H
  exact H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def unitBulk (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) :=
  markBulk (marks s n w)

theorem unitBulk_eq (ha : 0<a) (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) :
    unitBulk s n w=a*rootNError (empiricalMean s id) a⁻¹ n w := by
  by_cases hn : n=0
  · simp [unitBulk,markBulk,rootNError,hn]
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  unfold unitBulk markBulk marks rootNError empiricalMean
  simp only [id_eq,smul_eq_mul,← Finset.mul_sum,Fin.sum_univ_eq_sum_range]
  field_simp [hs.ne',ha.ne']
  rw [sq_sqrt hnR.le,Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ s.obs i w)]

theorem sample_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ (samplePath R s n w,unitBulk s n w))
      atTop (target R hR) (fun _ ↦ P) jointLaw := by
  refine ⟨fun n ↦ (markJoint_meas R n).comp_aemeasurable (marks_measurable s n),
    (target_meas R hR).aemeasurable,?_⟩
  apply (splice_joint hR).tendsto.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map ((fun w ↦ (racePath R n w,bulk n w)) ∘ splice n)=
      P.map (markJoint R n ∘ marks s n)
  rw [← Measure.map_map ((racePath_measurable R n).prodMk (bulk_meas n)) (splice_meas n),
    splice_law, race_joint_law R hn,
    ← AEMeasurable.map_map_of_aemeasurable (markJoint_meas R n).aemeasurable (marks_measurable s n),
    marks_law ha s hn]

#print axioms sample_joint
end Asymptotics.LeftGammaJointRace
