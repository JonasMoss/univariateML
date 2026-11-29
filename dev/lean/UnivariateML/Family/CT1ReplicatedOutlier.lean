module

public import UnivariateML.Family.CT1GammaPath
public import UnivariateML.Generic.CT1GammaMixture
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.CT1WeightedProfile
public import UnivariateML.Generic.CT1PerturbedCrossing

/-! The exact replication and outlier construction used in the
transformed-gamma finite/finite crossing. -/

@[expose] public section

namespace UnivariateML.CT1ReplicatedOutlier

open Real Set Filter
open scoped Topology

noncomputable section

def counts (m : ℕ) : Fin (12+1) → ℕ :=
  Fin.append (fun _ : Fin 12 ↦ m) (fun _ : Fin 1 ↦ 1)

private def levels (h : ℝ) : Fin (12+1) → ℝ :=
  Fin.append (CT1GammaPath.sample h) (fun _ : Fin 1 ↦ exp (100*log 2))

/-- The original twelve entries, each repeated `m` times, with one
additional observation at base-two log level 100. -/
@[no_expose] def sample (h : ℝ) (m : ℕ) :
    Fin (Fintype.card (Σ i, Fin (counts m i))) → ℝ :=
  AE5Lomax.expanded (counts m) (levels h)

private theorem sample_card (m : ℕ) :
    (Fintype.card (Σ i, Fin (counts m i)) : ℝ) = 12*(m : ℝ)+1 := by
  rw [Fintype.card_sigma, Fin.sum_univ_add, Fin.sum_univ_one]
  have hlast : counts m (Fin.natAdd 12 (0 : Fin 1)) = 1 :=
    Fin.append_right (fun _ : Fin 12 ↦ m) (fun _ : Fin 1 ↦ 1) 0
  simp only [Fintype.card_fin, hlast]
  simp [counts]

private theorem avg_mix (h : ℝ) (m : ℕ) (f : ℝ → ℝ) :
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    Gamma.avg (fun i ↦ f (sample h m i)) =
      w*Gamma.avg (fun i ↦ f (CT1GammaPath.sample h i))+(1-w)*f (exp (100*log 2)) := by
  intro w
  have hden : 0 < 12*(m : ℝ)+1 := by positivity
  unfold sample Gamma.avg
  rw [AE6Counts.sum_expanded, sample_card, Fin.sum_univ_add, Fin.sum_univ_one]
  simp only [counts,levels,Fin.append_left,Fin.append_right,Nat.cast_one,one_mul,
    ← Finset.mul_sum]
  dsimp [w]
  field_simp [hden.ne']
  <;> ring

private theorem powered_log_mean {n : ℕ} (x : Fin n → ℝ) (p : ℝ) :
    Gamma.avgLog (TransformedGamma.powerSample x p) = p*Gamma.avgLog x := by
  simp only [Gamma.avgLog,Gamma.avg,TransformedGamma.powerSample,log_exp,← Finset.mul_sum]
  ring

/-- On the exact replicated-outlier sample, the centered nuisance profile
at any fixed gamma shape is bounded by the rescaled bulk profile plus the
explicit log weight loss. The comparison is uniform in power and path location. -/
theorem replicated_profile_upper (h : ℝ) {m : ℕ} (hm : 0 < m)
    {p k : ℝ} (hk : 0 < k) :
    let x := CT1GammaPath.sample h
    let y := sample h m
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    GBTTrGamma.scaleProfile y k p+Gamma.avgLog y ≤
      GBTTrGamma.scaleProfile x (w*k) p+Gamma.avgLog x-log w := by
  intro x y w
  have hm' : 0 < (m : ℝ) := by exact_mod_cast hm
  have hw : 0 < w := by dsimp [w]; positivity
  have hw' : w ≤ 1 := (div_le_one (by positivity)).mpr (by linarith)
  let A := Gamma.avg (TransformedGamma.powerSample x p)
  let μ := Gamma.avgLog x
  let z := 100*log 2
  have hA : 0 < A := by
    unfold A Gamma.avg TransformedGamma.powerSample
    apply div_pos _ (by norm_num)
    exact Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩
  have hμ : Gamma.avgLog y = w*μ+(1-w)*z := by
    simpa only [Gamma.avgLog,z,y,x,w,μ,log_exp] using avg_mix h m log
  have hAy : Gamma.avg (TransformedGamma.powerSample y p) = w*A+(1-w)*exp (p*z) := by
    change (Gamma.avg fun i ↦ exp (p*log (y i))) =
      w*(Gamma.avg fun i ↦ exp (p*log (x i)))+(1-w)*exp (p*z)
    simpa only [z,y,x,w,log_exp] using avg_mix h m (fun t ↦ exp (p*log t))
  have he := CT1GammaMixture.mixture_upper (m := μ) (z := z) (p := p) hw hw' hA hk
  dsimp only at he
  unfold GBTTrGamma.scaleProfile Gamma.jensenGap
  rw [powered_log_mean,powered_log_mean,hμ,hAy]
  change _ ≤ log p-μ+(w*k)*log (w*k)-w*k-log (Gamma (w*k))-
    w*k*(log A-p*μ)+μ-log w
  linarith only [he]

/-- The large-power branch comparison in centered likelihood units for
the reciprocal of the exact replicated-outlier sample. -/
theorem reciprocal_replicated_upper (h : ℝ) {m : ℕ} (hm : 0 < m)
    {p k a : ℝ} (hp : 0 < p) (hk : 0 < k) (ha : 0 < a) :
    let x := CT1GammaPath.sample h
    let y := InverseTransformedGamma.reciprocal (sample h m)
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    InverseTransformedGamma.logLik y k p a+Gamma.avgLog y ≤
      GBTTrGamma.scaleProfile x (w*k) p+Gamma.avgLog x-log w := by
  intro x y w
  have hn : 0 < Fintype.card (Σ i, Fin (counts m i)) := by
    have hpos : 0 < (Fintype.card (Σ i, Fin (counts m i)) : ℝ) := by
      rw [sample_card]
      positivity
    exact_mod_cast hpos
  have hey : InverseTransformedGamma.reciprocal y = sample h m := by
    funext i
    simp [y,InverseTransformedGamma.reciprocal]
  have hmean : Gamma.avgLog y = -Gamma.avgLog (sample h m) := by
    simp [y,InverseTransformedGamma.reciprocal,Gamma.avgLog,Gamma.avg,log_inv,
      Finset.sum_neg_distrib,neg_div]
  have hfit := (GBTTrGamma.scaleProfile_spec hn (sample h m) hk hp).2 a⁻¹ (inv_pos.mpr ha)
  have hU := replicated_profile_upper h hm (p := p) hk
  dsimp only at hU
  rw [InverseTransformedGamma.logLik_reciprocal,hey,hmean]
  calc
    _ ≤ GBTTrGamma.scaleProfile (sample h m) k p+Gamma.avgLog (sample h m) := by
      linarith only [hfit]
    _ ≤ _ := hU

private def logLevels (h : ℝ) : Fin (12+1) → ℝ :=
  Fin.append (fun i ↦ log (CT1GammaPath.sample h i)) (fun _ : Fin 1 ↦ 100*log 2)

private def realWeights (w : ℝ) : Fin (12+1) → ℝ :=
  Fin.append (fun _ : Fin 12 ↦ w/12) (fun _ : Fin 1 ↦ 1-w)

private theorem weighted_sum (h w : ℝ) (f : ℝ → ℝ) :
    (∑ i, realWeights w i*f (logLevels h i)) =
      w*Gamma.avg (fun i ↦ f (log (CT1GammaPath.sample h i)))+(1-w)*f (100*log 2) := by
  rw [Fin.sum_univ_add,Fin.sum_univ_one]
  simp only [realWeights,logLevels,Fin.append_left,Fin.append_right,← Finset.mul_sum,
    Gamma.avg,Nat.cast_ofNat]
  ring

private theorem mass (w : ℝ) : ∑ i, realWeights w i = 1 := by
  have h := weighted_sum 0 w (fun _ ↦ 1)
  simpa [Gamma.avg] using h

private theorem weighted_variance_pos {w h : ℝ}
    (hw : w ∈ Icc (1/2:ℝ) 1) (hh : h ∈ Icc (0:ℝ) 3) :
    0 < CT1WeightedProfile.variance (logLevels h) (realWeights w) := by
  let m := CT1WeightedProfile.mean (logLevels h) (realWeights w)
  have hwpos : 0 < w := (by norm_num : (0:ℝ) < 1/2).trans_le hw.1
  have hg := CT1GammaPath.path_support h hh
  have hne : ∃ j : Fin 12, log (CT1GammaPath.sample h j) ≠ m := by
    by_contra! ht
    exact hg.2.1.ne (log_injOn_pos (hg.1 0) (hg.1 1) ((ht 0).trans (ht 1).symm))
  obtain ⟨j,hj⟩ := hne
  unfold CT1WeightedProfile.variance
  change 0 < ∑ i, realWeights w i*(logLevels h i-m)^2
  apply Finset.sum_pos'
  · intro i _
    apply mul_nonneg _ (sq_nonneg _)
    refine Fin.addCases ?_ ?_ i
    · intro j
      simpa [realWeights] using div_nonneg hwpos.le (by norm_num : (0:ℝ) ≤ 12)
    · intro j
      simpa [realWeights] using sub_nonneg.mpr hw.2
  · refine ⟨Fin.castAdd 1 j,Finset.mem_univ _,?_⟩
    simpa [realWeights,logLevels] using mul_pos
      (div_pos hwpos (by norm_num : (0:ℝ) < 12)) (sq_pos_of_ne_zero (sub_ne_zero.mpr hj))

private theorem weighted_mean (h w : ℝ) :
    CT1WeightedProfile.mean (logLevels h) (realWeights w) =
      w*Gamma.avgLog (CT1GammaPath.sample h)+(1-w)*(100*log 2) :=
  weighted_sum h w id

private theorem weighted_moment (h w p : ℝ) :
    CT1WeightedProfile.rawMoment (logLevels h) (realWeights w) p =
      w*Gamma.avg (TransformedGamma.powerSample (CT1GammaPath.sample h) p)+
        (1-w)*exp (p*(100*log 2)) :=
  weighted_sum h w (fun t ↦ exp (p*t))

private theorem bulk_moment_pos (h p : ℝ) :
    0 < Gamma.avg (TransformedGamma.powerSample (CT1GammaPath.sample h) p) := by
  exact div_pos
    (Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩) (by norm_num)

private theorem weighted_moment_pos {w h p : ℝ} (hw : w ∈ Icc (1/2:ℝ) 1) :
    0 < CT1WeightedProfile.rawMoment (logLevels h) (realWeights w) p := by
  rw [weighted_moment]
  exact add_pos_of_pos_of_nonneg (mul_pos ((by norm_num : (0:ℝ) < 1/2).trans_le hw.1)
    (bulk_moment_pos h p)) (mul_nonneg (sub_nonneg.mpr hw.2) (exp_pos _).le)

private theorem weighted_cumulant_pos {w h p : ℝ}
    (hw : w ∈ Icc (1/2:ℝ) 1) (hh : h ∈ Icc (0:ℝ) 3) (hp : 0 < p) :
    0 < CT1WeightedProfile.cumulant (logLevels h) (realWeights w) p := by
  let x := CT1GammaPath.sample h
  let y := TransformedGamma.powerSample x p
  let z := 100*log 2
  have hA := bulk_moment_pos h p
  have hx := (CT1GammaPath.path_support h hh).1
  have hx' := (CT1GammaPath.path_support h hh).2.1
  have hne : y 0 ≠ y 1 := by
    intro he
    have ht := mul_left_cancel₀ hp.ne' (exp_injective he)
    exact hx'.ne (log_injOn_pos (hx 0) (hx 1) ht)
  have hJsp := Gamma.jensenGap_spec (by decide : 0 < 12) (x := y) (fun _ ↦ exp_pos _)
  have hJ : 0 < Gamma.jensenGap y := lt_of_le_of_ne hJsp.1
    (fun he ↦ hne (hJsp.2.mp he.symm 0 1))
  have hm := powered_log_mean x p
  have hw₀ : 0 < w := (by norm_num : (0:ℝ) < 1/2).trans_le hw.1
  have h := strictConcaveOn_log_Ioi.concaveOn.2
    (show Gamma.avg y ∈ Ioi 0 from hA) (show exp (p*z) ∈ Ioi 0 from exp_pos _)
    hw₀.le (sub_nonneg.mpr hw.2) (show w+(1-w)=1 by ring)
  simp only [smul_eq_mul,log_exp] at h
  unfold CT1WeightedProfile.cumulant
  rw [weighted_moment,weighted_mean]
  change 0 < log (w*Gamma.avg y+(1-w)*exp (p*z))-p*(w*Gamma.avgLog x+(1-w)*z)
  have hB := mul_pos hw₀ hJ
  unfold Gamma.jensenGap at hB
  rw [show Gamma.avgLog y=p*Gamma.avgLog x from hm] at hB
  nlinarith only [h,hB]

private theorem weight_sample_fit (h : ℝ) (m : ℕ) (p k : ℝ) :
    let y := sample h m
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    CT1WeightedProfile.value (logLevels h) (realWeights w) p k =
      GBTTrGamma.scaleProfile y k p+Gamma.avgLog y := by
  intro y w
  have hm : Gamma.avgLog y = CT1WeightedProfile.mean (logLevels h) (realWeights w) := by
    rw [weighted_mean]
    simpa only [y,w,Gamma.avgLog,log_exp] using avg_mix h m log
  have ha : Gamma.avg (TransformedGamma.powerSample y p) =
      CT1WeightedProfile.rawMoment (logLevels h) (realWeights w) p := by
    rw [weighted_moment]
    change (Gamma.avg fun i ↦ exp (p*log (y i))) =
      w*(Gamma.avg fun i ↦ exp (p*log (CT1GammaPath.sample h i))) +
        (1-w)*exp (p*(100*log 2))
    simpa only [y,w,log_exp] using avg_mix h m (fun x ↦ exp (p*log x))
  unfold CT1WeightedProfile.value CT1WeightedProfile.cumulant GBTTrGamma.scaleProfile Gamma.jensenGap
  rw [powered_log_mean,hm,ha]
  ring

private def weight (m : ℕ) : ℝ := 12*(m:ℝ)/(12*(m:ℝ)+1)

private theorem weight_mem {m : ℕ} (hm : 0 < m) : weight m ∈ Icc (1/2:ℝ) 1 := by
  have hm' : (1:ℝ) ≤ (m:ℝ) := by exact_mod_cast hm
  have hd : 0 < 12*(m:ℝ)+1 := by positivity
  unfold weight
  exact ⟨(le_div_iff₀ hd).mpr (by linarith),(div_le_one hd).mpr (by linarith)⟩

private theorem weight_tendsto : Tendsto weight atTop (𝓝 1) := by
  have hd : Tendsto (fun m : ℕ ↦ 12*(m:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ _ ((tendsto_const_mul_atTop_of_pos
      (by norm_num : (0:ℝ) < 12)).mpr tendsto_natCast_atTop_atTop)
  have h := (tendsto_const_nhds (x := (1:ℝ))).sub (tendsto_inv_atTop_zero.comp hd)
  simp only [sub_zero] at h
  apply h.congr
  intro m
  unfold weight
  change 1-(12*(m:ℝ)+1)⁻¹=_
  field_simp [(by positivity : 12*(m:ℝ)+1 ≠ 0)]
  <;> ring

private theorem weighted_fit :
    ∃ F : ℝ × ℝ × ℝ → ℝ,
      ContinuousOn F (Icc (1/2:ℝ) 1 ×ˢ Icc 0 2 ×ˢ Ici 0) ∧
      (∀ w ∈ Icc (1/2:ℝ) 1, ∀ h ∈ Icc (0:ℝ) 2,
        F (w,h,0)=CT1WeightedProfile.normal (logLevels h) (realWeights w)) ∧
      ∀ w ∈ Icc (1/2:ℝ) 1, ∀ h ∈ Icc (0:ℝ) 2, ∀ p > 0,
        (∃ k > 0, CT1WeightedProfile.value (logLevels h) (realWeights w) p k=F (w,h,p)) ∧
        ∀ k > 0, CT1WeightedProfile.value (logLevels h) (realWeights w) p k ≤ F (w,h,p) := by
  let S : Set (ℝ × ℝ) := Icc (1/2:ℝ) 1 ×ˢ Icc 0 2
  have hsub {h : ℝ} (hh : h ∈ Icc (0:ℝ) 2) : h ∈ Icc (0:ℝ) 3 :=
    ⟨hh.1,hh.2.trans (by norm_num)⟩
  have hcx (i : Fin (12+1)) : ContinuousOn (fun z : ℝ × ℝ ↦ logLevels z.2 i) S := by
    refine Fin.addCases ?_ ?_ i
    · intro j
      have hc := CT1GammaPath.bulk_path_properties.1 j
      have hc' : Continuous (fun h ↦ log (CT1GammaPath.sample h j)) :=
        hc.log (fun _ ↦ (exp_pos _).ne')
      simpa only [logLevels,Fin.append_left,Function.comp_def] using (hc'.comp continuous_snd).continuousOn
    · intro j
      simp only [logLevels,Fin.append_right]
      exact continuousOn_const
  have hcw (i : Fin (12+1)) : ContinuousOn (fun z : ℝ × ℝ ↦ realWeights z.1 i) S := by
    refine Fin.addCases ?_ ?_ i
    · intro j
      simp only [realWeights,Fin.append_left]
      exact (continuous_fst.div_const 12).continuousOn
    · intro j
      simp only [realWeights,Fin.append_right]
      exact (continuous_const.sub continuous_fst).continuousOn
  obtain ⟨L,hL,hN,hF⟩ := CT1WeightedProfile.continuous_fit
    (x := fun z : ℝ × ℝ ↦ logLevels z.2) (w := fun z : ℝ × ℝ ↦ realWeights z.1)
    hcx hcw (fun z _ ↦ mass z.1)
    (fun z hz ↦ weighted_variance_pos hz.1 (hsub hz.2))
    (fun z hz _ _ ↦ weighted_moment_pos hz.1)
    (fun z hz _ hp ↦ weighted_cumulant_pos hz.1 (hsub hz.2) hp)
  let F (z : ℝ × ℝ × ℝ) := L ((z.1,z.2.1),z.2.2)
  have hcont : ContinuousOn F (Icc (1/2:ℝ) 1 ×ˢ Icc 0 2 ×ˢ Ici 0) :=
    hL.comp (f := fun z : ℝ × ℝ × ℝ ↦ ((z.1,z.2.1),z.2.2)) (by fun_prop)
      (fun _ hz ↦ ⟨⟨hz.1,hz.2.1⟩,hz.2.2⟩)
  exact ⟨F,hcont,fun w hw h hh ↦ hN (w,h) ⟨hw,hh⟩,
    fun w hw h hh p hp ↦ hF (w,h) ⟨hw,hh⟩ p hp⟩

private theorem bulk_value (h p k : ℝ) :
    CT1WeightedProfile.value (logLevels h) (realWeights 1) p k =
      GBTTrGamma.scaleProfile (CT1GammaPath.sample h) k p+Gamma.avgLog (CT1GammaPath.sample h) := by
  unfold CT1WeightedProfile.value CT1WeightedProfile.cumulant GBTTrGamma.scaleProfile Gamma.jensenGap
  rw [weighted_mean,weighted_moment,powered_log_mean]
  ring_nf

private theorem bulk_normal (h : ℝ) :
    CT1WeightedProfile.normal (logLevels h) (realWeights 1) =
      CT1GammaPath.normalHeight h+Gamma.avgLog (CT1GammaPath.sample h) := by
  have hm : CT1WeightedProfile.mean (logLevels h) (realWeights 1) =
      Gamma.avgLog (CT1GammaPath.sample h) := by
    rw [weighted_mean]
    ring
  have hv : CT1WeightedProfile.variance (logLevels h) (realWeights 1) =
      CT1GammaPath.logVariance h := by
    unfold CT1WeightedProfile.variance CT1GammaPath.logVariance
    rw [hm]
    have h := weighted_sum h 1 (fun z ↦ (z-Gamma.avgLog (CT1GammaPath.sample h))^2)
    simpa using h
  unfold CT1WeightedProfile.normal CT1GammaPath.normalHeight
  rw [hv]
  ring

private def virtualPower (w h : ℝ) : ℝ :=
  -1-log (100*log 2-CT1WeightedProfile.mean (logLevels h) (realWeights w))

private theorem cutoff_log (h : ℝ) : log (CT1GammaPath.sample h 1)=2*log 2 := by
  unfold CT1GammaPath.sample
  rw [log_exp]
  by_cases hh : h ≤ 1 <;> simp [CT1GammaPath.levels,hh,mul_comm]

private theorem virtualGap {h w : ℝ} (hh : h ∈ Icc (0:ℝ) 2)
    (hw : w ∈ Icc (1/2:ℝ) 1) :
    49*log 2 ≤ 100*log 2-CT1WeightedProfile.mean (logLevels h) (realWeights w) := by
  have hD := CT1GammaPath.bulk_path_properties.2.1 _ hh
  rw [cutoff_log] at hD
  rw [weighted_mean]
  have hlog : 0 < log (2:ℝ) := log_pos (by norm_num)
  have hbase : 98*log 2 ≤ 100*log 2-Gamma.avgLog (CT1GammaPath.sample h) := by linarith only [hD,hlog]
  have h₁ := mul_le_mul_of_nonneg_left hbase (by linarith [hw.1] : 0 ≤ w)
  have h₂ := mul_le_mul_of_nonneg_right hw.1 (show 0 ≤ 98*log 2 by positivity)
  nlinarith only [h₁,h₂]

/-- The centered lognormal face of the replicated sample. -/
@[no_expose] def replicatedNormal (h : ℝ) (m : ℕ) : ℝ :=
  CT1WeightedProfile.normal (logLevels h) (realWeights (weight m))

/-- The centered power face of the replicated sample. -/
@[no_expose] def replicatedPower (h : ℝ) (m : ℕ) : ℝ :=
  virtualPower (weight m) h

/-- The weighted face formulas equal the empirical centered face
heights on the expanded integer-count sample. -/
theorem replicated_face_heights (h : ℝ) (m : ℕ) :
    let y := sample h m
    let V := Gamma.avg (fun i ↦ (log (y i)-Gamma.avgLog y)^2)
    replicatedNormal h m = -log (2*π)/2-log V/2-1/2 ∧
    replicatedPower h m = -1-log (100*log 2-Gamma.avgLog y) := by
  intro y V
  have hmean : CT1WeightedProfile.mean (logLevels h) (realWeights (weight m)) =
      Gamma.avgLog y := by
    rw [weighted_mean]
    simpa only [y,weight,Gamma.avgLog,log_exp] using (avg_mix h m log).symm
  have hvar : CT1WeightedProfile.variance (logLevels h) (realWeights (weight m)) = V := by
    unfold CT1WeightedProfile.variance
    rw [hmean, weighted_sum h (weight m) (fun t ↦ (t-Gamma.avgLog y)^2)]
    simpa only [V,y,weight,log_exp] using (avg_mix h m (fun t ↦ (log t-Gamma.avgLog y)^2)).symm
  constructor
  · rw [replicatedNormal,CT1WeightedProfile.normal,hvar]
  · rw [replicatedPower,virtualPower,hmean]

/-- The written strict exterior test in base-two power units. -/
def TailSeparator (a : ℕ) : Prop :=
  1 < a ∧ ∀ h ∈ Icc (0:ℝ) 2,
    12 * exp (-Gamma.digamma 1) <
      ((a:ℝ) / log 2) * (log (CT1GammaPath.sample h 1)-Gamma.avgLog (CT1GammaPath.sample h))

/-- The three strict tests defining the admissible probe and replicate count. -/
@[no_expose] def ReplicateTests (a d m : ℕ) (G : ℕ → ℝ × ℝ → ℝ) : Prop :=
  a < d ∧ 0 < m ∧
  (∀ h ∈ Icc (0:ℝ) 2,
    G m (h,(a:ℝ)/log 2) < G m (h,(d:ℝ)/log 2) ∧
    G m (h,0) < G m (h,(d:ℝ)/log 2) ∧
    replicatedPower h m < G m (h,(d:ℝ)/log 2)) ∧
  (∀ p ∈ Icc (0:ℝ) ((a:ℝ)/log 2), G m (0,p) < G m (0,(d:ℝ)/log 2)) ∧
  CT1GammaPath.powerHeight 2 + Gamma.avgLog (CT1GammaPath.sample 2) - log (weight m) <
    G m (2,1/log 2)

private theorem least_sum_pair (P : ℕ → ℕ → Prop) (hP : ∃ d m, P d m) :
    ∃ d m, P d m ∧ ∀ d' m', P d' m' →
      d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d') := by
  classical
  have hsum : ∃ s : ℕ, ∃ d m, d+m=s ∧ P d m := by
    obtain ⟨d,m,hm⟩ := hP
    exact ⟨d+m,d,m,rfl,hm⟩
  let T := Nat.find hsum
  have hD : ∃ d : ℕ, ∃ m, d+m=T ∧ P d m := Nat.find_spec hsum
  let d := Nat.find hD
  obtain ⟨m,hEq,hm⟩ := Nat.find_spec hD
  refine ⟨d,m,hm,fun d' m' hm' ↦ ?_⟩
  have hle : T ≤ d'+m' := Nat.find_min' hsum ⟨d',m',rfl,hm'⟩
  rcases hle.lt_or_eq with hlt | he
  · exact Or.inl (hEq.trans_lt hlt)
  · exact Or.inr ⟨hEq.trans he,Nat.find_min' hD ⟨m',he.symm,hm'⟩⟩

set_option maxHeartbeats 2500000 in
/-- Two separated finite global winners on the replicated-outlier path
in the transformed-gamma orientation. -/
theorem replicated_crossing :
    ∃ a : ℕ, TailSeparator a ∧ (∀ a', TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      ReplicateTests a d m G ∧
      (∀ d' m', ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (sample t m) k p a +
            Gamma.avgLog (sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (sample h m) k p a ≤
          TransformedGamma.logLik (sample h m) k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (sample h m) k p a ≤
          TransformedGamma.logLik (sample h m) k₂ p₂ a₂) ∧
        replicatedNormal h m < F (h,p₁) ∧ replicatedPower h m < F (h,p₁) := by
  classical
  obtain ⟨F,hCF,hFN,hF⟩ := weighted_fit
  obtain ⟨L,hCL,hLN,hL⟩ := CT1GammaPath.path_profile
  let x := CT1GammaPath.sample
  let μ (h : ℝ) := Gamma.avgLog (x h)
  let P := CT1GammaPath.powerHeight
  let N := CT1GammaPath.normalHeight
  let Q (z : ℝ × ℝ) := virtualPower z.1 z.2
  have hsub {h : ℝ} (hh : h ∈ Icc (0:ℝ) 2) : h ∈ Icc (0:ℝ) 3 :=
    ⟨hh.1,hh.2.trans (by norm_num)⟩
  have hone : (1:ℝ) ∈ Icc (1/2:ℝ) 1 := by norm_num
  have hDelta {h : ℝ} (hh : h ∈ Icc (0:ℝ) 2) :
      2*log 2 ≤ log (x h 1)-μ h := CT1GammaPath.bulk_path_properties.2.1 h hh
  have hbase (h : ℝ) (hh : h ∈ Icc (0:ℝ) 2) (p : ℝ) (hp : 0 ≤ p) :
      F (1,h,p)=L (h,p)+μ h := by
    rcases hp.eq_or_lt with he | hp
    · subst p
      rw [hFN 1 hone h hh,bulk_normal,hLN h (hsub hh)]
    · obtain ⟨k,hk,hk'⟩ := (hF 1 hone h hh p hp).1
      obtain ⟨b,hb,a,ha,he⟩ := (hL h (hsub hh) p hp).1
      apply le_antisymm
      · rw [← hk',bulk_value,← (GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) (x h) hk hp).1]
        have ht := (hL h (hsub hh) p hp).2 k hk (TransformedGamma.scale (x h) k p) (exp_pos _)
        change TransformedGamma.logLik (x h) k p (TransformedGamma.scale (x h) k p)+μ h ≤
          L (h,p)+μ h
        linarith only [ht]
      · rw [← he]
        have ht := (GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) (x h) hb hp).2 a ha
        have hu := (bulk_value h p b).symm.le.trans ((hF 1 hone h hh p hp).2 b hb)
        change GBTTrGamma.scaleProfile (x h) b p+μ h ≤ F (1,h,p) at hu
        linarith only [ht,hu]
  let p₀ := 1/log (2:ℝ)
  have hRational := CT1GammaPath.first_rational_bulk_pair.1
  have hp₀ : 0 < p₀ := hRational.1
  have hh0 : (0:ℝ) ∈ Icc 0 2 := by norm_num
  have hh2 : (2:ℝ) ∈ Icc 0 2 := by norm_num
  have hlog : 0 < log (2:ℝ) := log_pos (by norm_num)
  have hCΔ : 0 < 2*log (2:ℝ) := mul_pos (by norm_num) hlog
  have hex : ∃ a, TailSeparator a := by
    obtain ⟨a,ha⟩ := exists_nat_gt (max 1 (6*exp (-Gamma.digamma 1)))
    have ha1 : (1:ℝ) < a := (le_max_left _ _).trans_lt ha
    have ha2 : 6*exp (-Gamma.digamma 1) < (a:ℝ) := (le_max_right _ _).trans_lt ha
    have hap : 0 < (a:ℝ)/log 2 := div_pos (by linarith only [ha1]) hlog
    refine ⟨a,by exact_mod_cast ha1,fun h hh ↦ ?_⟩
    have he := mul_le_mul_of_nonneg_left (hDelta hh) hap.le
    have he' : (a:ℝ)/log 2 * (2*log 2) = 2*a := by field_simp [hlog.ne']
    rw [he'] at he
    linarith only [ha2,he]
  let a := Nat.find hex
  have ha : TailSeparator a := Nat.find_spec hex
  let A := (a:ℝ)/log 2
  have ha1 : (1:ℝ) < a := by exact_mod_cast ha.1
  have hpA : p₀ < A := div_lt_div_of_pos_right ha1 hlog
  have hA : 0 < A := hp₀.trans hpA
  have hBulkTail (h : ℝ) (hh : h ∈ Icc (0:ℝ) 2) (p : ℝ) (hp : A ≤ p) :
      L (h,p) < P h := by
    have hp' := hA.trans_le hp
    have he := (ha.2 h hh).trans_le (mul_le_mul_of_nonneg_right hp
      (hCΔ.trans_le (hDelta hh)).le)
    have hx := CT1GammaPath.path_support h (hsub hh)
    obtain ⟨k,hk,a,ha,hv⟩ := (hL h (hsub hh) p hp').1
    rw [← hv]
    exact CT1GammaTail.tail_below_face (by decide) hx.1 ⟨0,1,hx.2.1.ne⟩ 1 hp' he k hk a ha
  have hStart (p : ℝ) (hp : p ∈ Icc (0:ℝ) A) : L (0,p) < P 0 := by
    rcases hp.1.eq_or_lt with he | hp
    · subst p
      rw [hLN 0 (hsub hh0)]
      exact CT1GammaPath.bulk_path_properties.2.2.1 0 hh0
    · obtain ⟨k,hk,a,ha,he⟩ := (hL 0 (hsub hh0) p hp).1
      rw [← he]
      exact CT1GammaPath.bulk_path_properties.2.2.2 k hk p hp a ha
  have hPq (h : ℝ) (hh : h ∈ Icc (0:ℝ) 2) : Q (1,h) < P h+μ h := by
    have hpos : 0 < log (x h 1)-μ h := hCΔ.trans_le (hDelta hh)
    have he : log (x h 1)-μ h < 100*log 2-μ h := by
      rw [cutoff_log]
      linarith [log_pos (show (1:ℝ) < 2 by norm_num)]
    have hh' := log_lt_log hpos he
    unfold Q virtualPower
    rw [weighted_mean]
    unfold P CT1GammaPath.powerHeight
    rw [log_inv]
    simp only [one_mul,sub_self,zero_mul,add_zero]
    linarith only [hh']
  have hCμ : Continuous μ := by
    unfold μ Gamma.avgLog Gamma.avg
    refine (continuous_finsetSum _ (fun i _ ↦ ?_)).div_const _
    exact (CT1GammaPath.bulk_path_properties.1 i).log (fun _ ↦ (exp_pos _).ne')
  have hCQ : ContinuousOn Q (Icc (1/2:ℝ) 1 ×ˢ Icc 0 2) := by
    unfold Q virtualPower
    simp_rw [weighted_mean]
    have hG : Continuous (fun z : ℝ × ℝ ↦ 100*log 2-(z.1*μ z.2+(1-z.1)*(100*log 2))) :=
      continuous_const.sub ((continuous_fst.mul (hCμ.comp continuous_snd)).add
        ((continuous_const.sub continuous_fst).mul continuous_const))
    apply continuousOn_const.sub
    refine hG.continuousOn.log (fun z hz ↦ ne_of_gt ?_)
    have hh := virtualGap hz.2 hz.1
    rw [weighted_mean] at hh
    exact (show 0 < 49*log (2:ℝ) from mul_pos (by norm_num) (log_pos (by norm_num))).trans_le hh
  have hCLfix (p : ℝ) (hp : 0 ≤ p) : ContinuousOn (fun h ↦ L (h,p)) (Icc (0:ℝ) 2) :=
    hCL.comp (f := fun h : ℝ ↦ (h,p)) (by fun_prop) (fun _ hh ↦ ⟨hsub hh,hp⟩)
  have hCQfix : ContinuousOn (fun h ↦ Q (1,h)) (Icc (0:ℝ) 2) :=
    hCQ.comp (f := fun h : ℝ ↦ (1,h)) (by fun_prop) (fun _ hh ↦ ⟨hone,hh⟩)
  let G (h : ℝ) :=
    min (P h-L (h,A)) (min (P h-L (h,0)) (P h+μ h-Q (1,h)))
  have hCP : ContinuousOn P (Icc (0:ℝ) 2) := CT1GammaPath.continuous_power_on_segment
  have hCG : ContinuousOn G (Icc (0:ℝ) 2) :=
    (hCP.sub (hCLfix A hA.le)).inf
      ((hCP.sub (hCLfix 0 le_rfl)).inf ((hCP.add hCμ.continuousOn).sub hCQfix))
  obtain ⟨δ,hδ,hδ'⟩ := isCompact_Icc.exists_forall_le' hCG (fun h hh ↦
    lt_min (sub_pos.mpr (hBulkTail h hh A le_rfl))
      (lt_min (sub_pos.mpr (by rw [hLN h (hsub hh)]; exact CT1GammaPath.bulk_path_properties.2.2.1 h hh))
        (sub_pos.mpr (hPq h hh))))
  have hCStart : ContinuousOn (fun p ↦ L (0,p)) (Icc (0:ℝ) A) :=
    hCL.comp (f := fun p : ℝ ↦ (0,p)) (by fun_prop)
      (fun _ hp ↦ ⟨hsub hh0,hp.1⟩)
  obtain ⟨pM,hpM,hm⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hA.le) hCStart
  let e := min δ (P 0-L (0,pM))/2
  have hε : 0 < e := div_pos (lt_min hδ (sub_pos.mpr (hStart pM hpM))) (by norm_num)
  have hεδ : e < δ := ((div_lt_iff₀ (by norm_num : (0:ℝ) < 2)).mpr
    ((min_le_left δ _).trans_lt (by linarith)))
  have heM : e < P 0-L (0,pM) := by
    have hm' := sub_pos.mpr (hStart pM hpM)
    exact (div_lt_iff₀ (by norm_num : (0:ℝ) < 2)).mpr
      ((min_le_right δ _).trans_lt (by linarith))
  obtain ⟨D₀,hD₀,hD₀'⟩ := CT1GammaPath.uniform_bulk_approach L
    (fun h hh ↦ fun p hp ↦ (hL h (hsub hh) p hp).2) hε
  have hDref {D : ℝ} (hD₀D : D₀ ≤ D) (h : ℝ) (hh : h ∈ Icc (0:ℝ) 2) : P h-e < L (h,D) :=
    hD₀' h hh D hD₀D
  have hsep {D : ℝ} (hAD : A < D) (hD₀D : D₀ ≤ D) (h : ℝ) (hh : h ∈ Icc (0:ℝ) 2) :
      F (1,h,A) < F (1,h,D) ∧ F (1,h,0) < F (1,h,D) ∧ Q (1,h) < F (1,h,D) := by
    have he := hδ' h hh
    change δ ≤ min _ _ at he
    rw [le_min_iff,le_min_iff] at he
    rw [hbase h hh A hA.le,hbase h hh D (hA.trans hAD).le,hbase h hh 0 le_rfl]
    have hBound := hDref hD₀D h hh
    exact ⟨by linarith only [he.1,hBound,hεδ],by linarith only [he.2.1,hBound,hεδ],
      by linarith only [he.2.2,hBound,hεδ]⟩
  have hstart {D : ℝ} (hAD : A < D) (hD₀D : D₀ ≤ D) (p : ℝ) (hp : p ∈ Icc (0:ℝ) A) : F (1,0,p) < F (1,0,D) := by
    rw [hbase 0 hh0 p hp.1,hbase 0 hh0 D (hA.trans hAD).le]
    have hq : L (0,p) ≤ L (0,pM) := hm hp
    linarith only [hq,hDref hD₀D 0 hh0,heM]
  let H := fun v : ℝ ↦ P 2+μ 2-log v
  have hCH : ContinuousOn H (Icc (1/2:ℝ) 1) :=
    continuousOn_const.sub (continuous_id.continuousOn.log
      (fun x hx ↦ ne_of_gt ((by norm_num : (0:ℝ) < 1/2).trans_le hx.1)))
  have hfinal : H 1 < F (1,2,p₀) := by
    rw [hbase 2 hh2 p₀ hp₀.le]
    have he := hRational.2.2
    have hW := (hL 2 (hsub hh2) p₀ hp₀).2 1 one_pos _ hRational.2.1
    have hJ : P 2 < L (2,p₀) := he.trans_le hW
    change P 2+μ 2-log 1 < L (2,p₀)+μ 2
    simp only [log_one,sub_zero]
    linarith only [hJ]
  have hUpper (v : ℝ) (hv : v ∈ Icc (1/2:ℝ) 1) (p : ℝ) (hp : A ≤ p) :
      F (v,2,p) ≤ H v := by
    have hp' := hA.trans_le hp
    have hv' : 0 < v := (by norm_num : (0:ℝ) < 1/2).trans_le hv.1
    obtain ⟨k,hk,he⟩ := (hF v hv 2 hh2 p hp').1
    have hvk := mul_pos hv' hk
    have hb := (hF 1 hone 2 hh2 p hp').2 (v*k) hvk
    have hl := hBulkTail 2 hh2 p hp
    rw [bulk_value,hbase 2 hh2 p hp'.le] at hb
    have hw := CT1GammaMixture.mixture_upper
      (m := μ 2) (z := 100*log 2) (p := p) hv' hv.2 (bulk_moment_pos 2 p) hk
    dsimp only at hw
    rw [← he]
    unfold CT1WeightedProfile.value CT1WeightedProfile.cumulant
    rw [weighted_mean,weighted_moment]
    unfold GBTTrGamma.scaleProfile Gamma.jensenGap at hb
    rw [powered_log_mean] at hb
    change _ ≤ P 2+μ 2-log v
    linarith only [hw,hb,hl]
  let G (m : ℕ) (t : ℝ × ℝ) := F (weight m,t.1,t.2)
  have hTest (d m : ℕ) :
      ReplicateTests a d m G ↔
        a < d ∧ 0 < m ∧
        CT1PerturbedCrossing.Admissible 2 A ((d:ℝ)/log 2) p₀ F Q H (weight m) := by
    rfl
  have hExists : ∃ d m, ReplicateTests a d m G := by
    obtain ⟨d,hd⟩ := exists_nat_gt (max (a:ℝ) (D₀*log 2))
    have hda : (a:ℝ) < d := (le_max_left _ _).trans_lt hd
    have hda' : a < d := by exact_mod_cast hda
    have hAD : A < (d:ℝ)/log 2 := div_lt_div_of_pos_right hda hlog
    have hDD : D₀ ≤ (d:ℝ)/log 2 :=
      (le_div_iff₀ hlog).mpr ((le_max_right _ _).trans hd.le)
    obtain ⟨m,hm,ht⟩ := CT1PerturbedCrossing.exists_admissible
      (by norm_num : (0:ℝ) < 2) hp₀ hpA hAD hCF hCQ hCH
      (fun _ hm ↦ weight_mem hm) weight_tendsto
      ⟨hsep hAD hDD,hstart hAD hDD,hfinal⟩
    exact ⟨d,m,(hTest d m).mpr ⟨hda',hm,ht⟩⟩
  obtain ⟨d,m,hmTest,hLeast⟩ := least_sum_pair _ hExists
  obtain ⟨had,hm,htest⟩ := (hTest d m).mp hmTest
  let D := (d:ℝ)/log 2
  have hAD : A < D := div_lt_div_of_pos_right (by exact_mod_cast had) hlog
  have hD := hA.trans hAD
  have hTail (m : ℕ) (hm : 0 < m) :
      ∃ B ≥ D, ∀ h ∈ Icc (0:ℝ) 2, ∀ p > B, F (weight m,h,p) < Q (weight m,h) := by
    let n := Fintype.card (Σ i, Fin (counts m i))
    have hn : 0 < n := by
      have h : 0 < (n:ℝ) := by dsimp [n]; rw [sample_card]; positivity
      exact_mod_cast h
    have hv := weight_mem hm
    have hgap_pos : 0 < 49*log (2:ℝ) := mul_pos (by norm_num) (log_pos (by norm_num))
    let C := (n:ℝ)*exp (-Gamma.digamma 1)/(49*log 2)
    let B := max D C+1
    refine ⟨B,(le_max_left _ _).trans (lt_add_one _).le,fun h hh p hp ↦ ?_⟩
    have hp' : 0 < p := hD.trans ((le_max_left D C).trans_lt ((lt_add_one _).trans hp))
    let y := sample h m
    let z : ℝ := 100*log 2
    have hcounts (i : Fin (12+1)) : 0 < counts m i := by
      refine Fin.addCases ?_ ?_ i
      · intro i; simpa only [counts,Fin.append_left] using hm
      · intro i; simp only [counts,Fin.append_right]; decide
    have hPosLevels (i : Fin (12+1)) : 0 < levels h i := by
      refine Fin.addCases ?_ ?_ i
      · intro j
        simpa only [levels,Fin.append_left] using (CT1GammaPath.path_support h (hsub hh)).1 j
      · intro j
        simp only [levels,Fin.append_right]
        exact exp_pos _
    have hPos : ∀ j, 0 < y j := fun j ↦ hPosLevels _
    have hOccurs (i : Fin (12+1)) : ∃ j, y j = levels h i :=
      (AE6Counts.exists_expanded_iff hcounts (levels h) (fun t ↦ t=levels h i)).mpr ⟨i,rfl⟩
    obtain ⟨j,hj⟩ := hOccurs (Fin.natAdd 12 0)
    have hj' : y j = exp z := by simpa only [levels,Fin.append_right] using hj
    obtain ⟨l,hl⟩ := hOccurs (Fin.castAdd 1 (0:Fin 12))
    have hl' : y l = x h 0 := by simpa only [levels,Fin.append_left] using hl
    have hNE : ∃ a b, y a ≠ y b := by
      refine ⟨l,j,?_⟩
      rw [hl',hj']
      apply ne_of_lt
      apply lt_of_le_of_lt ((CT1GammaPath.path_support h (hsub hh)).2.2 0)
      have he : log (x h 1) < log (exp z) := by
        rw [cutoff_log,log_exp]
        dsimp [z]
        linarith [log_pos (show (1:ℝ) < 2 by norm_num)]
      exact (strictMonoOn_log.lt_iff_lt ((CT1GammaPath.path_support h (hsub hh)).1 1) (exp_pos _)).mp he
    have hMean : Gamma.avgLog y = CT1WeightedProfile.mean (logLevels h) (realWeights (weight m)) := by
      rw [weighted_mean]
      simpa only [y,weight,Gamma.avgLog,log_exp] using avg_mix h m log
    have hGap : 49*log 2 ≤ log (y j)-Gamma.avgLog y := by
      rw [hj',log_exp,hMean]
      exact virtualGap hh hv
    have hcut := (div_lt_iff₀ hgap_pos).mp ((le_max_right D C).trans_lt ((lt_add_one _).trans hp))
    have hcut' := hcut.trans_le (mul_le_mul_of_nonneg_left hGap hp'.le)
    obtain ⟨k,hk,he⟩ := (hF (weight m) hv h hh p hp').1
    have hw : CT1WeightedProfile.value (logLevels h) (realWeights (weight m)) p k =
        GBTTrGamma.scaleProfile y k p+Gamma.avgLog y := weight_sample_fit h m p k
    rw [← he, hw]
    have he' := (GBTTrGamma.scaleProfile_spec hn y hk hp').1
    have htail := CT1GammaTail.tail_below_face hn hPos hNE j hp' hcut' k hk (TransformedGamma.scale y k p) (exp_pos _)
    rw [he',log_inv] at htail
    unfold Q virtualPower
    change _ < -1-log (z-CT1WeightedProfile.mean (logLevels h) (realWeights (weight m)))
    rw [← hMean,← log_exp z,← hj']
    linarith only [htail]
  obtain ⟨h,hh,p,hp,q,hq,hmp,hmq,hnormal,hpower,hfirst⟩ :=
    CT1PerturbedCrossing.crossing (by norm_num : (0:ℝ) < 2) hp₀ hpA hAD hCF
      (weight_mem hm) htest (hUpper (weight m) (weight_mem hm)) (hTail m hm)
  have hh' : h ∈ Icc (0:ℝ) 2 := ⟨hh.1.le,hh.2.le⟩
  have hq' : 0 < q := hA.trans hq
  let y := sample h m
  have sample_pos (m : ℕ) : 0 < Fintype.card (Σ i, Fin (counts m i)) := by
    have he : 0 < (Fintype.card (Σ i, Fin (counts m i)) : ℝ) := by
      rw [sample_card]
      positivity
    exact_mod_cast he
  have actual (m : ℕ) (hm : 0 < m) (s : ℝ) (hs : s ∈ Icc (0:ℝ) 2) (t : ℝ) (ht : 0 < t) :
      (∃ k > 0, ∃ a > 0, TransformedGamma.logLik (sample s m) k t a+Gamma.avgLog (sample s m)=F (weight m,s,t)) ∧
      ∀ k > 0, ∀ a > 0, TransformedGamma.logLik (sample s m) k t a+Gamma.avgLog (sample s m)≤F (weight m,s,t) := by
    have hv := weight_mem hm
    have hn := sample_pos m
    obtain ⟨k,hk,he⟩ := (hF (weight m) hv s hs t ht).1
    have hS := (GBTTrGamma.scaleProfile_spec hn (sample s m) hk ht).1
    have hW : CT1WeightedProfile.value (logLevels s) (realWeights (weight m)) t k =
        GBTTrGamma.scaleProfile (sample s m) k t+Gamma.avgLog (sample s m) := weight_sample_fit s m t k
    rw [hW] at he
    refine ⟨⟨k,hk,TransformedGamma.scale (sample s m) k t,exp_pos _,by simpa only [hS] using he⟩,?_⟩
    intro b hb c hc
    have hB := (hF (weight m) hv s hs t ht).2 b hb
    have hW : CT1WeightedProfile.value (logLevels s) (realWeights (weight m)) t b =
        GBTTrGamma.scaleProfile (sample s m) b t+Gamma.avgLog (sample s m) := weight_sample_fit s m t b
    rw [hW] at hB
    have hScale := (GBTTrGamma.scaleProfile_spec hn (sample s m) hb ht).2 c hc
    linarith only [hScale,hB]
  obtain ⟨k₁,hk₁,a₁,ha₁,hv₁⟩ := (actual m hm h hh' p hp.1).1
  obtain ⟨k₂,hk₂,a₂,ha₂,hv₂⟩ := (actual m hm h hh' q hq').1
  refine ⟨a,ha,fun a' ha' ↦ Nat.find_min' hex ha',d,m,G,hmTest,hLeast,?_,?_,
    h,hh,hm,hfirst,p,hp,q,hq,k₁,hk₁,k₂,hk₂,a₁,ha₁,a₂,ha₂,?_,?_,?_,hpower⟩
  · intro m hm s hs t ht
    obtain ⟨⟨k,hk,a,ha,he⟩,hb⟩ := actual m hm s hs t ht
    exact ⟨⟨k,hk,a,ha,he.symm⟩,fun v ⟨k,hk,a,ha,he⟩ ↦ he ▸ hb k hk a ha⟩
  · intro m hm s hs
    exact hFN (weight m) (weight_mem hm) s hs
  · intro k hk t ht a ha
    have he := ((actual m hm h hh' t ht).2 k hk a ha).trans
      ((hmp (show t ∈ Ici 0 from ht.le)).trans_eq hv₁.symm)
    dsimp [y] at he
    linarith only [he]
  · intro k hk t ht a ha
    have he := ((actual m hm h hh' t ht).2 k hk a ha).trans
      ((hmq (show t ∈ Ici 0 from ht.le)).trans_eq hv₂.symm)
    dsimp [y] at he
    linarith only [he]
  · rw [replicatedNormal, ← hFN (weight m) (weight_mem hm) h hh']
    exact hnormal

/-- Reciprocation preserves both global winners and their distinct powers. -/
theorem reciprocal_replicated_crossing :
    ∃ a : ℕ, TailSeparator a ∧ (∀ a', TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      ReplicateTests a d m G ∧
      (∀ d' m', ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (sample t m) k p a +
            Gamma.avgLog (sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      let y := InverseTransformedGamma.reciprocal (sample h m)
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₂ p₂ a₂) ∧
        replicatedNormal h m < F (h,p₁) ∧ replicatedPower h m < F (h,p₁) := by
  obtain ⟨a,ha,hA,d,m,G,hTest,hLeast,hfit,hN,h,hh,hm,hfirst,p₁,hp₁,p₂,hp₂,k₁,hk₁,k₂,hk₂,a₁,ha₁,a₂,ha₂,h₁,h₂,hFaceN,hFaceP⟩ :=
    replicated_crossing
  let y := InverseTransformedGamma.reciprocal (sample h m)
  have hy : InverseTransformedGamma.reciprocal y = sample h m := by
    funext i
    simp [y,InverseTransformedGamma.reciprocal]
  refine ⟨a,ha,hA,d,m,G,hTest,hLeast,hfit,hN,h,hh,hm,hfirst,p₁,hp₁,p₂,hp₂,
    k₁,hk₁,k₂,hk₂,a₁⁻¹,inv_pos.mpr ha₁,a₂⁻¹,inv_pos.mpr ha₂,?_,?_,hFaceN,hFaceP⟩
  · intro k hk p hp a ha
    change InverseTransformedGamma.logLik y k p a ≤
      InverseTransformedGamma.logLik y k₁ p₁ a₁⁻¹
    rw [InverseTransformedGamma.logLik_reciprocal,
      InverseTransformedGamma.logLik_reciprocal,hy,inv_inv]
    linarith only [h₁ k hk p hp a⁻¹ (inv_pos.mpr ha)]
  · intro k hk p hp a ha
    change InverseTransformedGamma.logLik y k p a ≤
      InverseTransformedGamma.logLik y k₂ p₂ a₂⁻¹
    rw [InverseTransformedGamma.logLik_reciprocal,
      InverseTransformedGamma.logLik_reciprocal,hy,inv_inv]
    linarith only [h₂ k hk p hp a⁻¹ (inv_pos.mpr ha)]

end
end UnivariateML.CT1ReplicatedOutlier

end
