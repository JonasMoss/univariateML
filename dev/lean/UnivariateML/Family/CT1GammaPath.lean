module

public import UnivariateML.Family.GG4InverseTransformedGamma
public import UnivariateML.Generic.CT1ProfileContinuity
public import UnivariateML.Generic.CT1GapLimit
public import UnivariateML.Generic.CT1ProfileSeam
public import UnivariateML.Generic.CT1FirstContact
public import UnivariateML.Generic.CT1GammaTail
public import UnivariateML.Generic.W1Bounds
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
public import Mathlib.Tactic.FinCases
public import Mathlib.Analysis.Real.Pi.Bounds
public import Mathlib.Analysis.Complex.ExponentialBounds

/-! The twelve-observation path used for the transformed-gamma
finite/power contact. Repetitions are retained in the empirical moments. -/

@[expose] public section

namespace UnivariateML.CT1GammaPath

open Real Set Filter
open scoped Topology

noncomputable section

/-- The two legs of the path in base-two log units. -/
def levels (h : ℝ) : Fin 12 → ℝ :=
  if h ≤ 1 then ![-(2+h),2,-2,2,-2,2,-2,2,-2,2,-2,2]
  else ![-3,2,-(3-h),3-h,-(3-h),3-h,-(3-h),3-h,-(3-h),3-h,-(3-h),3-h]

/-- The positive sample on the path. -/
def sample (h : ℝ) (i : Fin 12) : ℝ := exp (log 2 * levels h i)

/-- Every sample on both legs has at most four occupied levels. -/
theorem path_card_le_four (h : ℝ) : (Finset.univ.image (sample h)).card ≤ 4 := by
  classical
  let a := fun z : ℝ ↦ exp (log 2 * z)
  let b := if h ≤ 1 then -(2+h) else -3
  let r := if h ≤ 1 then 2 else 3-h
  let S : Finset ℝ := {a b, a 2, a (-r), a r}
  have hsub : Finset.univ.image (sample h) ⊆ S := by
    intro x hx
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hx
    by_cases hh : h ≤ 1 <;> fin_cases i <;>
      simp [sample, levels, S, a, b, r, hh]
  have hcard : S.card ≤ 4 := by
    calc
      S.card ≤ ({a 2, a (-r), a r} : Finset ℝ).card + 1 := Finset.card_insert_le _ _
      _ ≤ (({a (-r), a r} : Finset ℝ).card + 1) + 1 :=
        Nat.add_le_add_right (Finset.card_insert_le _ _) _
      _ ≤ 4 := by
        have he : ({a (-r), a r} : Finset ℝ).card ≤ 2 := by
          simpa using (Finset.card_insert_le (a (-r)) ({a r} : Finset ℝ))
        omega
  exact (Finset.card_le_card hsub).trans hcard

private theorem levels_zero (h : ℝ) : levels h 0 = if h ≤ 1 then -(2+h) else -3 := by
  by_cases hh : h ≤ 1 <;> simp [levels, hh]

private theorem levels_one (h : ℝ) : levels h 1 = 2 := by
  by_cases hh : h ≤ 1 <;> simp [levels, hh]

/-- Positivity, nonconstancy and the exact upper endpoint of the named
sample on the whole path. Repeated maxima at the leg junction are allowed. -/
theorem path_support (h : ℝ) (hh : h ∈ Icc (0 : ℝ) 3) :
    (∀ i, 0 < sample h i) ∧ (sample h 0 < sample h 1) ∧
    ∀ i, sample h i ≤ sample h 1 := by
  have hlog : 0 < log (2 : ℝ) := log_pos (by norm_num)
  refine ⟨fun i ↦ exp_pos _, ?_, ?_⟩
  · apply exp_lt_exp.mpr
    apply mul_lt_mul_of_pos_left _ hlog
    rw [levels_zero, levels_one]
    split <;> linarith [hh.1]
  · intro i
    apply exp_le_exp.mpr
    apply mul_le_mul_of_nonneg_left _ hlog.le
    rw [levels_one]
    by_cases h₁ : h ≤ 1
    · fin_cases i <;> simp [levels, h₁] <;> linarith [hh.1]
    · fin_cases i <;> simp [levels, h₁] <;> linarith [hh.2]

private theorem continuous_sample (i : Fin 12) : Continuous (fun h ↦ sample h i) := by
  have he (h : ℝ) : levels h = ![-(2+min h 1),2,
      -(3-max h 1),3-max h 1,-(3-max h 1),3-max h 1,
      -(3-max h 1),3-max h 1,-(3-max h 1),3-max h 1,-(3-max h 1),3-max h 1] := by
    by_cases hh : h ≤ 1
    · norm_num [levels, hh, min_eq_left hh, max_eq_right hh]
    · have h' : 1 ≤ h := le_of_not_ge hh
      norm_num [levels, hh, min_eq_right h', max_eq_left h']
  unfold sample
  simp_rw [he]
  fin_cases i <;> simp <;> fun_prop


def logVariance (h : ℝ) : ℝ :=
  Gamma.avg (fun i ↦ (log (sample h i)-Gamma.avgLog (sample h))^2)

/-- Optimized lognormal mean log likelihood on the positive sample path. -/
def normalHeight (h : ℝ) : ℝ :=
  -log (2*π)/2-log (logVariance h)/2-1/2-Gamma.avgLog (sample h)

/-- Optimized upper-cutoff power mean log likelihood on the positive sample path. -/
def powerHeight (h : ℝ) : ℝ :=
  log (log (sample h 1)-Gamma.avgLog (sample h))⁻¹-Gamma.avgLog (sample h)-1

private theorem continuous_log_sample (i : Fin 12) :
    Continuous (fun h ↦ log (sample h i)) :=
  (continuous_sample i).log (fun _ ↦ (exp_pos _).ne')

private theorem continuous_mean_log : Continuous (fun h ↦ Gamma.avgLog (sample h)) :=
  (continuous_finsetSum _ (fun i _ ↦ continuous_log_sample i)).div_const _

private theorem variance_pos {h : ℝ} (hh : h ∈ Icc (0 : ℝ) 3) : 0 < logVariance h := by
  obtain ⟨hpos,hlt,_⟩ := path_support h hh
  have he : ∃ i, log (sample h i) ≠ Gamma.avgLog (sample h) := by
    by_contra! he
    exact hlt.ne (log_injOn_pos (hpos 0) (hpos 1) ((he 0).trans (he 1).symm))
  obtain ⟨i,hi⟩ := he
  exact div_pos (Finset.sum_pos' (fun _ _ ↦ sq_nonneg _) ⟨i, Finset.mem_univ _,
    sq_pos_of_ne_zero (sub_ne_zero.mpr hi)⟩) (by norm_num)

private theorem continuous_normal : ContinuousOn normalHeight (Icc 0 3) := by
  have hV : Continuous logVariance := by
    unfold logVariance Gamma.avg
    exact (continuous_finsetSum _ (fun i _ ↦ ((continuous_log_sample i).sub
      continuous_mean_log).pow 2)).div_const _
  unfold normalHeight
  exact ((continuousOn_const.sub (((hV.continuousOn.log
    (fun _ h ↦ (variance_pos h).ne'))).div_const 2)).sub continuousOn_const).sub
    continuous_mean_log.continuousOn

set_option maxHeartbeats 1800000 in
/-- A joint continuous, attained nuisance profile on the named sample path.
It extends to power zero with the fitted lognormal height. -/
theorem path_profile :
    ∃ L : ℝ × ℝ → ℝ, ContinuousOn L (Icc 0 3 ×ˢ Ici 0) ∧
      (∀ h ∈ Icc (0 : ℝ) 3, L (h,0)=normalHeight h) ∧
      ∀ h ∈ Icc (0 : ℝ) 3, ∀ p > 0,
        (∃ k > 0, ∃ a > 0, TransformedGamma.logLik (sample h) k p a = L (h,p)) ∧
        ∀ k > 0, ∀ a > 0, TransformedGamma.logLik (sample h) k p a ≤ L (h,p) := by
  classical
  let S : Set (ℝ × ℝ) := Icc 0 3 ×ˢ Ioi 0
  let T : Set (ℝ × ℝ) := Icc 0 3 ×ˢ ({0} : Set ℝ)
  have hs (z : ℝ × ℝ) (hz : z ∈ S) :=
    (GBTTrGamma.conditional_score (n := 12) (by decide)
      (path_support z.1 hz.1).1 ⟨0,1,(path_support z.1 hz.1).2.1.ne⟩ hz.2).exists
  let k (z : ℝ × ℝ) : ℝ := if hz : z ∈ S then Classical.choose (hs z hz) else 1
  have hk (z : ℝ × ℝ) (hz : z ∈ S) :=
    show 0 < k z ∧ Gamma.scoreGap (k z) =
      Gamma.jensenGap (TransformedGamma.powerSample (sample z.1) z.2) ∧
      IsMaxOn (fun w ↦ GBTTrGamma.scaleProfile (sample z.1) w z.2) (Ioi 0) (k z) by
      simpa only [k, dif_pos hz] using Classical.choose_spec (hs z hz)
  let F (z : ℝ × ℝ) := GBTTrGamma.scaleProfile (sample z.1) (k z) z.2
  let L (z : ℝ × ℝ) := if 0 < z.2 then F z else normalHeight z.1
  have hEq : Set.EqOn L F S := fun z hz ↦ if_pos hz.2
  have hN : Set.EqOn L (normalHeight ∘ Prod.fst) T := by
    rintro ⟨h,p⟩ hz
    have hp : p=0 := hz.2
    simp [L,hp]
  have hCF : ContinuousOn F S :=
    (CT1ProfileContinuity.continuous_profile (s := S) (n := 12) (by decide)
      (fun z hz ↦ (path_support z.1 hz.1).1) (fun z hz ↦ (hk z hz).1)
      (fun z hz ↦ hz.2) (fun z hz ↦ (hk z hz).2.1)
      (fun i ↦ ((continuous_sample i).comp continuous_fst).continuousOn)
      continuous_snd.continuousOn).2
  have hS : S ∪ T = Icc 0 3 ×ˢ Ici 0 := by
    ext ⟨h,p⟩
    simp only [mem_union, S, T, mem_prod, mem_singleton_iff, mem_Ioi, mem_Ici]
    constructor
    · rintro (⟨hh,hp⟩ | ⟨hh,rfl⟩)
      · exact ⟨hh,hp.le⟩
      · exact ⟨hh,le_rfl⟩
    · rintro ⟨hh,hp⟩
      rcases hp.eq_or_lt with hp | hp
      · exact Or.inr ⟨hh,hp.symm⟩
      · exact Or.inl ⟨hh,hp⟩
  refine ⟨L,?_,fun _ _ ↦ by simp [L],?_⟩
  · rw [← hS]
    intro z hz
    apply continuousWithinAt_union.mpr
    obtain ⟨h,p⟩ := z
    rcases hz with hz | hz
    · refine ⟨hCF.congr hEq _ hz,?_⟩
      have hT : IsClosed T := isClosed_Icc.prod isClosed_singleton
      exact continuousWithinAt_of_notMem_closure (by
        rw [hT.closure_eq]
        exact fun hzT ↦ hz.2.ne' hzT.2)
    · have hp : p=0 := hz.2
      subst p
      have cc : ContinuousOn (normalHeight ∘ Prod.fst) T :=
        continuous_normal.comp continuous_fst.continuousOn
          (fun z (hz : z ∈ T) ↦ hz.1)
      refine ⟨?_,(cc.congr hN) _ hz⟩
      let l := 𝓝[S] ((h,0) : ℝ × ℝ)
      have hP : Tendsto Prod.snd l (𝓝 (0:ℝ)) :=
        continuous_snd.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
      have hS' : ∀ᶠ z in l, z ∈ S := self_mem_nhdsWithin
      have hp' : ∀ᶠ z in l, 0 < z.2 := hS'.mono (fun _ hz ↦ hz.2)
      have hk' : ∀ᶠ z in l, 0 < k z := hS'.mono (fun z hz ↦ (hk z hz).1)
      have hEq' : ∀ᶠ z in l, Gamma.scoreGap (k z) =
          Gamma.jensenGap (TransformedGamma.powerSample (sample z.1) z.2) :=
        hS'.mono (fun z hz ↦ (hk z hz).2.1)
      have hx (i : Fin 12) :
          Tendsto (fun z : ℝ × ℝ ↦ log (sample z.1 i)) l (𝓝 (log (sample h i))) :=
        ((continuous_log_sample i).comp continuous_fst).continuousAt.tendsto.mono_left
          nhdsWithin_le_nhds
      have hM : Tendsto (fun z : ℝ × ℝ ↦ Gamma.avgLog (sample z.1)) l
          (𝓝 (Gamma.avgLog (sample h))) :=
        (continuous_mean_log.comp (continuous_fst : Continuous (Prod.fst : ℝ × ℝ → ℝ))).continuousAt.tendsto.mono_left
          nhdsWithin_le_nhds
      have hg := CT1GapLimit.sample_limit (x := fun z : ℝ × ℝ ↦ sample z.1)
        (v := fun i ↦ log (sample h i)) (p := Prod.snd)
        (by decide : 0 < 12) hx hP (hp'.mono fun _ h ↦ h.ne')
      have hlim := CT1ProfileSeam.profile_limit (variance_pos hz.1) hP hp' hk' hEq' hg hM
      change Tendsto L l (𝓝 (L (h,0)))
      rw [show L (h,0)=normalHeight h by simp [L]]
      apply hlim.congr'
      exact hS'.mono (fun z hz ↦ (hEq hz).symm)
  · intro h hh p hp
    have he := hk (h,p) ⟨hh,hp⟩
    have hw := GBTTrGamma.scaleProfile_spec (by decide : 0 < 12)
      (sample h) he.1 hp
    simp only [L,F,if_pos hp]
    exact ⟨⟨k (h,p),he.1,_,exp_pos _,hw.1⟩, fun w hw' a ha ↦
      ((GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) (sample h) hw' hp).2 a ha).trans
      (isMaxOn_iff.mp he.2.2 w hw')⟩

private def mean (h : ℝ) : ℝ := Gamma.avg (levels h)
private def var (h : ℝ) : ℝ := Gamma.avg (fun i ↦ (levels h i - mean h)^2)

private theorem first_leg {h : ℝ} (hh : h ≤ 1) :
    mean h = -h/12 ∧
    144 * (var h - (2-mean h)^2) = 10*h^2 := by
  have hm : mean h = -h/12 := by
    simp [mean, Gamma.avg, levels, hh, Fin.sum_univ_succ]
    <;> ring
  refine ⟨hm, ?_⟩
  simp [var, Gamma.avg, levels, hh, hm, Fin.sum_univ_succ]
  <;> ring

private theorem second_leg {h : ℝ} (hh : 1 < h) :
    mean h = -1/12 ∧
    144 * var h = 155+120*(3-h)^2 ∧
    Gamma.avg (fun i ↦ (levels h i - mean h)^3) =
      -19/12 + (13+10*(3-h)^2)/48 - 1/864 := by
  have hm : mean h = -1/12 := by
    simp [mean, Gamma.avg, levels, hh.not_ge, Fin.sum_univ_succ]
    <;> ring
  refine ⟨hm, ?_, ?_⟩
  · simp [var, Gamma.avg, levels, hh.not_ge, hm, Fin.sum_univ_succ]
    <;> ring
  · simp [Gamma.avg, levels, hh.not_ge, hm, Fin.sum_univ_succ]
    <;> ring

/-- Verified geometry of the replicated sample up to the rational
second-leg point `h = 2`. The power face strictly exceeds the normal
face throughout this segment, expressed without square roots or logs.
The continued second leg has negative centered third moment. -/
theorem path_moments :
    (∀ h ∈ Icc (0 : ℝ) 2,
      (2-Gamma.avg (levels h))^2 * exp 1 <
        2*π * Gamma.avg (fun i ↦ (levels h i - Gamma.avg (levels h))^2)) ∧
    (∀ h ∈ Ioc (1 : ℝ) 3,
      Gamma.avg (fun i ↦ (levels h i - Gamma.avg (levels h))^3) < 0) := by
  constructor
  · intro h hh
    change (2-mean h)^2 * exp 1 < 2*π*var h
    by_cases h₁ : h ≤ 1
    · obtain ⟨hm, hv⟩ := first_leg h₁
      have hV : (2-mean h)^2 ≤ var h := by nlinarith only [hv, sq_nonneg h]
      have hD : 0 < (2-mean h)^2 := sq_pos_of_pos (by rw [hm]; linarith [hh.1])
      have he : exp 1 < 2*π := by linarith [exp_one_lt_three, pi_gt_three]
      have ht := mul_lt_mul_of_pos_left he hD
      rw [mul_comm _ (2*π)] at ht
      exact ht.trans_le (mul_le_mul_of_nonneg_left hV (show (0:ℝ) ≤ 2*π by positivity))
    · obtain ⟨hm, hv, _⟩ := second_leg (lt_of_not_ge h₁)
      have hV : 275/144 ≤ var h := by
        nlinarith only [hv, hh.2, sq_nonneg (2-h)]
      have h₂ : (625/144 : ℝ)*exp 1 < 2*π*(275/144) := by
        nlinarith only [exp_one_lt_d9, pi_gt_d4]
      rw [hm, show (2-(-1/12 : ℝ))^2 = 625/144 by norm_num]
      exact h₂.trans_le (mul_le_mul_of_nonneg_left hV (show (0:ℝ) ≤ 2*π by positivity))
  · intro h hh
    obtain ⟨_, _, hm⟩ := second_leg hh.1
    have hsq : (3-h)^2 ≤ 4 := by
      have ht := (sq_le_sq₀ (by linarith [hh.2] : 0 ≤ 3-h) (by norm_num : (0 : ℝ) ≤ 2)).mpr
        (by linarith [hh.1])
      norm_num at ht
      exact ht
    change Gamma.avg (fun i ↦ (levels h i - mean h)^3) < 0
    rw [hm]
    linarith

private theorem levels_two (i : Fin 12) :
    levels 2 i = (( ![-3,2,-1,1,-1,1,-1,1,-1,1,-1,1] : Fin 12 → ℤ) i : ℝ) := by
  fin_cases i <;> norm_num [levels]

/-- A finite witness above the power face at the rational second-leg
parameter `h = 2`, where that face still exceeds the lognormal.
The finite witness uses gamma shape one and physical power
`log(5/2)/log 2`. -/
theorem endpoint_above_power :
    let x := sample 2
    let p := log (5/2)/log 2
    let P := log (log (x 1)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1
    0 < p ∧ 0 < TransformedGamma.scale x 1 p ∧
      P < TransformedGamma.logLik x 1 p (TransformedGamma.scale x 1 p) := by
  intro x p P
  let z : ℝ := log (5/2)
  have hTwo : 0 < log (2 : ℝ) := log_pos (by norm_num)
  have hz : z = p*log 2 := by dsimp [p,z]; field_simp [hTwo.ne']
  have h_z : 0 < z := log_pos (by norm_num)
  have hp : 0 < p := div_pos h_z hTwo
  have hm : Gamma.avgLog x = -log 2/12 := by
    simp only [x,sample,Gamma.avgLog,Gamma.avg,log_exp,← Finset.mul_sum]
    have he := (second_leg (by norm_num : (1:ℝ) < 2)).1
    unfold mean Gamma.avg at he
    push_cast at he ⊢
    linear_combination log 2 * he
  have hmax : log (x 1) = 2*log 2 := by
    simp [x,sample,levels_one,mul_comm]
  have hD : log (x 1)-Gamma.avgLog x = (25/12)*log 2 := by rw [hm,hmax]; ring
  have hDpos : 0 < log (x 1)-Gamma.avgLog x := by rw [hD]; positivity
  let y := TransformedGamma.powerSample x p
  have hylog (i : Fin 12) : log (y i) = z*levels 2 i := by
    simp only [y,TransformedGamma.powerSample,x,sample,log_exp]
    rw [← mul_assoc, ← hz]
  have hy (i : Fin 12) :
      y i = (5/2 : ℝ) ^ ((![-3,2,-1,1,-1,1,-1,1,-1,1,-1,1] : Fin 12 → ℤ) i) := by
    have hpos : 0 < y i := exp_pos _
    apply log_injOn_pos hpos (zpow_pos (by norm_num : (0:ℝ) < 5/2) _)
    rw [hylog, levels_two, log_zpow]
    exact mul_comm _ _
  have hAvg : Gamma.avg y = 3469/2000 := by
    simp_rw [Gamma.avg,hy,Fin.sum_univ_succ]
    norm_num
  have hyMean : Gamma.avgLog y = -z/12 := by
    simp only [Gamma.avgLog,Gamma.avg,hylog,← Finset.mul_sum]
    have he := (second_leg (by norm_num : (1:ℝ) < 2)).1
    unfold mean Gamma.avg at he
    push_cast at he ⊢
    linear_combination z * he
  have hzLower : 91/100 < z := by
    have h := (W1Bounds.log_mem_Icc (x := 5/2) (by norm_num) 4).1
    norm_num [Finset.sum_range_succ] at h
    linarith only [h]
  have hE : exp (z/12) < 109/100 := by
    have hh : exp (z/12)^12 = 5/2 := by
      rw [← exp_nat_mul, show (↑(12:ℕ):ℝ)*(z/12)=z by norm_num <;> ring,show z=log (5/2) from rfl,
        exp_log (by norm_num : (0:ℝ) < 5/2)]
    by_contra! hn
    have h := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 109/100) hn 12
    rw [hh] at h
    norm_num at h
  have hpD : p*(log (x 1)-Gamma.avgLog x) = z*(25/12) := by rw [hD,hz]; ring
  have hlt : Gamma.avg y * exp (z/12) < p*(log (x 1)-Gamma.avgLog x) := by
    rw [hAvg,hpD]
    linarith only [hE,hzLower]
  have hc := log_lt_log (by rw [hAvg]; positivity) hlt
  rw [log_mul (by rw [hAvg]; norm_num) (exp_pos _).ne',log_exp,
    log_mul hp.ne' hDpos.ne'] at hc
  refine ⟨hp,exp_pos _,?_⟩
  rw [(GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) x (by norm_num) hp).1]
  dsimp [GBTTrGamma.scaleProfile,P]
  change log (log (x 1)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1 <
    log p-Gamma.avgLog x+1*log 1-1-log (Gamma 1)-1*UnivariateML.Gamma.jensenGap y
  rw [log_inv,Real.Gamma_one,log_one]
  unfold UnivariateML.Gamma.jensenGap
  rw [hyMean]
  linarith only [hc]

private theorem scaled_mean (h : ℝ) : Gamma.avgLog (sample h) = log 2 * mean h := by
  simp only [sample,mean,Gamma.avgLog,Gamma.avg,log_exp,← Finset.mul_sum]
  ring

private theorem scaled_var (h : ℝ) : logVariance h = (log 2)^2 * var h := by
  simp only [logVariance, sample, log_exp, scaled_mean, ← mul_sub, mul_pow,
    var, Gamma.avg, ← Finset.mul_sum]
  ring

private theorem endpoint_gap (h : ℝ) :
    log (sample h 1)-Gamma.avgLog (sample h) = log 2 * (2-mean h) := by
  simp only [sample, log_exp, levels_one, scaled_mean]
  ring

private theorem gap_floor {h : ℝ} (hh : h ∈ Icc (0 : ℝ) 2) :
    2*log 2 ≤ log (sample h 1)-Gamma.avgLog (sample h) := by
  rw [endpoint_gap]
  have hm : mean h ≤ 0 := by
    by_cases h₁ : h ≤ 1
    · rw [(first_leg h₁).1]
      linarith [hh.1]
    · rw [(second_leg (lt_of_not_ge h₁)).1]
      norm_num
  rw [mul_comm 2]
  exact mul_le_mul_of_nonneg_left (by linarith) (log_nonneg (by norm_num))

private theorem normal_lt_power {h : ℝ} (hh : h ∈ Icc (0 : ℝ) 2) :
    normalHeight h < powerHeight h := by
  let D := log (sample h 1)-Gamma.avgLog (sample h)
  let V := logVariance h
  have hTwo : 0 < log (2 : ℝ) := log_pos (by norm_num)
  have hD : 0 < D := (by positivity : 0 < 2*log 2).trans_le (gap_floor hh)
  have hV : 0 < V := variance_pos ⟨hh.1,hh.2.trans (by norm_num)⟩
  have hcmp : D^2*exp 1 < 2*π*V := by
    have h := mul_lt_mul_of_pos_left (path_moments.1 _ hh) (sq_pos_of_pos hTwo)
    dsimp [D,V]
    rw [endpoint_gap,scaled_var]
    dsimp [mean,var]
    nlinarith only [h]
  have hlog := log_lt_log (by positivity : 0 < D^2*exp 1) hcmp
  rw [log_mul (by positivity) (exp_pos _).ne',log_pow,log_exp,
    log_mul (by positivity : 2*π ≠ 0) hV.ne'] at hlog
  unfold normalHeight powerHeight
  change -log (2*π)/2-log V/2-1/2-Gamma.avgLog (sample h) <
    log D⁻¹-Gamma.avgLog (sample h)-1
  rw [log_inv]
  norm_num at hlog
  linarith only [hlog]

private theorem continuous_power : ContinuousOn powerHeight (Icc 0 2) := by
  unfold powerHeight
  have hd : ContinuousOn (fun h ↦ log (sample h 1)-Gamma.avgLog (sample h)) (Icc 0 2) :=
    ((continuous_log_sample 1).sub continuous_mean_log).continuousOn
  have hn (h : ℝ) (hh : h ∈ Icc (0 : ℝ) 2) :
      log (sample h 1)-Gamma.avgLog (sample h) ≠ 0 := by
    have ht : 0 < log (2 : ℝ) := log_pos (by norm_num)
    exact ne_of_gt ((by positivity : 0 < 2*log 2).trans_le (gap_floor hh))
  simp only [log_inv]
  exact ((hd.log hn).neg.sub continuous_mean_log.continuousOn).sub continuousOn_const


private theorem first_leg_below_power {h p k a : ℝ} (hh : h ≤ 1) (h0 : 0 ≤ h)
    (hp : 0 < p) (hk : 0 < k) (ha : 0 < a) :
    TransformedGamma.logLik (sample h) k p a < powerHeight h := by
  let x := sample h
  let y := TransformedGamma.powerSample x p
  let z := p*log 2
  let Δ := log (x 1)-Gamma.avgLog x
  let t := p*Δ
  have hz : 0 < z := mul_pos hp (log_pos (by norm_num))
  have hμ : Gamma.avgLog x = -(log 2*h/12) := by
    dsimp only [x]; rw [scaled_mean, (first_leg hh).1]
    ring
  have hD : Δ = log 2*(2+h/12) := by
    dsimp only [Δ, x]; rw [endpoint_gap, (first_leg hh).1]
    ring
  have hΔ : 0 < Δ := by
    rw [hD]
    exact mul_pos (log_pos (by norm_num)) (by linarith [h0] : 0 < 2+h/12)
  have ht : 0 < t := mul_pos hp hΔ
  have hm : Gamma.avgLog y = p*Gamma.avgLog x := by
    simp only [y,Gamma.avgLog,Gamma.avg,TransformedGamma.powerSample,log_exp,← Finset.mul_sum]
    ring
  have hA : Gamma.avg y = (exp (z*(-(2+h)))+5*exp (z*(-2))+6*exp (z*2))/12 := by
    simp only [y,x,Gamma.avg,TransformedGamma.powerSample,sample,log_exp,
      ← mul_assoc,levels,hh,if_true,Fin.sum_univ_succ]
    norm_num
    ring
  have hJ := convexOn_exp.2 (Set.mem_univ (z*(-(2+h)))) (Set.mem_univ (z*(-2)))
    (show 0 ≤ (1/6:ℝ) by norm_num) (show 0 ≤ (5/6:ℝ) by norm_num)
    (show (1/6:ℝ)+5/6=1 by norm_num)
  simp only [smul_eq_mul] at hJ
  have hJA : exp (z*(-2-h/6)) ≤
      (exp (z*(-(2+h)))+5*exp (z*(-2)))/6 := by
    rw [show z*(-2-h/6) = (1/6)* (z*(-(2+h)))+(5/6)*(z*(-2)) by ring]
    linarith only [hJ]
  have hApos : 0 < Gamma.avg y := by
    rw [hA]
    positivity
  have hCentered : cosh t ≤ Gamma.avg y * exp (-p*Gamma.avgLog x) := by
    rw [Real.cosh_eq]
    have e₁ : exp t = exp (z*2)*exp (-p*Gamma.avgLog x) := by
      rw [← exp_add, hμ]
      congr 1
      dsimp only [t, z]
      rw [hD]
      ring
    have e₂ : exp (-t) = exp (z*(-2-h/6))*exp (-p*Gamma.avgLog x) := by
      rw [← exp_add, hμ]
      congr 1
      dsimp only [t, z]
      rw [hD]
      ring
    rw [e₁,e₂,← add_mul, hA]
    rw [show (exp (z*2)+exp (z*(-2-h/6))) * exp (-p*Gamma.avgLog x) / 2 =
      ((exp (z*2)+exp (z*(-2-h/6)))/2) * exp (-p*Gamma.avgLog x) by ring]
    apply mul_le_mul_of_nonneg_right _ (exp_pos _).le
    linarith only [hJA]
  have hK : GenGammaTwoPoint.cumulant t ≤ Gamma.jensenGap y := by
    have he := log_le_log (Real.cosh_pos t) hCentered
    rw [log_mul hApos.ne' (exp_pos _).ne', log_exp] at he
    unfold GenGammaTwoPoint.cumulant Gamma.jensenGap
    rw [hm]
    convert he using 1 <;> ring
  have hLog : log t = log p+log Δ := log_mul hp.ne' hΔ.ne'
  apply ((GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) x hk hp).2 a ha).trans_lt
  have h := GenGammaTwoPoint.profile_lt_face ht hk
  unfold GenGammaTwoPoint.profile at h
  have he := mul_le_mul_of_nonneg_left hK hk.le
  change GBTTrGamma.scaleProfile x k p < log Δ⁻¹-Gamma.avgLog x-1
  rw [log_inv]
  unfold GBTTrGamma.scaleProfile
  linarith only [h,he,hLog]

private theorem rational_endpoint_above_power :
    let p := 1 / log 2
    0 < p ∧ 0 < TransformedGamma.scale (sample 2) 1 p ∧
      powerHeight 2 < TransformedGamma.logLik (sample 2) 1 p
        (TransformedGamma.scale (sample 2) 1 p) := by
  intro p
  let x := sample 2
  have hTwo : 0 < log (2:ℝ) := log_pos (by norm_num)
  have hp : 0 < p := div_pos one_pos hTwo
  have hz : p*log 2=1 := by dsimp [p]; field_simp [hTwo.ne']
  have hm : Gamma.avgLog x = -log 2/12 := by
    dsimp only [x]; rw [scaled_mean,(second_leg (by norm_num : (1:ℝ) < 2)).1]
    ring
  have hD : log (x 1)-Gamma.avgLog x = (25/12)*log 2 := by
    dsimp only [x]; rw [endpoint_gap,(second_leg (by norm_num : (1:ℝ) < 2)).1]
    ring
  have hDpos : 0 < log (x 1)-Gamma.avgLog x := by rw [hD]; positivity
  let y := TransformedGamma.powerSample x p
  have hy (i : Fin 12) : y i = exp (levels 2 i) := by
    simp [y,x,TransformedGamma.powerSample,sample,← mul_assoc,hz]
  have hA : Gamma.avg y = (exp (-3)+exp 2+5*(exp (-1)+exp 1))/12 := by
    simp_rw [Gamma.avg,hy,Fin.sum_univ_succ]
    norm_num [levels]
    ring
  have hmY : Gamma.avgLog y = -(1/12) := by
    simp only [Gamma.avgLog,Gamma.avg,hy,log_exp,Fin.sum_univ_succ]
    norm_num [levels]
  have h₁ : exp (-3) < 1/20 := by
    rw [exp_neg, show exp (3:ℝ)=exp 1^3 by rw [← exp_nat_mul]; norm_num]
    apply (inv_lt_iff_one_lt_mul₀ (by positivity)).mpr
    have he : (2718/1000:ℝ) < exp 1 := exp_one_gt_d9.trans' (by norm_num)
    have ht := pow_lt_pow_left₀ he (by norm_num : (0:ℝ) ≤ 2718/1000) (by decide : 3 ≠ 0)
    norm_num at ht ⊢
    linarith only [ht]
  have h₂ : exp (2:ℝ) < 7394/1000 := by
    rw [show exp (2:ℝ)=exp 1^2 by rw [← exp_nat_mul]; norm_num]
    have he : exp 1 < (2719/1000:ℝ) := exp_one_lt_d9.trans (by norm_num)
    have ht := pow_lt_pow_left₀ he (exp_pos _).le (by decide : 2 ≠ 0)
    norm_num at ht ⊢
    linarith only [ht]
  have h₃ : exp (-1) < 368/1000 := by
    rw [exp_neg]
    apply (inv_lt_iff_one_lt_mul₀ (exp_pos _)).mpr
    linarith only [exp_one_gt_d9]
  have h₄ : exp 1 < 2719/1000 := exp_one_lt_d9.trans (by norm_num)
  have h₅ : exp (1/12) < 1088/1000 := by
    by_contra! hn
    have he := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 1088/1000) hn 12
    rw [← exp_nat_mul] at he
    norm_num at he
    linarith only [he,h₄]
  have hmom : 0 < Gamma.avg y := by rw [hA]; positivity
  have hsum : Gamma.avg y < 22879/12000 := by rw [hA]; linarith only [h₁,h₂,h₃,h₄]
  have hlt : Gamma.avg y * exp (1/12) < p*(log (x 1)-Gamma.avgLog x) := by
    rw [hD, show p*(25/12*log 2)=25/12 by linear_combination (25/12)*hz]
    exact (mul_lt_mul'' hsum h₅ hmom.le (exp_pos _).le).trans (by norm_num)
  have hc := log_lt_log (mul_pos hmom (exp_pos _)) hlt
  rw [log_mul hmom.ne' (exp_pos _).ne',log_exp,log_mul hp.ne' hDpos.ne'] at hc
  refine ⟨hp,exp_pos _,?_⟩
  rw [(GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) x (by norm_num) hp).1]
  change log (log (x 1)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1 <
    log p-Gamma.avgLog x+1*log 1-1-log (Gamma 1)-1*UnivariateML.Gamma.jensenGap y
  rw [log_inv,Real.Gamma_one,log_one]
  unfold UnivariateML.Gamma.jensenGap
  rw [hmY]
  linarith only [hc]

/-- The rational pair with minimum numerator-denominator sum is uniquely
`(2,1)` in the base-two log units of the written construction. -/
theorem first_rational_bulk_pair :
    (0 < 1 / log (2:ℝ) ∧
      0 < TransformedGamma.scale (sample 2) 1 (1 / log 2) ∧
      powerHeight 2 < TransformedGamma.logLik (sample 2) 1 (1 / log 2)
        (TransformedGamma.scale (sample 2) 1 (1 / log 2))) ∧
    (∀ h ∈ Icc (0:ℝ) 2, normalHeight h < powerHeight h) ∧
    ∀ (u v r s : ℕ), 0 < u → 0 < v → 0 < r → 0 < s →
      u+v+r+s ≤ 5 →
      ∀ k > 0, ∀ a > 0,
      powerHeight ((u:ℝ)/v) <
        TransformedGamma.logLik (sample ((u:ℝ)/v)) k (((r:ℝ)/s)/log 2) a →
      u = 2 ∧ v = 1 ∧ r = 1 ∧ s = 1 := by
  refine ⟨rational_endpoint_above_power,fun _ hh ↦ normal_lt_power hh,?_⟩
  intro u v r s hu hv hr hs hsum k hk a ha hw
  have hv' : 0 < (v:ℝ) := by exact_mod_cast hv
  have h0 : 0 ≤ (u:ℝ)/v := by positivity
  have hp : 0 < ((r:ℝ)/s)/log 2 := by
    have hr' : 0 < (r:ℝ) := by exact_mod_cast hr
    have hs' : 0 < (s:ℝ) := by exact_mod_cast hs
    exact div_pos (div_pos hr' hs') (log_pos (by norm_num))
  have huv : v < u := by
    by_contra! hle
    have hreal : (u:ℝ) ≤ v := by exact_mod_cast hle
    exact (first_leg_below_power ((div_le_one hv').mpr hreal) h0 hp hk ha).not_gt hw
  omega

private theorem start_below_power {p k a : ℝ} (hp : 0 < p) (hk : 0 < k) (ha : 0 < a) :
    TransformedGamma.logLik (sample 0) k p a < powerHeight 0 := by
  let x := sample 0
  let t := p*(2*log 2)
  have hTwo : 0 < log (2:ℝ) := log_pos (by norm_num)
  have ht : 0 < t := mul_pos hp (by positivity)
  have hm : Gamma.avgLog x = 0 := by
    rw [scaled_mean, (first_leg (by norm_num : (0:ℝ) ≤ 1)).1]
    ring
  have hD : log (x 1)-Gamma.avgLog x = 2*log 2 := by
    rw [endpoint_gap, (first_leg (by norm_num : (0:ℝ) ≤ 1)).1]
    ring
  have hY : Gamma.avg (TransformedGamma.powerSample x p) = cosh t := by
    simp only [x, Gamma.avg, TransformedGamma.powerSample, sample, log_exp,
      levels, zero_le_one, if_true, Fin.sum_univ_succ]
    rw [Real.cosh_eq]
    dsimp [t]
    norm_num
    ring_nf
  have hmY : Gamma.avgLog (TransformedGamma.powerSample x p) = p*Gamma.avgLog x := by
    simp only [Gamma.avgLog,Gamma.avg,TransformedGamma.powerSample,log_exp,← Finset.mul_sum]
    ring
  have hK : Gamma.jensenGap (TransformedGamma.powerSample x p) = GenGammaTwoPoint.cumulant t := by
    rw [Gamma.jensenGap,hY,hmY,hm]
    simp [GenGammaTwoPoint.cumulant]
  have he : log t = log p+log (2*log 2) := log_mul hp.ne' (by positivity)
  apply ((GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) x hk hp).2 a ha).trans_lt
  have h := GenGammaTwoPoint.profile_lt_face ht hk
  unfold GenGammaTwoPoint.profile at h
  change GBTTrGamma.scaleProfile x k p < log (log (x 1)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1
  rw [hD,log_inv,hm]
  unfold GBTTrGamma.scaleProfile
  rw [hm,hK]
  linarith only [h,he]

/-- Along the named replicated sample path there is a first finite/power
contact. At that sample the finite maximizer attains the power height,
which strictly exceeds the fitted lognormal value. All earlier positive
parameter triples on the path have mean log likelihood below their power
height. -/
theorem first_finite_power_equality :
    ∃ h ∈ Ioc (0 : ℝ) 2,
      normalHeight h < powerHeight h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0,
        TransformedGamma.logLik (sample h) k p a = powerHeight h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (sample h) k p a ≤ powerHeight h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (sample h') k p a < powerHeight h' := by
  obtain ⟨L,hL,hN,hfit⟩ := path_profile
  let F (h p : ℝ) := L (h,p)-powerHeight h
  have hsub {h : ℝ} (hh : h ∈ Icc (0 : ℝ) 2) : h ∈ Icc (0 : ℝ) 3 :=
    ⟨hh.1,hh.2.trans (by norm_num)⟩
  have hL' : ContinuousOn L (Icc (0 : ℝ) 2 ×ˢ Ici (0 : ℝ)) :=
    hL.mono (fun _ hz ↦ ⟨hsub hz.1,hz.2⟩)
  have hC : ContinuousOn (powerHeight ∘ Prod.fst) (Icc (0 : ℝ) 2 ×ˢ Ici (0 : ℝ)) :=
    continuous_power.comp continuous_fst.continuousOn (fun _ hz ↦ hz.1)
  have hF : ContinuousOn (Function.uncurry F) (Icc 0 2 ×ˢ Ici 0) := hL'.sub hC
  obtain ⟨d,hd,hsmall⟩ := CT1FirstContact.below_near_zero hF (fun h hh ↦ by
    change L (h,0)-powerHeight h < 0
    rw [hN h (hsub hh)]
    exact sub_neg.mpr (normal_lt_power hh))
  let p₀ := log (5/2)/log 2
  have hp₀ : 0 < p₀ := endpoint_above_power.1
  let l := min d p₀
  have hl : 0 < l := lt_min hd hp₀
  have hlog : 0 < 2*log (2:ℝ) := mul_pos (by norm_num) (log_pos (by norm_num))
  let cutoff := 12*exp (-Gamma.digamma 1)/(2*log 2)
  let u := max cutoff p₀
  have hlu : l ≤ u := (min_le_right _ _).trans (le_max_right _ _)
  have hlarge (h : ℝ) (hh : h ∈ Icc (0 : ℝ) 2) (p : ℝ) (hp : u < p) : F h p < 0 := by
    have hp' : 0 < p := (hl.trans_le hlu).trans hp
    have hcut := (div_lt_iff₀ hlog).mp ((le_max_left cutoff p₀).trans_lt hp)
    have hCut' := hcut.trans_le (mul_le_mul_of_nonneg_left (gap_floor hh) hp'.le)
    have hS := path_support h (hsub hh)
    obtain ⟨k,hk,a,ha,he⟩ := (hfit h (hsub hh) p hp').1
    exact sub_neg.mpr (he ▸ CT1GammaTail.tail_below_face (by decide) hS.1
      ⟨0,1,hS.2.1.ne⟩ 1 hp' hCut' k hk a ha)
  have hin (p : ℝ) (hp : p ∈ Icc l u) : F 0 p < 0 := by
    have hpos := hl.trans_le hp.1
    obtain ⟨k,hk,a,ha,he⟩ := (hfit 0 (by norm_num) p hpos).1
    exact sub_neg.mpr (he ▸ start_below_power hpos hk ha)
  have htwo : (2 : ℝ) ∈ Icc (0 : ℝ) 3 := by norm_num
  have hend : 0 < F 2 p₀ := sub_pos.mpr (endpoint_above_power.2.2.trans_le
    ((hfit 2 htwo p₀ hp₀).2 1 one_pos _ endpoint_above_power.2.1))
  obtain ⟨h,hh,⟨p,hp,he⟩,hmax,hprev⟩ :=
    CT1FirstContact.first_contact (a := 0) (b := 2) zero_le_two hl hlu
      (hF.mono fun _ hz ↦ ⟨hz.1, (hl.trans_le hz.2.1).le⟩)
      (fun h hh p hp hnot ↦ by
        by_cases hpl : p < l
        · exact hsmall h hh p ⟨hp.le,hpl.le.trans (min_le_left _ _)⟩
        · exact hlarge h hh p (lt_of_not_ge fun hpu ↦ hnot ⟨le_of_not_gt hpl,hpu⟩))
      hin ⟨p₀,⟨min_le_right _ _,le_max_right _ _⟩,hend⟩
  have hh' : h ∈ Icc (0 : ℝ) 2 := ⟨hh.1.le,hh.2⟩
  obtain ⟨k,hk,a,ha,hw⟩ := (hfit h (hsub hh') p hp).1
  exact ⟨h,hh,normal_lt_power hh',⟨k,hk,p,hp,a,ha,hw.trans (sub_eq_zero.mp he)⟩,
    fun b hb t ht c hc ↦ ((hfit h (hsub hh') t ht).2 b hb c hc).trans
      (sub_nonpos.mp (hmax t ht)),
    fun g hg b hb t ht c hc ↦ ((hfit g (hsub ⟨hg.1,hg.2.le.trans hh.2⟩) t ht).2 b hb c hc).trans_lt
      (sub_neg.mp (hprev g hg t ht))⟩

/-- The same first contact gives an attained finite/Pareto tie on the
reciprocal sample. Both heights are expressed as mean log likelihoods
on the observed inverse-transformed-gamma scale. -/
theorem reciprocal_first_finite_pareto_equality :
    let Y := fun h ↦ InverseTransformedGamma.reciprocal (sample h)
    let P := fun h ↦ log (Gamma.avgLog (Y h)-log (Y h 1))⁻¹-Gamma.avgLog (Y h)-1
    let N := fun h ↦ -log (2*π)/2 -
      log (Gamma.avg (fun i ↦ (log (Y h i)-Gamma.avgLog (Y h))^2))/2-1/2-Gamma.avgLog (Y h)
    ∃ h ∈ Ioc (0 : ℝ) 2,
      N h < P h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0, InverseTransformedGamma.logLik (Y h) k p a = P h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0, InverseTransformedGamma.logLik (Y h) k p a ≤ P h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        InverseTransformedGamma.logLik (Y h') k p a < P h' := by
  intro Y P N
  have hmean (h : ℝ) : Gamma.avgLog (Y h) = -Gamma.avgLog (sample h) := by
    simp [Y,InverseTransformedGamma.reciprocal,Gamma.avgLog,Gamma.avg,log_inv,
      Finset.sum_neg_distrib,neg_div]
  have ht (h : ℝ) (k p a : ℝ) :
      InverseTransformedGamma.logLik (Y h) k p a =
        TransformedGamma.logLik (sample h) k p a⁻¹-2*Gamma.avgLog (Y h) := by
    rw [InverseTransformedGamma.logLik_reciprocal]
    have hr : InverseTransformedGamma.reciprocal (Y h) = sample h := by
      funext i
      simp [Y,InverseTransformedGamma.reciprocal]
    rw [hr]
    ring
  have hP (h : ℝ) : P h = powerHeight h-2*Gamma.avgLog (Y h) := by
    change log (Gamma.avgLog (Y h)-log (Y h 1))⁻¹-Gamma.avgLog (Y h)-1 = _
    have he : Gamma.avgLog (Y h)-log (Y h 1) = log (sample h 1)-Gamma.avgLog (sample h) := by
      rw [hmean]
      simp [Y,InverseTransformedGamma.reciprocal,log_inv,sub_eq_add_neg,add_comm]
    rw [he,hmean,powerHeight]
    ring
  have hN (h : ℝ) : N h = normalHeight h-2*Gamma.avgLog (Y h) := by
    have he (i : Fin 12) :
        (log (Y h i)-Gamma.avgLog (Y h))^2 = (log (sample h i)-Gamma.avgLog (sample h))^2 := by
      rw [hmean]
      simp only [Y,InverseTransformedGamma.reciprocal,log_inv]
      ring
    unfold N normalHeight logVariance
    simp_rw [he]
    rw [hmean]
    ring
  obtain ⟨h,hh,hNP,⟨k,hk,p,hp,a,ha,hE⟩,hmax,hbefore⟩ := first_finite_power_equality
  refine ⟨h,hh,?_,⟨k,hk,p,hp,a⁻¹,inv_pos.mpr ha,?_⟩,?_,?_⟩
  · rw [hN,hP]
    exact sub_lt_sub_right hNP _
  · rw [ht,hP,inv_inv,hE]
  · intro b hb q hq c hc
    rw [ht,hP]
    exact sub_le_sub_right (hmax b hb q hq c⁻¹ (inv_pos.mpr hc)) _
  · intro g hg b hb q hq c hc
    rw [ht,hP]
    exact sub_lt_sub_right (hbefore g hg b hb q hq c⁻¹ (inv_pos.mpr hc)) _

/-- The bulk path is continuous coordinatewise. Until `h = 2` its
normal fit lies below the power face, and at `h = 0` every finite value
also lies strictly below that face. -/
theorem bulk_path_properties :
    (∀ i, Continuous (fun h ↦ sample h i)) ∧
    (∀ h ∈ Icc (0:ℝ) 2, 2*log 2 ≤ log (sample h 1)-Gamma.avgLog (sample h)) ∧
    (∀ h ∈ Icc (0:ℝ) 2, normalHeight h < powerHeight h) ∧
    (∀ k > 0, ∀ p > 0, ∀ a > 0, TransformedGamma.logLik (sample 0) k p a < powerHeight 0) :=
  ⟨continuous_sample,fun _ hh ↦ gap_floor hh,fun _ hh ↦ normal_lt_power hh,
    fun _ hk _ hp _ ha ↦ start_below_power hp hk ha⟩

/-- Evaluating a shape inversely proportional to the power and endpoint
gap approaches the power height uniformly from below along the bulk path. -/
theorem uniform_bulk_approach (L : ℝ × ℝ → ℝ)
    (hL : ∀ h ∈ Icc (0:ℝ) 2, ∀ p > 0, ∀ k > 0, ∀ a > 0,
      TransformedGamma.logLik (sample h) k p a ≤ L (h,p))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ B > 0, ∀ h ∈ Icc (0:ℝ) 2, ∀ p ≥ B, powerHeight h-ε < L (h,p) := by
  let Err (k : ℝ) := k*log k-k-log (Gamma (k+1))
  have hE : ContinuousAt Err 0 := by
    have h0 : ContinuousAt (fun t : ℝ ↦ log (Gamma (t+1))) 0 := by
      have hg : ContinuousAt (fun t : ℝ ↦ log (Gamma t)) 1 :=
        ((Real.hasDerivAt_Gamma_of_pos (by norm_num : (0:ℝ) < 1)).continuousAt.log (by simp))
      have ht : ContinuousAt (fun t : ℝ ↦ t+1) 0 := by fun_prop
      exact hg.comp_of_eq ht (by norm_num)
    exact (continuous_mul_log.continuousAt.sub continuous_id.continuousAt).sub h0
  have hE0 : Err 0=0 := by simp [Err]
  have hn : Err ⁻¹' Ioi (-ε) ∈ 𝓝 (0:ℝ) :=
    hE.tendsto (Ioi_mem_nhds (by rw [hE0]; linarith))
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp hn
  let c := 2*log (2:ℝ)
  have hc : 0 < c := mul_pos (by norm_num) (log_pos (by norm_num))
  let B := 1/(r*c)+1
  have hB : 0 < B := by dsimp [B]; positivity
  refine ⟨B,hB,fun h hh p hp ↦ ?_⟩
  let x := sample h
  let Δ := log (x 1)-Gamma.avgLog x
  have hΔc : c ≤ Δ := gap_floor hh
  have hΔ : 0 < Δ := hc.trans_le hΔc
  have hep : 0 < p := hB.trans_le hp
  let k := (p*Δ)⁻¹
  have hk : 0 < k := inv_pos.mpr (mul_pos hep hΔ)
  have hj : 1 < p*(r*c) :=
    (div_lt_iff₀ (mul_pos hr hc)).mp (lt_of_lt_of_le (lt_add_one _) hp)
  have hkR : k < r := by
    apply (inv_lt_iff_one_lt_mul₀ (mul_pos hep hΔ)).mpr
    have he := (mul_le_mul_of_nonneg_left hΔc hr.le)
    have he' := (mul_le_mul_of_nonneg_left he hep.le)
    nlinarith only [hj,he']
  have he : -ε < Err k := hball (by
    change dist k 0 < r
    simpa [Real.dist_eq,abs_of_pos hk] using hkR)
  let y := TransformedGamma.powerSample x p
  have hx := path_support h ⟨hh.1,hh.2.trans (by norm_num)⟩
  have hy (i : Fin 12) : y i ≤ y 1 := by
    apply exp_le_exp.mpr
    exact mul_le_mul_of_nonneg_left (log_le_log (hx.1 i) (hx.2.2 i)) hep.le
  have hyAvg : Gamma.avg y ≤ y 1 := by
    unfold Gamma.avg
    apply (div_le_iff₀ (by norm_num : (0:ℝ) < 12)).mpr
    simpa [nsmul_eq_mul,mul_comm] using Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hy i)
  have hyPos : 0 < Gamma.avg y := by
    exact div_pos
      (Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩) (by norm_num)
  have hK : Gamma.jensenGap y ≤ p*Δ := by
    have hY := log_le_log hyPos hyAvg
    change log (Gamma.avg y) ≤ log (exp (p*log (x 1))) at hY
    rw [log_exp] at hY
    have hm : Gamma.avgLog y = p*Gamma.avgLog x := by
      simp only [y,Gamma.avgLog,Gamma.avg,TransformedGamma.powerSample,log_exp,← Finset.mul_sum]
      ring
    rw [Gamma.jensenGap,hm]
    dsimp [Δ]
    linarith only [hY,mul_sub p (log (x 1)) (Gamma.avgLog x)]
  have hScaled := mul_le_mul_of_nonneg_left hK hk.le
  rw [show k*(p*Δ)=1 by dsimp [k]; field_simp [(mul_pos hep hΔ).ne']] at hScaled
  have hLogK : log p+log k=log Δ⁻¹ := by
    simp only [k,log_inv,log_mul hep.ne' hΔ.ne']
    ring
  have hRec : log (Gamma (k+1)) = log k+log (Gamma k) := by
    rw [Gamma_add_one hk.ne',log_mul hk.ne' (Gamma_pos_of_pos hk).ne']
  have hU := hL h hh p hep k hk (TransformedGamma.scale x k p) (exp_pos _)
  rw [(GBTTrGamma.scaleProfile_spec (by decide : 0 < 12) x hk hep).1] at hU
  apply lt_of_lt_of_le _ hU
  change log Δ⁻¹-Gamma.avgLog x-1-ε < GBTTrGamma.scaleProfile x k p
  change log Δ⁻¹-Gamma.avgLog x-1-ε <
    log p-Gamma.avgLog x+k*log k-k-log (Gamma k)-k*Gamma.jensenGap y
  dsimp [Err] at he
  rw [hRec] at he
  linarith only [he,hScaled,hLogK]

/-- Continuity of the optimized power face on the crossing segment. -/
theorem continuous_power_on_segment : ContinuousOn powerHeight (Icc 0 2) := continuous_power

end
end UnivariateML.CT1GammaPath

end
