module
public import Asymptotics.Families.LeftEMGEdgeProfile
public import Asymptotics.Families.LeftGB2KinkLimit
import Mathlib.Analysis.Normed.Group.Tannery
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeRace
open UnivariateML.SkewLSGaussian
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftGB2KinkLimit Twopiece4GedProfilePath Twopiece4ExponentialRace

noncomputable def loss (z : ℝ) := -log (Φ z)

theorem loss_nonneg (z : ℝ) : 0≤loss z := neg_nonneg.mpr (log_nonpos (cdf_pos z).le (cdf_lt_one z).le)
theorem loss_continuous : Continuous loss :=
  (cdf_continuous.log (fun z ↦ (cdf_pos z).ne')).neg

theorem loss_antitone : Antitone loss := by
  intro x y h
  apply neg_le_neg
  exact log_le_log (cdf_pos _) (cdf_strictMono.monotone h)

theorem loss_tail : ∃ C M : ℝ, 0<C ∧ ∀ z≥M, loss z≤C*exp (-z) := by
  let c := 1/sqrt (2*π)+1
  have hc : 0<c := by unfold c; positivity [Real.pi_pos]
  obtain ⟨M,hM⟩ := eventually_atTop.mp (mills.eventually (Iio_mem_nhds (show 1/sqrt (2*π)<c by unfold c; linarith)))
  obtain ⟨N,hN⟩ := eventually_atTop.mp (cdf_atTop.eventually (Ioi_mem_nhds (by norm_num : (1/2:ℝ)<1)))
  refine ⟨2*c,max 2 (max M N),by positivity,?_⟩
  intro z hz
  have hz2 : 2≤z := (le_max_left _ _).trans hz
  have hzM : M≤z := (le_max_left _ _).trans ((le_max_right _ _).trans hz)
  have hzN : N≤z := (le_max_right _ _).trans ((le_max_right _ _).trans hz)
  have hm : z*exp (z^2/2)*Φ (-z)<c := hM z hzM
  have hp : 1/2<Φ z := hN z hzN
  have hnorm : exp z≤z*exp (z^2/2) := by
    have h := exp_le_exp.mpr (show z≤z^2/2 by nlinarith [mul_nonneg (show 0≤z by linarith) (show 0≤z-2 by linarith)])
    exact h.trans (by nlinarith only [mul_le_mul_of_nonneg_right (show 1≤z by linarith) (exp_pos (z^2/2)).le])
  have htail : Φ (-z)≤c*exp (-z) := by
    rw [exp_neg,← div_eq_mul_inv]
    apply (le_div_iff₀ (exp_pos z)).mpr
    have H := mul_le_mul_of_nonneg_right hnorm (cdf_pos (-z)).le
    linarith only [H,hm]
  have hlog := log_le_sub_one_of_pos (inv_pos.mpr (cdf_pos z))
  rw [log_inv] at hlog
  have hL : (Φ z)⁻¹-1 ≤ 2*Φ (-z) := by
    rw [cdf_reflect]
    have H := mul_le_mul_of_nonneg_right hp.le (sub_nonneg.mpr (cdf_lt_one z).le)
    have H' : 1-Φ z≤2*(1-Φ z)*Φ z := by nlinarith only [H]
    have h := (div_le_iff₀ (cdf_pos z)).mpr H'
    calc
      (Φ z)⁻¹-1=(1-Φ z)/Φ z := by field_simp [(cdf_pos z).ne']
      _≤_ := h
  unfold loss
  exact hlog.trans (hL.trans (by linarith only [htail,show 2*c*exp (-z)=2*(c*exp (-z)) by ring]))

theorem loss_bound (L : ℝ) : ∃ C>0,∀ z≥L, loss z≤C*exp (-z) := by
  obtain ⟨C,M,hC,h⟩ := loss_tail
  refine ⟨C+loss L*exp M,by positivity [loss_nonneg L],?_⟩
  intro z hz
  by_cases hzM : M≤z
  · exact (h z hzM).trans (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right (mul_nonneg (loss_nonneg L) (exp_pos _).le)) (exp_pos _).le)
  · have H := loss_antitone hz
    have hE := exp_le_exp.mpr (show 0≤M-z by linarith)
    rw [exp_sub,exp_zero] at hE
    have hE' : 1≤exp M*exp (-z) := by simpa [exp_neg,div_eq_mul_inv] using hE
    have h := mul_le_mul_of_nonneg_left hE' (loss_nonneg L)
    nlinarith only [H,h,mul_nonneg hC.le (exp_pos (-z)).le]

noncomputable def raceCriterion (n : ℕ) (x : ℕ→ℝ) (ell t : ℝ) :=
  t-ell^2/(2*(n:ℝ))-loss (-t/ell)-
    ∑ i∈Finset.range (n-1),loss ((raceGap n x i-t)/ell)

noncomputable def criterion (x : ℕ→ℝ) (ell t : ℝ) :=
  t-loss (-t/ell)-∑' i,loss ((gap x i-t)/ell)

/-- The actual Gaussian-smoothed edge process on the exponential race,
at fixed positive width and contact. All tail marks are controlled by
a summable exponential bound, rather than a bounded-number truncation. -/
theorem race_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell : ℝ} (hell : 0<ell) (t : ℝ) :
    Tendsto (fun n ↦ raceCriterion n x ell t) atTop (𝓝 (criterion x ell t)) := by
  obtain ⟨C,hC,hB⟩ := loss_bound (-t/ell)
  let A (i : ℕ) := (C*exp (t/ell))*exp (-gap x i/ell)
  have hA : Summable A := (gap_summable x hx hg hell).mul_left _
  let f (n i : ℕ) := if i+1<n then loss ((raceGap n x i-t)/ell) else 0
  have hf (i : ℕ) : Tendsto (fun n ↦ f n i) atTop (𝓝 (loss ((gap x i-t)/ell))) := by
    have H := loss_continuous.continuousAt.tendsto.comp (((raceGap_tendsto x i).sub_const t).div_const ell)
    apply H.congr'
    filter_upwards [eventually_gt_atTop (i+1)] with n hn
    simp [f,hn]
  have hT := tendsto_tsum_of_dominated_convergence hA hf (Eventually.of_forall fun n i ↦ by
    by_cases hi : i+1<n
    · unfold f
      rw [if_pos hi,Real.norm_of_nonneg (loss_nonneg _)]
      have hgap := gap_le_raceGap hx hi
      have h0 := (gap_pos hx i).le.trans hgap
      have h := hB ((raceGap n x i-t)/ell) (div_le_div_of_nonneg_right (by linarith) hell.le)
      apply h.trans
      unfold A
      rw [mul_assoc,← exp_add]
      apply mul_le_mul_of_nonneg_left _ hC.le
      apply exp_le_exp.mpr
      have H := div_le_div_of_nonneg_right (sub_le_sub_left hgap t) hell.le
      linarith only [H,show -((raceGap n x i-t)/ell)=(t-raceGap n x i)/ell by ring,show t/ell+ -gap x i/ell=(t-gap x i)/ell by ring]
    · unfold f
      rw [if_neg hi,norm_zero]
      unfold A
      positivity)
  have hS : Tendsto (fun n ↦ ∑ i∈Finset.range (n-1),loss ((raceGap n x i-t)/ell)) atTop
      (𝓝 (∑' i,loss ((gap x i-t)/ell))) := by
    apply hT.congr
    intro n
    rw [tsum_eq_sum (s:=Finset.range (n-1))]
    · apply Finset.sum_congr rfl
      intro i hi
      have H := Finset.mem_range.mp hi
      simp [f,show i+1<n by omega]
    · intro i hi
      have H : ¬ i+1<n := by simp only [Finset.mem_range] at hi; omega
      simp [f,H]
  have h0 : Tendsto (fun n : ℕ ↦ ell^2/(2*(n:ℝ))) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv,mul_inv_rev,mul_assoc,mul_comm,mul_left_comm] using
      (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (ell^2*2⁻¹)
  unfold raceCriterion criterion
  simpa using ((h0.const_sub t).sub_const (loss (-t/ell))).sub hS

/-- Exact sample contrast against the translated exponential located
at the smallest observation, for a fixed common bulk rate. -/
theorem sample_split {n : ℕ} (hn : 0<n) {a ell : ℝ} (ha : 0<a) (hell : 0<ell)
    (x : Fin n→ℝ) (t : ℝ) :
    let y (i : Fin n) := x i/((n:ℝ)*a)
    let M := first hn x/((n:ℝ)*a)
    let w := ell/((n:ℝ)*a)
    (∑ i,EMGRegular.logDensity (y i) (LeftEMGEdge.edgeParam M a (w*(t/ell-a*w)) w 1))-
      (∑ i,(log a-a*(y i-M))) =
      t-ell^2/(2*(n:ℝ))-∑ i,loss ((x i-first hn x-t)/ell) := by
  dsimp only
  let y (i : Fin n) := x i/((n:ℝ)*a)
  let M := first hn x/((n:ℝ)*a)
  let w := ell/((n:ℝ)*a)
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hw : 0<w := by unfold w; positivity
  rw [LeftEMGEdgeProfile.exact_profile y ha hw M (t/ell)]
  unfold LeftEMGEdgeProfile.objective
  have hZ (i : Fin n) : (y i-M)/w-t/ell=(x i-first hn x-t)/ell := by
    unfold y M w
    field_simp [hnR.ne',ha.ne',hell.ne']
  simp_rw [hZ]
  have he (z : ℝ) : log (Φ z)= -loss z := by simp [loss]
  simp_rw [he]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Finset.sum_neg_distrib]
  change ((∑ i : Fin n, (log a-a*(y i-M)))-(n:ℝ)*((a*w)^2/2)+((n:ℝ)*a*w*(t/ell)-(∑ i : Fin n,loss ((x i-first hn x-t)/ell))))-(∑ i : Fin n, (log a-a*(y i-M))) = _
  unfold w
  field_simp [hnR.ne',ha.ne',hell.ne']
  ring

theorem sample_race {n : ℕ} (hn : 0<n) (x : ℕ→ℝ) (hx : ∀ i,0<x i)
    (ell t : ℝ) :
    (∑ i,loss ((arrivals n (1/(n:ℝ)) (fun j ↦ x j.val) i-
        first hn (arrivals n (1/(n:ℝ)) (fun j ↦ x j.val))-t)/ell))=
      loss (-t/ell)+∑ i∈Finset.range (n-1),loss ((raceGap n x i-t)/ell) := by
  cases n with
  | zero => omega
  | succ n =>
    rw [first_race hn x hx,Fin.sum_univ_succ]
    have h0 : arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) 0=x 0 := by
      simp only [arrivals,Fin.cons_zero,Fin.val_zero,show (↑(n+1):ℝ)*(1/(↑(n+1):ℝ))=1 by field_simp,div_one]
    rw [h0,sub_self,zero_sub]
    congr 1
    rw [Finset.sum_fin_eq_sum_range]
    simp only [Nat.add_sub_cancel]
    apply Finset.sum_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    rw [dite_eq_left hj']
    change loss ((arrivals (n+1) (1/((n+1:ℕ):ℝ)) (fun j ↦ x j.val) ⟨j+1,Nat.succ_lt_succ hj'⟩-x 0-t)/ell)=_
    rw [actual_gap hn x j (Nat.succ_lt_succ hj'),add_sub_cancel_left]

#print axioms sample_split
#print axioms sample_race
#print axioms race_limit
end Asymptotics.LeftEMGEdgeRace
