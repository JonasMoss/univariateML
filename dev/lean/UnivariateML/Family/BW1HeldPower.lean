module

public import UnivariateML.Family.Shape2Burr
public import UnivariateML.Family.LomaxTwoPoint
public import UnivariateML.Generic.BW1Crossing

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false

@[expose] public section

open Real Set

namespace UnivariateML.BW1HeldPower

noncomputable section

/-- Logarithms of the four powered observations in the written witness. -/
def logData (r : ℝ) : Fin 4 → ℝ := ![0, 51/10, r, 8]

/-- The four positive observations at a held power. -/
def sample (c r : ℝ) (i : Fin 4) : ℝ := exp (logData r i / c)

def poweredData (r : ℝ) (i : Fin 4) : ℝ := exp (logData r i)

/-- Mean softplus of the four powered log observations at log rate `t`. -/
def G (r t : ℝ) : ℝ :=
  Lomax.avg (fun i ↦ BurrHeld.softplus (t + logData r i))

/-- Profile improvement per observation over the optimized Weibull height. -/
def profile (r t : ℝ) : ℝ :=
  t - log (G r t) - G r t + log (Lomax.avg (poweredData r))


/-- The score numerator used by the compact exclusion cells. -/
def score (r t : ℝ) : ℝ :=
  let Q := Lomax.avg (fun i ↦ (1+exp (t+logData r i))⁻¹)
  G r t * Q - (1-Q)

private theorem positive_mean (r : ℝ) : 0 < Lomax.avg (poweredData r) :=
  div_pos (Finset.sum_pos (fun _ _ ↦ exp_pos _) Finset.univ_nonempty) (by norm_num)

private theorem Ar_eq_G (r t : ℝ) :
    LomaxTwoPoint.Ar (poweredData r) (exp t) = G r t := by
  unfold LomaxTwoPoint.Ar G
  congr 1
  funext i
  simp only [poweredData, BurrHeld.softplus, exp_add]

/-- The log-rate derivative is the exact cell score divided by the
positive softplus mean. -/
theorem profile_score (r t : ℝ) : HasDerivAt (profile r) (score r t / G r t) t := by
  let x := poweredData r
  let Q := Lomax.avg (fun i ↦ (1+exp (t+logData r i))⁻¹)
  have hF (v : ℝ) : LomaxTwoPoint.F x (exp v) = profile r v := by
    unfold LomaxTwoPoint.F profile
    rw [show LomaxTwoPoint.Ar x (exp v) = G r v from Ar_eq_G r v,
      log_mul (exp_pos _).ne' (positive_mean r).ne', log_exp]
    ring
  have hQ : LomaxTwoPoint.U x (exp t) = Q := by
    unfold LomaxTwoPoint.U Q
    congr 1
    funext i
    simp only [x,poweredData,exp_add]
  have hQ₀ : 0 < Q := by
    unfold Q Lomax.avg
    exact div_pos (Finset.sum_pos (fun _ _ ↦ by positivity) Finset.univ_nonempty) (by norm_num)
  have h := LomaxTwoPoint.profile_logRate_deriv (x := x) (by decide)
    (fun i ↦ exp_pos (logData r i)) t
  simp_rw [hF] at h
  unfold LomaxTwoPoint.H LomaxTwoPoint.B at h
  rw [hQ, show LomaxTwoPoint.Ar x (exp t) = G r t from Ar_eq_G r t] at h
  convert h using 1
  change (G r t * Q - (1-Q))/G r t = Q/G r t * (G r t - (1-Q)/Q)
  by_cases hg : G r t = 0
  · simp [hg]
  · field_simp

/-- At log rate `t`, this is the conditionally maximizing Burr shape
and its associated physical scale. -/
def fit (c r t : ℝ) : ℝ × ℝ :=
  (Lomax.shape (poweredData r) (exp t), exp (-t/c))

/-- Raising the four physical observations to the held power recovers
the prescribed powered sample. -/
theorem powered_sample {c : ℝ} (hc : 0 < c) (r : ℝ) :
    Transfer.Burr.powered (sample c r) c = poweredData r := by
  funext i
  change exp (logData r i / c) ^ c = exp (logData r i)
  rw [← exp_mul]
  congr 1
  field_simp

/-- The scale of the fitted chart point gives exactly its stated log rate. -/
theorem fit_rate {c : ℝ} (hc : 0 < c) (t : ℝ) :
    Transfer.Burr.rate c (exp (-t/c)) = exp t := by
  rw [Transfer.Burr.rate, ← exp_mul, ← exp_neg]
  congr 1
  field_simp

/-- The profile gap is the optimized Lomax gap per observation. -/
theorem lomax_gap (r t : ℝ) :
    Lomax.logLik (poweredData r) (Lomax.shape (poweredData r) (exp t)) (exp t) -
      Lomax.bestExp (poweredData r) = 4 * profile r t := by
  let x := poweredData r
  have hx (i : Fin 4) : 0 < x i := exp_pos _
  have h := Lomax.profile_gap (x := x) (by decide) hx (exp_pos t)
  have hA : Lomax.A x (exp t * Lomax.avg x) = G r t := by
    unfold Lomax.A G
    congr 1
    funext i
    unfold Lomax.y BurrHeld.softplus
    have he : (exp t * Lomax.avg x) * (x i / Lomax.avg x) =
        exp (t + logData r i) := by
      rw [exp_add]
      change _ = exp t * x i
      have hpos : 0 < Lomax.avg x := positive_mean r
      field_simp [hpos.ne']
    rw [he]
  rw [Lomax.gap, hA, log_mul (exp_pos t).ne' (positive_mean r).ne', log_exp] at h
  unfold profile
  dsimp [x] at h
  norm_num at h
  linarith only [h]

/-- A maximum of the stated log-rate profile gives a physical Burr
maximum at every positive held power, with exactly the same face gap
after multiplying by the sample size. -/
theorem lift_profile {c r t : ℝ} (hc : 0 < c)
    (hm : IsMaxOn (profile r) univ t) :
    let x := sample c r
    let p := fit c r t
    p ∈ Lomax.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ Transfer.Burr.logLik x c q.1 q.2) Lomax.domain p ∧
      Transfer.Burr.logLik x c p.1 p.2 - Transfer.Burr.bestWeibull x c =
        4 * profile r t := by
  intro x p
  let y := poweredData r
  have hx (i : Fin 4) : 0 < x i := exp_pos _
  have hy (i : Fin 4) : 0 < y i := exp_pos _
  have hpow : Transfer.Burr.powered x c = y := powered_sample hc r
  have hs : 0 < p.2 := exp_pos _
  have hpt : Transfer.Burr.rate c p.2 = exp t := fit_rate hc t
  have hp : p ∈ Lomax.domain := ⟨(Lomax.shape_profile (by decide) hy (exp_pos t)).1, hs⟩
  refine ⟨hp, ?_, ?_⟩
  · intro q hq
    have hrate : 0 < Transfer.Burr.rate c q.2 :=
      inv_pos.mpr (rpow_pos_of_pos hq.2 c)
    let v := log (Transfer.Burr.rate c q.2)
    have hev : exp v = Transfer.Burr.rate c q.2 := exp_log hrate
    have hcomp : Lomax.logLik y q.1 (exp v) ≤
        Lomax.logLik y (Lomax.shape y (exp v)) (exp v) := by
      by_cases he : q.1 = Lomax.shape y (exp v)
      · rw [he]
      · exact ((Lomax.shape_profile (by decide) hy (exp_pos v)).2 q.1 hq.1 he).le
    have hval : profile r v ≤ profile r t := hm (mem_univ v)
    have hv := lomax_gap r v
    have ht := lomax_gap r t
    change Transfer.Burr.logLik x c q.1 q.2 ≤ Transfer.Burr.logLik x c p.1 p.2
    rw [Transfer.Burr.logLik_transfer hx c q.1 hq.2,
      Transfer.Burr.logLik_transfer hx c p.1 hs, hpow, hpt, ← hev]
    change Lomax.logLik y q.1 (exp v) + _ ≤
      Lomax.logLik y (Lomax.shape y (exp t)) (exp t) + _
    linarith only [hcomp, hval, hv, ht]
  · rw [Transfer.Burr.logLik_transfer hx c p.1 hs, Transfer.Burr.bestWeibull, hpow, hpt]
    have H := lomax_gap r t
    change Lomax.logLik y (Lomax.shape y (exp t)) (exp t) + _ - (Lomax.bestExp y + _) = _
    linarith only [H]

private theorem avg_mono {x y : Fin 4 → ℝ} (h : ∀ i, x i ≤ y i) :
    Lomax.avg x ≤ Lomax.avg y :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ h i) (by norm_num)

private theorem logData_le {r : ℝ} (hr : r ≤ 8) (i : Fin 4) :
    logData r i ≤ 8 := by
  fin_cases i <;> norm_num [logData] <;> assumption

/-- The right log-rate tail is strictly below the uniform witness threshold
used in the written certificate. -/
theorem right_tail {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) (ht : 16 ≤ t) :
    profile r t < 1/4 := by
  have hr₀ := hr.1
  have hr₁ : r ≤ 8 := hr.2.trans (by norm_num)
  have h₁ : Lomax.avg (poweredData r) ≤ exp 8 := by
    have h := avg_mono (y := fun _ ↦ exp 8)
      (fun i ↦ exp_le_exp.mpr (logData_le hr₁ i))
    have he : Lomax.avg (fun _ : Fin 4 ↦ exp 8) = exp 8 := by
      norm_num [Lomax.avg, Fin.sum_univ_succ]
    exact h.trans_eq he
  have hL : log (Lomax.avg (poweredData r)) ≤ 8 := by
    simpa only [log_exp] using log_le_log (positive_mean r) h₁
  have hG : t + 19/4 ≤ G r t := by
    have hle (z : ℝ) : z ≤ BurrHeld.softplus z := by
      calc
        z = log (exp z) := (log_exp _).symm
        _ ≤ BurrHeld.softplus z := log_le_log (exp_pos _) (by linarith)
    have hh := avg_mono (fun i : Fin 4 ↦ hle (t + logData r i))
    change Lomax.avg (fun i ↦ t + logData r i) ≤ G r t at hh
    apply le_trans _ hh
    norm_num [Lomax.avg, logData, Fin.sum_univ_succ]
    linarith
  have he3 : exp 3 < 83/4 := by
    rw [show (3 : ℝ) = (3 : ℕ) * 1 by norm_num, exp_nat_mul]
    exact (pow_lt_pow_left₀ exp_one_lt_d9 (exp_pos _).le (by decide : 3 ≠ 0)).trans
      (by norm_num)
  have hlG : 3 < log (G r t) := by
    rw [← log_exp (3 : ℝ)]
    exact log_lt_log (exp_pos _) (he3.trans_le (by linarith))
  unfold profile
  linarith

/-- The left log-rate tail is below one thousandth. The bound uses a
rational minorant for the softplus and the exact lower bound on `exp 1`. -/
theorem left_tail {r t : ℝ} (hr : r ≤ 8) (ht : t ≤ -16) :
    profile r t < 1/1000 := by
  let q := 1 + exp (-8) / 2
  let x := poweredData r
  have hq : 0 < q := by dsimp [q]; positivity
  have hG : exp t * Lomax.avg x / q ≤ G r t := by
    have h (i : Fin 4) : exp t * x i / q ≤ BurrHeld.softplus (t + logData r i) := by
      let a := exp (t + logData r i)
      have ha : 0 < a := exp_pos _
      have hab : a ≤ exp (-8) := exp_le_exp.mpr (by linarith [logData_le hr i])
      have he : exp t * x i = a := (exp_add t (logData r i)).symm
      rw [he, BurrHeld.softplus]
      refine le_trans ?_ (le_log_one_add_of_nonneg ha.le)
      have hden : 0 < a+2 := by positivity
      apply (div_le_iff₀ hq).2
      rw [div_mul_eq_mul_div]
      apply (le_div_iff₀ hden).2
      have h := mul_le_mul_of_nonneg_left (show a + 2 ≤ 2*q by dsimp [q]; linarith) ha.le
      nlinarith only [h]
    have hh := avg_mono h
    have HE : exp t * Lomax.avg x / q =
        Lomax.avg (fun i ↦ exp t*x i/q) := by
      unfold Lomax.avg
      simp only [div_eq_mul_inv, mul_assoc, ← Finset.mul_sum, ← Finset.sum_mul]
      ring
    exact HE.trans_le hh
  have hprod : 0 < exp t * Lomax.avg x := mul_pos (exp_pos _) (positive_mean r)
  have hGpos : 0 < G r t := (div_pos hprod hq).trans_le hG
  have hlog := log_le_log (div_pos hprod hq) hG
  rw [log_div hprod.ne' hq.ne', log_mul (exp_pos _).ne' (positive_mean r).ne', log_exp] at hlog
  have he8 : (500 : ℝ) < exp 8 := by
    rw [show (8 : ℝ) = (8 : ℕ) * 1 by norm_num, exp_nat_mul]
    exact (by norm_num : (500 : ℝ) < (2.7 : ℝ)^8).trans
      (pow_lt_pow_left₀ ((by norm_num : (2.7 : ℝ) < 2.7182818283).trans exp_one_gt_d9)
        (by norm_num) (by decide : 8 ≠ 0))
  have he : exp (-8) < 1/500 := by
    rw [exp_neg, one_div]
    exact (inv_lt_inv₀ (exp_pos (8 : ℝ)) (by norm_num : (0 : ℝ) < 500)).2 he8
  have hqlog := log_le_sub_one_of_pos hq
  unfold profile
  change t - log (G r t) - G r t + log (Lomax.avg x) < _
  dsimp [q] at hqlog
  linarith

private theorem softplus_continuous : Continuous BurrHeld.softplus :=
  ((continuous_const (y := (1 : ℝ))).add continuous_exp).log
    (fun z ↦ (add_pos one_pos (exp_pos z)).ne')

/-- The softplus mean is positive at every log rate and deformation value. -/
theorem G_pos (r t : ℝ) : 0 < G r t := by
  unfold G Lomax.avg
  refine div_pos (Finset.sum_pos (fun i _ ↦ ?_) Finset.univ_nonempty) (by norm_num)
  exact log_pos (lt_add_of_pos_right 1 (exp_pos _))

/-- The held-power profile is jointly continuous in deformation and log rate. -/
theorem profile_continuous : Continuous (Function.uncurry profile) := by
  have hdata (i : Fin 4) : Continuous (fun r ↦ logData r i) := by
    fin_cases i <;> simp [logData] <;> fun_prop
  have hmean : Continuous (fun r ↦ Lomax.avg (poweredData r)) := by
    unfold Lomax.avg
    apply Continuous.div_const
    apply continuous_finsetSum
    intro i _
    exact continuous_exp.comp (hdata i)
  have hG : Continuous (fun z : ℝ × ℝ ↦ G z.1 z.2) := by
    unfold G Lomax.avg
    apply Continuous.div_const
    apply continuous_finsetSum
    intro i _
    exact softplus_continuous.comp (continuous_snd.add ((hdata i).comp continuous_fst))
  exact ((continuous_snd.sub (hG.log (fun z ↦ (G_pos z.1 z.2).ne'))).sub hG).add
    ((hmean.log (fun r ↦ (positive_mean r).ne')).comp continuous_fst)


/-- The uniform held-power witness follows from four softplus upper
bounds and elementary lower bounds on the exponential moment. -/
theorem uniform_witness_of_cells
    (h₀ : BurrHeld.softplus (-453/100) ≤ 11/1000)
    (h₁ : BurrHeld.softplus (57/100) ≤ 1019/1000)
    (h₂ : BurrHeld.softplus (149/100) ≤ 1694/1000)
    (h₃ : BurrHeld.softplus (347/100) ≤ 3501/1000)
    (hG : log (6225/4000 : ℝ) ≤ 443/1000)
    (h₄ : 164 ≤ exp (51/10))
    (h₅ : 398 ≤ exp (599/100))
    (h₆ : 2980 ≤ exp 8)
    (hA : 6785/1000 ≤ log (885 : ℝ)) :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100) := by
  intro r hr
  have hsp (a b : ℝ) (h : a ≤ b) :
      BurrHeld.softplus a ≤ BurrHeld.softplus b :=
    log_le_log (by positivity) (add_le_add_right (exp_le_exp.mpr h) 1)
  have htop : G r (-453/100) ≤ 6225/4000 := by
    have h (i : Fin 4) : BurrHeld.softplus (-453/100 + logData r i) ≤
        (![11/1000,1019/1000,1694/1000,3501/1000] : Fin 4 → ℝ) i := by
      have h₂' := (hsp (-453/100+r) (149/100) (by linarith [hr.2])).trans h₂
      fin_cases i <;> norm_num [logData] at * <;> assumption
    have H := avg_mono h
    simpa only [G, Lomax.avg, Fin.sum_univ_succ] using H.trans (by norm_num [Lomax.avg, Fin.sum_univ_succ])
  have hlo : (885 : ℝ) ≤ Lomax.avg (poweredData r) := by
    have h := exp_le_exp.mpr hr.1
    norm_num [Lomax.avg, poweredData, logData, Fin.sum_univ_succ]
    linarith
  have hlog := (log_le_log (G_pos r (-453/100)) htop).trans hG
  have hexp := hA.trans (log_le_log (by norm_num : (0:ℝ) < 885) hlo)
  unfold profile
  linarith only [htop,hlog,hexp]

/-- The two compact log-rate bands in the written certificate. -/
def leftBand : Set ℝ := Icc (-456/100) (-450/100)

def rightBand : Set ℝ := Icc (-139/100) (-132/100)

/-- The compact regional height on a log-rate interval. -/
def bandHeight (B : Set ℝ) (r : ℝ) : ℝ := sSup (profile r '' B)


private def sigmoid (z : ℝ) : ℝ := exp z / (1+exp z)

private def baseProfile (r t : ℝ) : ℝ := t - log (G r t) - G r t

private theorem G_derivative_r (r t : ℝ) :
    HasDerivAt (fun v ↦ G v t) (sigmoid (t+r)/4) r := by
  have ht := (hasDerivAt_id r).const_add t
  have h := ((hasDerivAt_exp (t+r)).comp r ht).const_add 1
  have hs := (hasDerivAt_log (show 1+exp (t+r) ≠ 0 by positivity)).comp r h
  have hs' : HasDerivAt (fun v ↦ BurrHeld.softplus (t+v)) (sigmoid (t+r)) r := by
    simpa only [Function.comp_def, id_eq, BurrHeld.softplus, sigmoid, mul_one, one_mul,
      div_eq_mul_inv, mul_comm] using hs
  have hG (v : ℝ) : G v t =
      (BurrHeld.softplus t + BurrHeld.softplus (t+51/10) +
        BurrHeld.softplus (t+v) + BurrHeld.softplus (t+8))/4 := by
    norm_num [G,Lomax.avg,logData,Fin.sum_univ_succ]
    ring
  simp_rw [hG]
  exact ((hs'.const_add _).add_const _).div_const 4

private theorem base_derivative_r (r t : ℝ) :
    HasDerivAt (fun v ↦ baseProfile v t)
      (-(1+1/G r t)*sigmoid (t+r)/4) r := by
  have h := G_derivative_r r t
  have hl := (hasDerivAt_log (G_pos r t).ne').comp r h
  have P := (hl.const_sub t).sub h
  convert P using 1
  · rfl
  · ring


/-- Uniform bound on the softplus mean over the entire lower log-rate band
from its coordinatewise worst cases. -/
theorem lower_band_mean_of_cells
    (h₀ : BurrHeld.softplus (-450/100) ≤ 12/1000)
    (h₁ : BurrHeld.softplus (60/100) ≤ 104/100)
    (h₂ : BurrHeld.softplus (152/100) ≤ 172/100)
    (h₃ : BurrHeld.softplus (350/100) ≤ 354/100) :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ leftBand, G r t ≤ 8/5 := by
  intro r hr t ht
  have ht' : t ≤ -450/100 := ht.2
  have hsp (a b : ℝ) (h : a ≤ b) : BurrHeld.softplus a ≤ BurrHeld.softplus b :=
    log_le_log (by positivity) (add_le_add_right (exp_le_exp.mpr h) 1)
  have H (i : Fin 4) : BurrHeld.softplus (t+logData r i) ≤
      (![12/1000,104/100,172/100,354/100] : Fin 4 → ℝ) i := by
    fin_cases i <;> norm_num [logData]
    · have H₀ := (hsp t (-450/100) ht').trans h₀
      norm_num at H₀ ⊢
      exact H₀
    · have H₁ := (hsp (t+51/10) (60/100) (by linarith)).trans h₁
      norm_num at H₁ ⊢
      exact H₁
    · have H₂ := (hsp (t+r) (152/100) (by linarith [hr.2])).trans h₂
      norm_num at H₂ ⊢
      exact H₂
    · have H₃ := (hsp (t+8) (350/100) (by linarith)).trans h₃
      norm_num at H₃ ⊢
      exact H₃
  have h := avg_mono H
  norm_num [Lomax.avg, Fin.sum_univ_succ] at h
  change (∑ i, BurrHeld.softplus (t+logData r i))/4 ≤ _
  norm_num [Fin.sum_univ_succ] at h ⊢
  linarith only [h]

/-- Comparing fixed log rates in opposite bands proves strict increase
of their regional height difference. The two premises are uniform
scalar bounds over the lower band. -/
theorem height_difference_increases
    (hG : ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ leftBand, G r t ≤ 8/5)
    (he : 4 < exp (143/100 : ℝ)) :
    StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100)) := by
  have hfixed (t v : ℝ) (ht : t ∈ leftBand) (hv : v ∈ rightBand) :
      StrictMonoOn (fun r ↦ baseProfile r v - baseProfile r t) (Icc (599/100 : ℝ) (602/100)) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
    · exact (continuous_iff_continuousAt.mpr (fun r ↦
        ((base_derivative_r r v).sub (base_derivative_r r t)).continuousAt)).continuousOn
    · intro r hr
      have hr' := interior_subset hr
      change 0 < deriv ((fun u ↦ baseProfile u v) - (fun u ↦ baseProfile u t)) r
      rw [((base_derivative_r r v).sub (base_derivative_r r t)).deriv]
      have hg₁ := G_pos r t
      have hg₂ := G_pos r v
      have hx : (143/100 : ℝ) ≤ t+r := by
        have ht' : -456/100 ≤ t := ht.1
        linarith [hr'.1]
      have hσ₁ : (4/5 : ℝ) < sigmoid (t+r) := by
        unfold sigmoid
        apply (lt_div_iff₀ (by positivity)).mpr
        linarith [he.trans_le (exp_le_exp.mpr hx)]
      have hσ₂ : sigmoid (v+r) ≤ 1 := by unfold sigmoid; exact (div_le_one (by positivity)).mpr (by linarith)
      have hG₂ : (10/3 : ℝ) ≤ G r v := by
        have hsp (z : ℝ) : z ≤ BurrHeld.softplus z := by
          calc
            z = log (exp z) := (log_exp _).symm
            _ ≤ BurrHeld.softplus z := log_le_log (exp_pos _) (by linarith)
        have H := avg_mono (fun i : Fin 4 ↦ hsp (v+logData r i))
        have hv' : -139/100 ≤ v := hv.1
        have hr₀ := hr'.1
        change Lomax.avg (fun i ↦ v + logData r i) ≤ G r v at H
        norm_num [Lomax.avg,logData,Fin.sum_univ_succ] at H
        linarith
      have hL : (13/8 : ℝ) ≤ 1+1/G r t := by
        have H := one_div_le_one_div_of_le hg₁ (hG r hr' t ht)
        linarith
      have hR : 1+1/G r v ≤ (13/10 : ℝ) := by
        have H := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 10/3) hG₂
        linarith
      have hA : (13/10 : ℝ) < (1+1/G r t)*sigmoid (t+r) := by
        have h1 := mul_lt_mul_of_pos_left hσ₁ (show 0 < 1+1/G r t by positivity)
        have h2 := mul_le_mul_of_nonneg_right hL (by norm_num : (0:ℝ) ≤ 4/5)
        linarith
      have hB : (1+1/G r v)*sigmoid (v+r) ≤ (13/10 : ℝ) := by
        exact (mul_le_of_le_one_right (by positivity) hσ₂).trans hR
      rw [neg_mul, neg_mul]
      linarith only [hA,hB]
  intro r₁ h₁ r₂ h₂ hlt
  have cont (r : ℝ) : Continuous (profile r) :=
    profile_continuous.comp (continuous_const.prodMk continuous_id)
  have hR : IsCompact rightBand := isCompact_Icc
  have hL : IsCompact leftBand := isCompact_Icc
  obtain ⟨v,hv,hvval,_⟩ := hR.exists_sSup_image_eq_and_ge ⟨-135/100,by norm_num [rightBand]⟩ (cont r₁).continuousOn
  obtain ⟨t,ht,htval,_⟩ := hL.exists_sSup_image_eq_and_ge ⟨-453/100,by norm_num [leftBand]⟩ (cont r₂).continuousOn
  have hB := hfixed t v ht hv h₁ h₂ hlt
  have hprof : profile r₁ v - profile r₁ t < profile r₂ v - profile r₂ t := by
    change baseProfile r₁ v - baseProfile r₁ t < baseProfile r₂ v - baseProfile r₂ t at hB
    unfold baseProfile at hB
    unfold profile
    linarith only [hB]
  obtain ⟨s,hs,hsval,hsm⟩ := hL.exists_sSup_image_eq_and_ge ⟨-453/100,by norm_num [leftBand]⟩ (cont r₁).continuousOn
  obtain ⟨w,hw,hwval,hwm⟩ := hR.exists_sSup_image_eq_and_ge ⟨-135/100,by norm_num [rightBand]⟩ (cont r₂).continuousOn
  change bandHeight rightBand r₁ - bandHeight leftBand r₁ <
    bandHeight rightBand r₂ - bandHeight leftBand r₂
  have H₁ : profile r₁ t ≤ bandHeight leftBand r₁ := (hsm t ht).trans_eq hsval.symm
  have H₂ : profile r₂ v ≤ bandHeight rightBand r₂ := (hwm v hv).trans_eq hwval.symm
  change bandHeight rightBand r₁ = profile r₁ v at hvval
  change bandHeight leftBand r₂ = profile r₂ t at htval
  linarith only [hprof,H₁,H₂,hvval,htval]

/-- Opposite endpoint orders, strict height-difference monotonicity,
and compact exclusion give the unique crossing and its two global
log-rate winners. -/
theorem profile_crossing_of_comparisons
    (hleft : bandHeight rightBand (599/100) < bandHeight leftBand (599/100))
    (hright : bandHeight leftBand (602/100) < bandHeight rightBand (602/100))
    (hmono : StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100)))
    (hw : ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100))
    (hexclude : ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ Icc (-16 : ℝ) 16,
      t ∉ leftBand ∪ rightBand → score r t ≠ 0 ∨ ∃ v, profile r t < profile r v) :
    ∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        IsMaxOn (profile r) univ t ∧ IsMaxOn (profile r) univ v ∧ 1/4 < profile r t := by
  have hcL : IsCompact leftBand := isCompact_Icc
  have hcR : IsCompact rightBand := isCompact_Icc
  obtain ⟨r,hr,he,_⟩ := BW1Crossing.least_crossing (by norm_num)
    (hcL.continuous_sSup profile_continuous).continuousOn
    (hcR.continuous_sSup profile_continuous).continuousOn hleft hright
  have hr' := Ioo_subset_Icc_self hr
  have hcont : Continuous (profile r) :=
    profile_continuous.comp (continuous_const.prodMk continuous_id)
  obtain ⟨t,ht,htv,htm⟩ := hcL.exists_sSup_image_eq_and_ge
    (show leftBand.Nonempty from ⟨-453/100,by norm_num [leftBand]⟩) hcont.continuousOn
  obtain ⟨v,hv,hvv,hvm⟩ := hcR.exists_sSup_image_eq_and_ge
    (show rightBand.Nonempty from ⟨-135/100,by norm_num [rightBand]⟩) hcont.continuousOn
  have htv' : profile r t = profile r v := htv.symm.trans (he.trans hvv)
  obtain ⟨s,hs,hsm⟩ := (isCompact_Icc (a := (-16 : ℝ)) (b := 16)).exists_isMaxOn
    ⟨0,by norm_num⟩ hcont.continuousOn
  have hwmem : (-453/100 : ℝ) ∈ Icc (-16 : ℝ) 16 := by norm_num
  have hsw : profile r (-453/100) ≤ profile r s := hsm hwmem
  have hsg : IsMaxOn (profile r) univ s := by
    intro z _
    by_cases hz : z ∈ Icc (-16 : ℝ) 16
    · exact hsm hz
    change profile r z ≤ profile r s
    have hl : z < -16 ∨ 16 < z := by
      by_cases h : -16 ≤ z
      · exact Or.inr (lt_of_not_ge fun hz' ↦ hz ⟨h,hz'⟩)
      · exact Or.inl (lt_of_not_ge h)
    rcases hl with hl | hl
    · linarith only [left_tail (hr'.2.trans (by norm_num)) hl.le,hw r hr',hsw]
    · linarith only [right_tail hr' hl.le,hw r hr',hsw]
  have hsband : s ∈ leftBand ∪ rightBand := by
    by_contra hn
    rcases hexclude r hr' s hs hn with hd | hlose
    · have H := (hsg.isLocalMax (by simp)).deriv_eq_zero
      rw [(profile_score r s).deriv] at H
      exact hd ((div_eq_zero_iff.mp H).resolve_right (G_pos r s).ne')
    · obtain ⟨v,hv⟩ := hlose
      exact hv.not_ge (hsg (mem_univ v))
  have hst : profile r s ≤ profile r t := by
    rcases hsband with hl | hh
    · exact htm s hl
    · exact (hvm s hh).trans_eq htv'.symm
  have hgt : IsMaxOn (profile r) univ t := fun _ hz ↦ (hsg hz).trans hst
  have hgv : IsMaxOn (profile r) univ v := fun _ hz ↦ (hgt hz).trans_eq htv'
  refine ⟨r,⟨hr,he,t,ht,v,hv,hgt,hgv,?_⟩,?_⟩
  · exact (hw r hr').trans_le (hsw.trans hst)
  · intro r' hr''
    apply hmono.injOn (Ioo_subset_Icc_self hr''.1) hr'
    change bandHeight rightBand r' - bandHeight leftBand r' =
      bandHeight rightBand r - bandHeight leftBand r
    change bandHeight leftBand r = bandHeight rightBand r at he
    rw [hr''.2.1,he,sub_self,sub_self]

end

end UnivariateML.BW1HeldPower

end
