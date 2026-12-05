module
public import Asymptotics.Families.SgedReportedChart
public import Asymptotics.Families.Twopiece3FreeUniformProfile
public import UnivariateML.Family.TwoPiece2SGED
import all UnivariateML.Family.TwoPiece2SGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece3SgedUniformChart
open UnivariateML.TwoPiece2SGED

noncomputable def halfExt (t : ℝ) := Gamma (1+2*t)/(2*Gamma (1+t))
noncomputable def secondExt (t : ℝ) := Gamma (1+3*t)/(3*Gamma (1+t))
noncomputable def varianceExt (t w : ℝ) :=
  secondExt t*w*(1-w)+(secondExt t-halfExt t^2)*(1-2*w)^2

theorem halfExt_eq {v : ℝ} (hv : 0<v) : halfExt (1/v)=SgedRegular.halfMoment v := by
  unfold halfExt SgedRegular.halfMoment UnivariateML.TwoPieceSGED.halfMoment
  rw [show 1+2*(1/v)=2/v+1 by ring,Gamma_add_one (by positivity : (2:ℝ)/v≠0),
    show 1+1/v=1/v+1 by ring,Gamma_add_one (by positivity : (1:ℝ)/v≠0)]
  field_simp [hv.ne',(Gamma_pos_of_pos (by positivity : 0<1/v)).ne']

theorem secondExt_eq {v : ℝ} (hv : 0<v) : secondExt (1/v)=SgedRegular.secondMoment v := by
  unfold secondExt SgedRegular.secondMoment
  rw [show 1+3*(1/v)=3/v+1 by ring,Gamma_add_one (by positivity : (3:ℝ)/v≠0),
    show 1+1/v=1/v+1 by ring,Gamma_add_one (by positivity : (1:ℝ)/v≠0)]
  field_simp [hv.ne',(Gamma_pos_of_pos (by positivity : 0<1/v)).ne']

theorem varianceExt_eq {v w : ℝ} (hv : 0<v) :
    varianceExt (1/v) w=SgedRegular.varianceFactor v w := by
  simp only [varianceExt,SgedRegular.varianceFactor,halfExt_eq hv,secondExt_eq hv]

theorem gamma_derivative (k : ℝ) :
    HasDerivAt (fun t : ℝ ↦ Gamma (1+k*t)) (-eulerMascheroniConstant*k) 0 := by
  have hG : HasDerivAt Gamma (-eulerMascheroniConstant) (1+k*(0:ℝ)) := by simpa using hasDerivAt_Gamma_one
  have h := hG.comp 0 (((hasDerivAt_id (0:ℝ)).const_mul k).const_add 1)
  simpa [Function.comp_def,add_comm,mul_comm] using h

theorem halfExt_derivative : HasDerivAt halfExt (-eulerMascheroniConstant/2) 0 := by
  have h := (gamma_derivative 2).div ((gamma_derivative 1).const_mul 2) (by simp)
  convert h using 1
  · funext t
    simp [halfExt,Pi.div_apply,mul_comm]
  · simp [Gamma_one]
    ring

theorem secondExt_derivative : HasDerivAt secondExt (-2*eulerMascheroniConstant/3) 0 := by
  have h := (gamma_derivative 3).div ((gamma_derivative 1).const_mul 3) (by simp)
  convert h using 1
  · funext t
    simp [secondExt,Pi.div_apply,mul_comm]
  · simp [Gamma_one]
    ring

theorem varianceExt_zero (w : ℝ) : varianceExt 0 w=1/12 := by
  unfold varianceExt halfExt secondExt
  simp [Gamma_one]
  ring

/-- The first-order variance correction is independent of width ratio.
Consequently no first-order skew-dependent SD term can be inserted. -/
theorem varianceExt_derivative (w : ℝ) :
    HasDerivAt (fun t ↦ varianceExt t w) (-eulerMascheroniConstant/6) 0 := by
  have h := ((secondExt_derivative.const_mul w).mul_const (1-w)).add
    ((secondExt_derivative.sub (halfExt_derivative.pow 2)).mul_const ((1-2*w)^2))
  convert h using 1
  · funext t
    simp only [varianceExt,Pi.add_apply,Pi.sub_apply,Pi.pow_apply]
    ring
  · simp [halfExt,Gamma_one]
    ring

noncomputable def centreCorrection (t w total : ℝ) :=
  (1/2-halfExt t)*(1-2*w)*total

/-- Physical support centre minus reported mean. A held reported mean
is NOT the held support-centre restriction at the local n-rate. -/
theorem centreCorrection_eq {v : ℝ} (hv : 0<v) (m a b : ℝ) (hW : a+b≠0) :
    m+(b-a)/2-(m+SgedRegular.halfMoment v*(b-a)) =
      centreCorrection (1/v) (a/(a+b)) (a+b) := by
  unfold centreCorrection
  rw [halfExt_eq hv]
  field_simp [hW]
  ring

theorem centreCorrection_derivative (w total : ℝ) :
    HasDerivAt (fun t ↦ centreCorrection t w total)
      (eulerMascheroniConstant/2*(1-2*w)*total) 0 := by
  convert (((halfExt_derivative.const_sub (1/2)).mul_const (1-2*w)).mul_const total) using 1
  · funext t
    simp [centreCorrection]
  · ring

noncomputable def logSdCorrection (t w : ℝ) := log (12*varianceExt t w)/2

theorem logSdCorrection_derivative (w : ℝ) :
    HasDerivAt (fun t ↦ logSdCorrection t w) (-eulerMascheroniConstant) 0 := by
  have h := ((varianceExt_derivative w).const_mul 12).log (by rw [varianceExt_zero]; norm_num)
  convert h.div_const 2 using 1
  · rfl
  · rw [varianceExt_zero]
    ring

/-- Exact asymmetric distance in units of total width. Reuses the
existence library's transformed GED likelihood. -/
noncomputable def distance (w z : ℝ) := max (-z) 0/w+max z 0/(1-w)

theorem as_ged_eq {n : ℕ} (x : Fin n → ℝ) {v w c b : ℝ}
    (hv : 0<v) (hw : w∈Ioo (0:ℝ) 1) (hb : 0<b) :
    freeShapeLogLik x w v c b =
      UnivariateML.TwoPieceGED.kernelLogLik v (fun i ↦ distance w (x i-c)) 0 b+n*log 2 :=
  as_ged hv hw hb

/-- At any join and width ratio the transformed sample must have
a distance at least its physical range. -/
theorem range_witness {n : ℕ} (x : Fin n → ℝ) (l r : Fin n) {w c : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) :
    ∃ i, x r-x l≤distance w (x i-c) := by
  by_contra! h
  have hl := h l
  have hr := h r
  have hL : (c-x l)/w≤distance w (x l-c) := by
    unfold distance
    have he := div_le_div_of_nonneg_right (le_max_left (-(x l-c)) (0:ℝ)) hw.1.le
    have hnon : 0≤max (x l-c) 0/(1-w) := div_nonneg (le_max_right _ _) (sub_nonneg.mpr hw.2.le)
    rw [neg_sub] at he ⊢
    linarith
  have hR : (x r-c)/(1-w)≤distance w (x r-c) := by
    unfold distance
    have he := div_le_div_of_nonneg_right (le_max_left (x r-c) (0:ℝ)) (sub_nonneg.mpr hw.2.le)
    have hnon : 0≤max (-(x r-c)) 0/w := div_nonneg (le_max_right _ _) hw.1.le
    linarith
  have h1 := (div_lt_iff₀ hw.1).1 (hL.trans_lt hl)
  have h2 := (div_lt_iff₀ (sub_pos.mpr hw.2)).1 (hR.trans_lt hr)
  nlinarith only [h1,h2]

/-- The same deterministic upper shape cutoff holds when the
join and width fraction are arbitrary, for competition with the
sample-range uniform trace. -/
theorem free_join_shape_cutoff {n : ℕ} (hn : 0<n) (x : Fin n → ℝ) (l r : Fin n)
    {w c b v : ℝ} (hw : w∈Ioo (0:ℝ) 1) (hb : 0<b) (hv : 0<v)
    (hr : 0<x r-x l)
    (hcomp : -(n:ℝ)*log (x r-x l)≤freeShapeLogLik x w v c b) :
    v≤UnivariateML.TwoPieceGED.uniformCutoff n := by
  obtain ⟨i,hi⟩ := range_witness x l r (c:=c) hw
  have hx : ∃ i : Fin n,x r-x l≤|distance w (x i-c)-0| :=
    ⟨i,hi.trans (by rw [sub_zero]; exact le_abs_self _)⟩
  apply Twopiece3FreeUniformProfile.finite_shape_cutoff hn
    (fun i ↦ distance w (x i-c)) hr hb hx
  rw [as_ged_eq x hv hw hb] at hcomp
  rw [log_mul (by norm_num : (2:ℝ)≠0) hr.ne']
  linarith

#print axioms varianceExt_derivative
#print axioms free_join_shape_cutoff
end Asymptotics.Twopiece3SgedUniformChart
