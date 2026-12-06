module

public import Asymptotics.Families.Disc2BurrArgmaxUnique
public import Asymptotics.Families.RateupApproxArgmax
import all Asymptotics.Families.Disc2BurrMixedRate
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrWindowFit
open Disc2BurrGlobalRate Disc2BurrBulk Disc2BurrMixedRate
open Disc2BurrCompact Disc2BurrCriterion Disc2BurrCompactRace Disc2BurrArgmaxUnique
open Disc2BurrPoissonPath (sampleSoft)
open Disc2BurrJointRace (firstMark firstMark_meas)
open Twopiece4GedProfilePath (first first_le first_witness first_eq)
local notation "sp" => UnivariateML.BurrHeld.softplus

theorem first_scale {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) {c : ℝ} (hc : 0<c) :
    first hn (fun i ↦ c*d i)=c*first hn d := by
  obtain ⟨j,hj⟩ := first_witness hn d
  have hmin (i : Fin n) : c*d j≤c*d i := mul_le_mul_of_nonneg_left (hj ▸ first_le hn d i) hc.le
  rw [first_eq hn (fun i ↦ c*d i) hmin,hj]

/-- A positive-width fitted endpoint strictly exceeds the sample minimum. -/
theorem smooth_endpoint {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) {p : Burr.Chart}
    (hp : admissible d p) (hw : 0<p.2.2)
    (hf : IsMaxOn (value d) {p | admissible d p} p) :
    first hn d<p.2.1 := by
  let z := first hn d
  have H := hf (show admissible d (p.1,z,0) from ⟨hp.1,le_rfl,fun _ ↦ first_le hn d⟩)
  change value d (p.1,z,0)≤value d p at H
  simp [value,hw.ne',edge] at H
  obtain ⟨j,hj⟩ := first_witness hn d
  have hsp : 0<sp ((p.2.1-d j)/p.2.2) := by
    unfold UnivariateML.BurrHeld.softplus
    exact log_pos (by linarith [exp_pos ((p.2.1-d j)/p.2.2)])
  have hS := hsp.trans_le (Finset.single_le_sum (f:=fun i : Fin n ↦ sp ((p.2.1-d i)/p.2.2))
    (fun _ _ ↦ BurrParetoEdge.softplus_nonneg _) (Finset.mem_univ j))
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  by_contra! H'
  change p.2.1≤z at H'
  have h1 := mul_le_mul_of_nonneg_left H' (show 0≤(n:ℝ)*p.1 by positivity [hp.1])
  have h2 := mul_pos (show 0<1+p.1*p.2.2 by positivity [hp.1]) hS
  linarith

noncomputable def physical {n : ℕ} (a : ℝ) (d : Fin n→ℝ) (p : Burr.Chart) : ℝ×ℝ :=
  ((n:ℝ)*a*p.2.1-firstMark n (fun i ↦ (n:ℝ)*a*d i),(n:ℝ)*a*p.2.2)

theorem physical_mem {n : ℕ} (hn : 0<n) {a R : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {p : Burr.Chart} (hp : admissible d p) (hA : p.1≤2*a)
    (hf : IsMaxOn (value d) {p | admissible d p} p)
    (hW : (n:ℝ)*a*p.2.2≤R) :
    physical a d p∈Disc2BurrUnique.domain R := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hfirst : firstMark n (fun i ↦ (n:ℝ)*a*d i)=(n:ℝ)*a*first hn d := by
    rw [firstMark,dif_pos hn,first_scale hn d (mul_pos hnR ha)]
  rcases eq_or_lt_of_le hp.2.1 with hw|hw
  · left
    simp [physical,hfirst,hw.symm,sharp_endpoint hn d hp hw.symm hf]
  · right
    have hb := smooth_endpoint hn d hp hw hf
    have H := width_gap hn d hp hw hf
    have hAu := mul_le_mul_of_nonneg_right hA (show 0≤(n:ℝ)*p.2.2 by positivity)
    refine ⟨?_,?_,hW⟩
    · change 0≤(n:ℝ)*a*p.2.1-firstMark n _
      rw [hfirst]
      exact sub_nonneg.mpr (mul_le_mul_of_nonneg_left hb.le (by positivity))
    · change (1/2:ℝ)≤(n:ℝ)*a*p.2.2
      nlinarith only [H,hAu]

noncomputable def fittedValue {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (c : ℝ) (p : ℝ×ℝ) :=
  exp (c*p.1-(1+c*p.2/n)*sampleSoft hn x p)

theorem exp_error {c t L v n T R : ℝ}
    (hc : 0≤c) (hc2 : c≤2) (ht : 0≤t) (htT : t≤T) (hL : 0≤L)
    (hv : 0≤v) (hvR : v≤R) (hn : 0<n) :
    |exp (c*t-(1+c*v/n)*L)-exp (t-L)|≤
      exp (2*T)*(|c-1| *T+2*R/n) := by
  let lam := c*v/n
  have hlam : 0≤lam := by unfold lam; positivity
  have hlamR : lam≤2*R/n := div_le_div_of_nonneg_right
    (mul_le_mul hc2 hvR hv (by norm_num)) hn.le
  have hct : c*t≤2*T := by
    have H := mul_le_mul hc2 htT ht (by norm_num : (0:ℝ)≤2)
    simpa using H
  have hE : |exp (c*t-(1+lam)*L)-exp (c*t-L)|≤exp (2*T)*lam := by
    have he : c*t-(1+lam)*L≤c*t-L := by nlinarith [mul_nonneg hlam hL]
    rw [abs_of_nonpos (sub_nonpos.mpr (exp_le_exp.mpr he)),neg_sub]
    have hEq : exp (c*t-L)-exp (c*t-(1+lam)*L)=exp (c*t)*exp (-L)*(1-exp (-lam*L)) := by
      rw [show c*t-L=c*t+(-L) by ring,exp_add,
        show c*t-(1+lam)*L=c*t+(-L)+(-lam*L) by ring,exp_add,exp_add]
      ring
    rw [hEq]
    have h1 : 1-exp (-lam*L)≤lam*L := by linarith [add_one_le_exp (-lam*L)]
    have h2 : exp (-L)*L≤1 := by
      rw [exp_neg,← div_eq_inv_mul]
      exact (div_le_one (exp_pos L)).mpr (by linarith [add_one_le_exp L])
    calc
      _≤ exp (c*t)*exp (-L)*(lam*L) := mul_le_mul_of_nonneg_left h1 (by positivity)
      _ = exp (c*t)*lam*(exp (-L)*L) := by ring
      _≤exp (c*t)*lam := by simpa using mul_le_mul_of_nonneg_left h2 (show 0≤exp (c*t)*lam by positivity)
      _≤_ := mul_le_mul_of_nonneg_right (exp_le_exp.mpr hct) hlam
  have hE2 := exp_lip (a:=c*t-L) (b:=t-L) (L:=2*T) (by linarith) (by linarith)
  have he : |(c*t-L)-(t-L)|=|c-1| *t := by
    rw [show c*t-L-(t-L)=(c-1)*t by ring,abs_mul,abs_of_nonneg ht]
  rw [he] at hE2
  calc
    _≤|exp (c*t-(1+lam)*L)-exp (c*t-L)|+|exp (c*t-L)-exp (t-L)| := abs_sub_le _ _ _
    _≤exp (2*T)*lam+exp (2*T)*(|c-1| *t) := add_le_add hE hE2
    _≤_ := by
      rw [mul_add]
      linarith only [mul_le_mul_of_nonneg_left hlamR (exp_pos (2*T)).le,
        mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left htT (abs_nonneg (c-1))) (exp_pos (2*T)).le]

/-- Uniform closeness on the entire compactified width window. The count
condition provides the tail beyond T; no fitted criterion continuity
or extra localization hypothesis is needed. -/
theorem criterion_error {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c R D T : ℝ}
    (hc : 0≤c) (hc2 : c≤2) (hT : D≤T)
    (S : Finset (Fin n)) (hS : 3*R≤(S.card:ℝ))
    (hD : ∀ i∈S,x i-first hn x≤D)
    (q : K R) :
    |extended (fittedValue hn x c) q.val-extended (finiteValue hn x) q.val|≤
      max (exp (2*T)*(|c-1| *T+2*R/n)) (exp (3*D-T)) := by
  rcases q.property with h|h
  · have he : q.val=(0,0) := h
    simp [extended,he,(exp_pos (3*D-T)).le]
  have hv : 0<q.val.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  by_cases hu : q.val.1=1
  · simp [extended,hv.ne',hu,(exp_pos (3*D-T)).le]
  rw [extended,extended,if_neg hv.ne',if_neg hv.ne',if_neg hu,if_neg hu]
  let t := decode q.val.1
  let v := q.val.2
  let L := sampleSoft hn x (t,v)
  have ht := decode_nonneg h.1
  have hLv : 0≤L := Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  change |exp (c*t-(1+c*v/n)*L)-exp (t-L)|≤_
  by_cases htT : t≤T
  · exact (exp_error hc hc2 ht htT hLv hv.le h.2.2 hnR).trans (le_max_left _ _)
  · have hlow := finite_loss_lower (fun i ↦ x i-first hn x) hv h.2.2 (hT.trans (le_of_not_ge htT)) S hD
    have hl : (S.card:ℝ)*((t-D)/R)≤L := by
      simpa [L,sampleSoft,show ∀ i,t-(x i-first hn x)=t+first hn x-x i from fun _ ↦ by ring] using hlow
    have H1 := exp_tail_bound hc2 ht hv h.2.2 (hT.trans (le_of_not_ge htT)) hS hl
      (z:=1+c*v/n) (by linarith [show 0≤c*v/n by positivity])
    have H2 := exp_tail_bound (c:=1) (by norm_num) ht hv h.2.2 (hT.trans (le_of_not_ge htT)) hS hl (z:=1) le_rfl
    have H2' : exp (t-L)≤exp (3*D-t) := by simpa using H2
    have hE : exp (3*D-t)≤exp (3*D-T) := exp_le_exp.mpr (by linarith)
    exact (abs_le.mpr ⟨by linarith [H2'.trans hE,exp_pos (c*t-(1+c*v/n)*L)],
      by linarith [H1.trans hE,exp_pos (t-L)]⟩).trans (le_max_right _ _)

theorem fitted_eval {n : ℕ} (hn : 0<n) {a A : ℝ} (ha : 0<a) (hA : 0<A)
    (d : Fin n→ℝ) {b w : ℝ} (hw : 0<w) :
    fittedValue hn (fun i ↦ (n:ℝ)*a*d i) (A/a) (physical a d (A,b,w)) =
      exp (value d (A,b,w)-value d (A,first hn d,0)) := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hfirst : firstMark n (fun i ↦ (n:ℝ)*a*d i)=(n:ℝ)*a*first hn d := by
    rw [firstMark,dif_pos hn,first_scale hn d (mul_pos hnR ha)]
  unfold fittedValue physical value
  dsimp only
  rw [hfirst,if_neg hw.ne',if_pos rfl]
  unfold sampleSoft
  rw [first_scale hn d (mul_pos hnR ha)]
  have he (i : Fin n) : (((n:ℝ)*a*b-(n:ℝ)*a*first hn d)+(n:ℝ)*a*first hn d-(n:ℝ)*a*d i)/
      ((n:ℝ)*a*w)=(b-d i)/w := by field_simp; ring
  simp_rw [he]
  unfold edge
  congr 1
  field_simp
  <;> ring

theorem fitted_rechart_eval {n : ℕ} (hn : 0<n) {a A R : ℝ} (ha : 0<a) (hA : 0<A)
    (d : Fin n→ℝ) {p : ℝ×ℝ} (hp : p∈Disc2BurrUnique.domain R) :
    extended (fittedValue hn (fun i ↦ (n:ℝ)*a*d i) (A/a)) (rechart p) =
      exp (value d (A,first hn d+p.1/((n:ℝ)*a),p.2/((n:ℝ)*a))-value d (A,first hn d,0)) := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  rcases hp with h|h
  · have he : p=(0,0) := h
    simp [he,rechart,encode,extended,exp_zero]
  have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  have hw : 0<p.2/((n:ℝ)*a) := div_pos hv (mul_pos hnR ha)
  have ht : 0≤p.1 := h.1
  have hf : physical a d (A,first hn d+p.1/((n:ℝ)*a),p.2/((n:ℝ)*a))=p := by
    unfold physical firstMark
    rw [dif_pos hn,first_scale hn d (mul_pos hnR ha)]
    apply Prod.ext <;> dsimp only <;> field_simp <;> ring
  unfold extended rechart
  dsimp only
  rw [if_neg hv.ne',if_neg (encode_mem ht).2.ne,decode_encode ht]
  have H := fitted_eval hn ha hA d (b:=first hn d+p.1/((n:ℝ)*a)) hw
  rw [hf] at H
  exact H

theorem fitted_max {n : ℕ} (hn : 0<n) {a R : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {p : Burr.Chart} (hp : admissible d p)
    (hf : IsMaxOn (value d) {p | admissible d p} p)
    (hphys : physical a d p∈Disc2BurrUnique.domain R) :
    ∀ q : K R,extended (fittedValue hn (fun i ↦ (n:ℝ)*a*d i) (p.1/a)) q.val≤
      extended (fittedValue hn (fun i ↦ (n:ℝ)*a*d i) (p.1/a)) (rechart (physical a d p)) := by
  have hnR : (0:ℝ)<n := by exact_mod_cast hn
  have hfirst : firstMark n (fun i ↦ (n:ℝ)*a*d i)=(n:ℝ)*a*first hn d := by
    rw [firstMark,dif_pos hn,first_scale hn d (mul_pos hnR ha)]
  have hq : (p.1,first hn d+(physical a d p).1/((n:ℝ)*a),(physical a d p).2/((n:ℝ)*a))=p := by
    unfold physical; rw [hfirst]
    rcases p with ⟨A,b,w⟩
    apply Prod.ext
    · rfl
    · apply Prod.ext <;> dsimp only <;> field_simp <;> ring
  rw [fitted_rechart_eval hn ha hp.1 d hphys,hq]
  intro q
  by_cases h1 : q.val.1=1
  · have hv : 0<q.val.2 := by
      rcases q.property with h|h
      · have he : q.val=(0,0) := h; simp [he] at h1
      · exact (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
    simp [extended,hv.ne',h1,(exp_pos _).le]
  rw [← rechart_unchart q.property h1,fitted_rechart_eval hn ha hp.1 d (unchart_mem q.property)]
  apply exp_le_exp.mpr
  apply sub_le_sub_right
  apply hf
  have hd := unchart_mem q.property
  rcases hd with h|h
  · have he : unchart q.val=(0,0) := h
    simp only [he,zero_div,add_zero]
    exact ⟨hp.1,le_rfl,fun _ ↦ first_le hn d⟩
  · have hw : 0<(unchart q.val).2/((n:ℝ)*a) :=
      div_pos ((by norm_num : (0:ℝ)<1/2).trans_le h.2.1) (mul_pos hnR ha)
    exact ⟨hp.1,hw.le,fun h ↦ False.elim (hw.ne' h)⟩

#print axioms fitted_max
#print axioms criterion_error
end Asymptotics.Disc2BurrWindowFit
end
