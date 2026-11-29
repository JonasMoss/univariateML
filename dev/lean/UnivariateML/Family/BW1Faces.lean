module

public import UnivariateML.Family.BW1Burr
public import UnivariateML.Family.BW1Bulk
public import UnivariateML.Family.BW1LeftCover
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.longLine false
set_option linter.style.whitespace false

@[expose] public section

open Real Set
open UnivariateML.BW1Burr

namespace UnivariateML.BW1Faces

noncomputable section

local notation "P" => BurrFree.paretoValue
local notation "avg" => BurrHeld.avg
local notation "sp" => BurrHeld.softplus
local notation "logSum" => BW1Bounds.logSum
local notation "logError" => BW1Bounds.logError

local macro "bw_num" : tactic => `(tactic| norm_num [mem_Icc, BW1Bounds.logSum, BW1Bounds.logError])
local macro "exp_num" : tactic => `(tactic| norm_num [Finset.sum_range_succ])

private theorem log_cell (x y : ℝ) (e : ℤ) (l h : ℝ)
    (hy : y ∈ Icc (1 : ℝ) 2) (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) - |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) + |(e : ℝ)| / 20000000000 +
      logSum y + logError y ≤ h) : log x ∈ Icc l h :=
  BW1Bounds.log_enclosure hy he hl hh

private theorem right_witness :
    P (bulk 1) + 3/1000 < objective 1 (1,4932/1000,-2624/1000) := by
  have hc := log_cell (1233/250) (1233/1000) (2) (1595743/1000000) (797873/500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hd := log_cell (565739/1050000) (565739/525000) (-1) (-309207/500000) (-618411/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have he0 : exp (-1889/250) ≤ (131/250000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h0 := log_cell (250131/250000) (250131/250000) (0) (261/500000) (21/40000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d0 := log_le_log (show 0 < 1 + exp (-1889/250) by positivity)
    (add_le_add_right he0 1)
  rw [show (1 : ℝ) + (131/250000) = (250131/250000) by norm_num] at d0
  have hb0 := d0.trans h0.2
  have he1 : exp (-328/125) ≤ (36257/500000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h1 := log_cell (536257/500000) (536257/500000) (0) (17501/250000) (70007/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d1 := log_le_log (show 0 < 1 + exp (-328/125) by positivity)
    (add_le_add_right he1 1)
  rw [show (1 : ℝ) + (36257/500000) = (536257/500000) by norm_num] at d1
  have hb1 := d1.trans h1.2
  have he2 : exp (-18111271/12500000) ≤ (23483/100000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h2 := log_cell (123483/100000) (123483/100000) (0) (52733/250000) (42187/200000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d2 := log_le_log (show 0 < 1 + exp (-18111271/12500000) by positivity)
    (add_le_add_right he2 1)
  rw [show (1 : ℝ) + (23483/100000) = (123483/100000) by norm_num] at d2
  have hb2 := d2.trans h2.2
  have he3 : exp (-403/1250) ≤ (72441/100000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h3 := log_cell (172441/100000) (172441/100000) (0) (544883/1000000) (272443/500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d3 := log_le_log (show 0 < 1 + exp (-403/1250) by positivity)
    (add_le_add_right he3 1)
  rw [show (1 : ℝ) + (72441/100000) = (172441/100000) by norm_num] at d3
  have hb3 := d3.trans h3.2
  have he4 : exp (4/625) ≤ (503211/500000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h4 := log_cell (1003211/500000) (1003211/1000000) (1) (21761/31250) (139271/200000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d4 := log_le_log (show 0 < 1 + exp (4/625) by positivity)
    (add_le_add_right he4 1)
  rw [show (1 : ℝ) + (503211/500000) = (1003211/500000) by norm_num] at d4
  have hb4 := d4.trans h4.2
  have he5 : exp (577/250) ≤ (10054297/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have h5 := log_cell (11054297/1000000) (11054297/8000000) (3) (1201409/500000) (2402821/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have d5 := log_le_log (show 0 < 1 + exp (577/250) by positivity)
    (add_le_add_right he5 1)
  rw [show (1 : ℝ) + (10054297/1000000) = (11054297/1000000) by norm_num] at d5
  have hb5 := d5.trans h5.2
  apply right_witness_of_cells
  · linarith only [hc.1]
  · linarith only [hd.1]
  · norm_num [BurrHeld.softplus] at hb0 ⊢
    linarith only [hb0]
  · norm_num [BurrHeld.softplus] at hb1 ⊢
    linarith only [hb1]
  · norm_num [BurrHeld.softplus] at hb2 ⊢
    linarith only [hb2]
  · norm_num [BurrHeld.softplus] at hb3 ⊢
    linarith only [hb3]
  · norm_num [BurrHeld.softplus] at hb4 ⊢
    linarith only [hb4]
  · norm_num [BurrHeld.softplus] at hb5 ⊢
    linarith only [hb5]

private def uniformWeight : Fin 7 → ℝ :=
  ![102739/1000000,22063/100000,459059/1000000,568519/1000000,
    568519/1000000,2540267/1000000,2540267/1000000]

private def ratio : ℝ := 32732336557/56573900000

private theorem uniform_gap :
    3/1000000 < log ratio + 1 - avg (fun i ↦ uniformWeight i * log (uniformWeight i)) := by
  have h0 := log_cell (102739/1000000) (102739/62500) (-4) (-4551127/2000000) (-227556347/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h1 := log_cell (22063/100000) (22063/12500) (-3) (-7556341/5000000) (-151126817/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h2 := log_cell (459059/1000000) (459059/250000) (-2) (-15571531/20000000) (-19464413/25000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h3 := log_cell (568519/1000000) (568519/500000) (-1) (-7059007/12500000) (-56472053/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h4 := log_cell (568519/1000000) (568519/500000) (-1) (-7059007/12500000) (-56472053/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h5 := log_cell (2540267/1000000) (2540267/2000000) (1) (46613459/50000000) (93226921/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h6 := log_cell (2540267/1000000) (2540267/2000000) (1) (46613459/50000000) (93226921/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have h7 := log_cell (32732336557/56573900000) (32732336557/28286950000) (-1) (-54718429/100000000) (-27359213/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  norm_num [uniformWeight, ratio, BurrHeld.avg, Fin.sum_univ_succ]
  linarith only [h0.2,h1.2,h2.2,h3.2,h5.2,h7.1]

private theorem uniform_upper {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    (∀ c > 0, ∀ b, weibullObjective u c b ≤ P (bulk u) - 2/1000000) ∧
    (∀ k ≥ cap, ∀ c > 0, ∀ b, objective u (k,c,b) ≤ P (bulk u) - 9/10000000) := by
  let v := uniformWeight
  let D := avg (bulk u)
  let A := avg (fun i ↦ (v i-1)*bulk u i)
  have hu₀ := hu.1
  have hu₁ := hu.2
  have hD : 0 < D := by
    norm_num [D, BurrHeld.avg, bulk, Fin.sum_univ_succ]
    linarith
  have hratio : ratio * D ≤ A := by
    norm_num [ratio,D,A,v,uniformWeight,BurrHeld.avg,bulk,Fin.sum_univ_succ]
    linarith
  have hratio₀ : 0 < ratio := by norm_num [ratio]
  have hA : 0 < A := (mul_pos hratio₀ hD).trans_le hratio
  have hL := log_le_log (mul_pos hratio₀ hD) hratio
  rw [log_mul hratio₀.ne' hD.ne'] at hL
  obtain ⟨hW,hT⟩ := bulk_exponential_dual (u := u) v
    (by intro i; fin_cases i <;> norm_num [v,uniformWeight])
    (by intro i; fin_cases i <;> norm_num [v,uniformWeight])
    (by norm_num [v,uniformWeight,BurrHeld.avg,Fin.sum_univ_succ]) (A := A) rfl hA
  have hgap := uniform_gap
  change _ < log ratio + 1 - avg (fun i ↦ v i * log (v i)) at hgap
  change (∀ c > 0, ∀ b, weibullObjective u c b ≤ -log D - 1 - _) ∧
      (∀ k ≥ cap, ∀ c > 0, ∀ b, objective u (k,c,b) ≤ -log D - 1 - _) 
  constructor
  · intro c hc b
    linarith only [hW c hc b,hgap,hL]
  · intro k hk c hc b
    have hK : 64 ≤ k := (show (64 : ℝ) ≤ cap by norm_num [cap]).trans hk
    have herr : 7/(1+k) ≤ (1/1000000 : ℝ) := by
      apply (div_le_iff₀ (by linarith : 0 < 1+k)).mpr
      norm_num [cap] at hk
      linarith
    linarith only [hT k hK c hc b,hgap,hL,herr]

private theorem left_tail {k c b : ℝ} (hk : 64 ≤ k) (hc : 0 < c) :
    objective 0 (k,c,b) ≤ 11/60 := by
  let v : Fin 7 → ℝ := ![1/3,1/3,1/3,1/3,1/3,8/3,8/3]
  have hA : (10/21 : ℝ) = avg (fun i ↦ (v i-1)*bulk 0 i) := by
    norm_num [v, BurrHeld.avg, bulk, Fin.sum_univ_succ]
  obtain ⟨_,hT⟩ := bulk_exponential_dual (u := 0) v
    (by intro i; fin_cases i <;> norm_num [v])
    (by intro i; fin_cases i <;> norm_num [v])
    (by norm_num [v,BurrHeld.avg,Fin.sum_univ_succ]) hA (by norm_num)
  have h₀ : -1 ≤ log (10/21:ℝ) := by
    rw [← log_exp (-1)]
    apply log_le_log (exp_pos _)
    rw [exp_neg]
    have H : (21/10:ℝ) < exp 1 := (by norm_num : (21/10:ℝ) < 2.7182818283).trans exp_one_gt_d9
    exact (inv_le_comm₀ (exp_pos _) (by norm_num)).mpr (by linarith)
  have h₁ : log (8/3:ℝ) ≤ 1 := by
    rw [← log_exp (1:ℝ)]
    exact log_le_log (by norm_num) ((by norm_num : (8/3:ℝ) ≤ 2.7182818283).trans
      exp_one_gt_d9.le)
  have h₂ := log_nonpos (by norm_num : (0:ℝ) ≤ 1/3) (by norm_num : (1/3:ℝ) ≤ 1)
  have herr : 7 / (1+k) ≤ (7/65:ℝ) :=
    div_le_div_of_nonneg_left (by norm_num) (by norm_num) (by linarith)
  have H := hT k hk c hc b
  norm_num [BurrHeld.avg, v, Fin.sum_univ_succ] at H
  linarith only [H,h₀,h₁,h₂,herr]

private theorem left_pareto_large : (1/4 : ℝ) < P (bulk 0) := by
  have H := log_cell (7/2) (7/4) 1 (1252/1000) (1254/1000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  unfold BurrFree.paretoValue
  norm_num [BurrHeld.avg, bulk, Fin.sum_univ_succ]
  rw [show (2/7 : ℝ) = (7/2)⁻¹ by norm_num, log_inv]
  linarith only [H.1]

/-- On the reported replicated deformation there is a least crossing of the
actual regional heights. At that sample both separated finite winners
strictly exceed the optimized Pareto and Weibull faces. -/
theorem replicated_crossing :
    ∃ u ∈ Ioo (0 : ℝ) 1,
      IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
      ∃ p ∈ BurrFree.domain, ∃ q ∈ BurrFree.domain,
        p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
        IsMaxOn (objective u) BurrFree.domain p ∧
        IsMaxOn (objective u) BurrFree.domain q ∧ faceHeight u < objective u p := by
  have hmid : ((2 : ℝ)^20)⁻¹ ≤ separator := by norm_num [separator]
  have hLpos : 0 < cutoff := by norm_num [cutoff,replication]
  have hRpos : 0 < separator := by norm_num [separator]
  obtain ⟨_,hL⟩ := band_profile (d := separator) hLpos (by norm_num [cutoff,separator,replication])
  obtain ⟨_,hR⟩ := band_profile (d := cap) hRpos (by norm_num [separator,cap])
  have hlow (u : ℝ) (hu : u ∈ Icc (0 : ℝ) 1) :
      P (bulk u) - 1/100000000 < leftHeight u := by
    obtain ⟨z,hz,hw⟩ := lower_witness hu
    obtain ⟨p,hp,he,hm⟩ := hL u hu
    exact hw.trans_le ((hm (show z ∈ band cutoff separator from
      ⟨hz.1,hz.2.1,hz.2.2.trans hmid⟩)).trans_eq he)
  apply crossing_of_comparisons
  · have hzero : (0 : ℝ) ∈ Icc 0 1 := by norm_num
    obtain ⟨p,hp,he,_⟩ := hR 0 hzero
    have H : objective 0 p ≤ 11/60 := by
      rcases p with ⟨k,c,b⟩
      by_cases hk : k ≤ 64
      · exact BW1LeftCover.left_compact_upper ⟨hp.2.1,hk⟩ hp.1.2.1
      · exact left_tail (le_of_not_ge hk) hp.1.2.1
    change objective 0 p = rightHeight 0 at he
    linarith only [he,H,hlow 0 hzero,left_pareto_large]
  · have hone : (1 : ℝ) ∈ Icc 0 1 := by norm_num
    obtain ⟨p,hp,he,_⟩ := hL 1 hone
    obtain ⟨q,_,hq,hm⟩ := hR 1 hone
    have H := BW1Bulk.lower_shape_upper (u := 1) (b := p.2.2)
      (by norm_num) hp.1.1 hp.2.2 hp.1.2.1
    have H' := (hm (show (1,4932/1000,-2624/1000) ∈ band separator cap from
      ⟨⟨by norm_num,by norm_num,mem_univ _⟩,by norm_num [separator,cap]⟩)).trans_eq hq
    change objective 1 p = leftHeight 1 at he
    change objective 1 p ≤ _ at H
    change objective 1 (1,4932/1000,-2624/1000) ≤ rightHeight 1 at H'
    linarith only [he,H,H',right_witness]
  · intro u hu
    have H := (uniform_upper hu).1
    have hW : sSup {v | ∃ c > 0, ∃ b, v = weibullObjective u c b} ≤ P (bulk u)-2/1000000 := by
      refine csSup_le (s := {v : ℝ | ∃ c > 0, ∃ b, v = weibullObjective u c b}) ?_ ?_
      · exact ⟨weibullObjective u 1 0,1,one_pos,0,rfl⟩
      · rintro v ⟨c,hc,b,rfl⟩
        exact H c hc b
    have hP := pareto_face_below_bulk hu
    apply max_lt <;> linarith only [hP,hW,hlow u hu]
  · intro u hu p hp h
    rcases p with ⟨k,c,b⟩
    linarith only [BW1Bulk.separator_upper (b := b) hu.1 h hp.2.1,hlow u hu]
  · intro u hu p hp h
    rcases p with ⟨k,c,b⟩
    linarith only [(uniform_upper hu).2 k h c hp.2.1 b,hlow u hu]

end

end UnivariateML.BW1Faces

end
