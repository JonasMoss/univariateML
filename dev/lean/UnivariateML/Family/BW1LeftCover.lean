module

public import UnivariateML.Family.BW1Burr
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.longLine false
set_option linter.style.whitespace false

@[expose] public section

open Real Set
open UnivariateML.BW1Burr (bulk objective)

namespace UnivariateML.BW1LeftCover

noncomputable section

local notation "logSum" => BW1Bounds.logSum
local notation "logError" => BW1Bounds.logError

local macro "bw_num" : tactic => `(tactic| norm_num [mem_Icc, BW1Bounds.logSum, BW1Bounds.logError])

private theorem log_cell (x y : ℝ) (e : ℤ) (l h : ℝ)
    (hy : y ∈ Icc (1 : ℝ) 2) (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) - |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) + |(e : ℝ)| / 20000000000 +
      logSum y + logError y ≤ h) : log x ∈ Icc l h :=
  BW1Bounds.log_enclosure hy he hl hh

private def endpoint (j : Fin 10) : ℝ := (2 : ℝ)^j.val / 8
private def low (j : Fin 10) : ℝ :=
  ![42223/50000,36001/50000,26683/50000,3971/12500,16421/100000,
    4127/50000,4131/100000,2067/100000,517/50000,259/50000] j
private def high (j : Fin 10) : ℝ := (7/(1+endpoint j) - 5*low j)/2
private def decay (j : Fin 10) : ℝ := 2*((1+endpoint j)*high j-1)/7
private def weights (j : Fin 10) (i : Fin 7) : ℝ := if i.val < 5 then low j else high j

set_option maxHeartbeats 2000000 in
-- Each endpoint checks five rational logarithm enclosures.
private theorem endpoints (j : Fin 10) :
    log (endpoint j/decay j) - 1 - (1+endpoint j) *
      ((5*binEntropy (low j)+2*binEntropy (high j))/7) + 1/100000000 ≤ 1/10 := by
  simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog, decay]
  fin_cases j
  · -- k = 1/8
    have hA := log_cell (70000/19993) (35000/19993) (1) (313/250) (251/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (42223/50000) (42223/25000) (-1) (-171/1000) (-21/125) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (7777/50000) (7777/6250) (-3) (-931/500) (-1859/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (179993/180000) (179993/90000) (-1) (-1/500) (1/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (7/180000) (7168/5625) (-15) (-2539/250) (-10153/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 1/4
    have hA := log_cell (14000/3999) (7000/3999) (1) (313/250) (251/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (36001/50000) (36001/25000) (-1) (-33/100) (-327/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (13999/50000) (13999/12500) (-2) (-51/40) (-159/125) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (19999/20000) (19999/10000) (-1) (-1/500) (1/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (1/20000) (1024/625) (-15) (-1981/200) (-4951/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 1/2
    have hA := log_cell (70000/19951) (35000/19951) (1) (627/500) (1257/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (26683/50000) (26683/25000) (-1) (-629/1000) (-313/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (23317/50000) (23317/12500) (-2) (-191/250) (-761/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (59951/60000) (59951/30000) (-1) (-1/500) (1/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (49/60000) (3136/1875) (-11) (-889/125) (-7109/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 1
    have hA := log_cell (8750/2279) (4375/2279) (1) (168/125) (1347/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (3971/12500) (3971/3125) (-2) (-287/250) (-229/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (8529/12500) (8529/6250) (-1) (-48/125) (-381/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (4779/5000) (4779/2500) (-1) (-47/1000) (-11/250) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (221/5000) (884/625) (-5) (-3121/1000) (-1559/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 2
    have hA := log_cell (280000/50737) (70000/50737) (2) (1707/1000) (171/100) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (16421/100000) (16421/12500) (-3) (-226/125) (-361/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (83579/100000) (83579/50000) (-1) (-181/1000) (-89/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (90737/120000) (90737/60000) (-1) (-281/1000) (-139/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (29263/120000) (29263/15000) (-3) (-1413/1000) (-141/100) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 4
    have hA := log_cell (8000/839) (1000/839) (3) (2253/1000) (282/125) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (4127/50000) (4127/3125) (-4) (-312/125) (-2493/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (45873/50000) (45873/25000) (-1) (-11/125) (-17/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (9873/20000) (9873/5000) (-2) (-707/1000) (-88/125) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (10127/20000) (10127/10000) (-1) (-341/500) (-679/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 8
    have hA := log_cell (1120000/62821) (70000/62821) (4) (2879/1000) (1441/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (4131/100000) (4131/3125) (-5) (-797/250) (-637/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (95869/100000) (95869/50000) (-1) (-11/250) (-41/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (102821/360000) (102821/90000) (-2) (-251/200) (-313/250) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (257179/360000) (257179/180000) (-1) (-169/500) (-67/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 16
    have hA := log_cell (2240000/64861) (70000/64861) (5) (177/50) (3543/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (2067/100000) (4134/3125) (-6) (-3881/1000) (-1939/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (97933/100000) (97933/50000) (-1) (-11/500) (-19/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (104861/680000) (104861/85000) (-3) (-1871/1000) (-467/250) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (575139/680000) (575139/340000) (-1) (-169/1000) (-83/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 32
    have hA := log_cell (2240000/32939) (35000/32939) (6) (2109/500) (4221/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (517/50000) (4136/3125) (-7) (-4573/1000) (-457/100) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (49483/50000) (49483/25000) (-1) (-3/250) (-9/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (52939/660000) (52939/41250) (-4) (-101/40) (-1261/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (607061/660000) (607061/330000) (-1) (-17/200) (-41/500) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]
  · -- k = 64
    have hA := log_cell (896000/6633) (7000/6633) (7) (613/125) (4907/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₀ := log_cell (259/50000) (4144/3125) (-8) (-658/125) (-5261/1000) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₁ := log_cell (49741/50000) (49741/25000) (-1) (-7/1000) (-1/250) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₂ := log_cell (10633/260000) (10633/8125) (-5) (-1599/500) (-639/200) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    have h₃ := log_cell (249367/260000) (249367/130000) (-1) (-43/1000) (-1/25) (by bw_num) (by bw_num) (by bw_num) (by bw_num)
    norm_num [endpoint, low, high] at hA h₀ h₁ h₂ h₃ ⊢
    linarith only [hA.2, h₀.2, h₁.2, h₂.2, h₃.2]

set_option maxHeartbeats 1000000 in
-- Unfold the ten rational endpoint weights on the seven-entry sample.
private theorem endpoint_upper (j : Fin 10) {c b : ℝ} (hc : 0 < c) :
    objective 0 (endpoint j,c,b) ≤ 1/10 := by
  have hk : 0 < endpoint j := by unfold endpoint; positivity
  have hK : endpoint j ≤ 64 := by fin_cases j <;> norm_num [endpoint]
  have hw (i : Fin 7) : weights j i ∈ Icc (0 : ℝ) 1 := by
    fin_cases j <;> fin_cases i <;> norm_num [weights, low, high, endpoint, mem_Icc]
  have hmean : BurrHeld.avg (weights j) = 1/(1+endpoint j) := by
    norm_num [BurrHeld.avg, weights, Fin.sum_univ_succ, high]
    ring
  have hR : decay j =
      BurrHeld.avg (fun i ↦ ((1+endpoint j)*weights j i-1)*bulk 0 i) := by
    norm_num [BurrHeld.avg, weights, bulk, decay, Fin.sum_univ_succ]
    ring
  have hR₀ : 0 < decay j := by fin_cases j <;> norm_num [decay, high, low, endpoint]
  have hE : BurrHeld.avg (fun i ↦ binEntropy (weights j i)) =
      (5*binEntropy (low j)+2*binEntropy (high j))/7 := by
    norm_num [BurrHeld.avg, weights, Fin.sum_univ_succ]
    ring
  have H := BW1Burr.bulk_dual_uniform hk hK hc (weights j) hw hmean hR hR₀ (b := b)
  rw [hE] at H
  exact H.trans (endpoints j)

private theorem log_three_halves : log (3/2 : ℝ) ≤ 5/12 := by
  have H := log_cell (3/2) (3/2) 0 (405/1000) (406/1000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  linarith [H.2]

private theorem covers {k : ℝ} (hk : k ∈ Icc (1/8 : ℝ) 64) :
    ∃ j : Fin 9, k ∈ Icc (endpoint j.castSucc) (endpoint j.succ) := by
  have hlow := hk.1
  have hhigh := hk.2
  by_cases h₁ : k ≤ 1/4
  · exact ⟨0, by norm_num [endpoint]; exact ⟨hlow, h₁⟩⟩
  by_cases h₂ : k ≤ 1/2
  · exact ⟨1, by norm_num [endpoint]; exact ⟨le_of_not_ge h₁, h₂⟩⟩
  by_cases h₃ : k ≤ 1
  · exact ⟨2, by norm_num [endpoint]; exact ⟨le_of_not_ge h₂, h₃⟩⟩
  by_cases h₄ : k ≤ 2
  · exact ⟨3, by norm_num [endpoint]; exact ⟨le_of_not_ge h₃, h₄⟩⟩
  by_cases h₅ : k ≤ 4
  · exact ⟨4, by norm_num [endpoint]; exact ⟨le_of_not_ge h₄, h₅⟩⟩
  by_cases h₆ : k ≤ 8
  · exact ⟨5, by norm_num [endpoint]; exact ⟨le_of_not_ge h₅, h₆⟩⟩
  by_cases h₇ : k ≤ 16
  · exact ⟨6, by norm_num [endpoint]; exact ⟨le_of_not_ge h₆, h₇⟩⟩
  by_cases h₈ : k ≤ 32
  · exact ⟨7, by norm_num [endpoint]; exact ⟨le_of_not_ge h₇, h₈⟩⟩
  exact ⟨8, by norm_num [endpoint]; exact ⟨le_of_not_ge h₈,hhigh⟩⟩

/-- The nine rational dual cells cover the whole interval from (1/8)
to 64 at the left endpoint, for all powers and intercepts. -/
theorem left_compact_upper {k c b : ℝ} (hk : k ∈ Icc (1/8 : ℝ) 64) (hc : 0 < c) :
    objective 0 (k,c,b) ≤ 11/60 := by
  obtain ⟨j,hj⟩ := covers hk
  have he : endpoint j.succ = 2*endpoint j.castSucc := by
    simp [endpoint, pow_succ]
    ring
  have hu := endpoint_upper j.succ (b := b) hc
  rw [he] at hj hu
  have H := BW1Burr.dyadic_chord (l := endpoint j.castSucc) (by unfold endpoint; positivity)
    hj (endpoint_upper j.castSucc hc) hu log_three_halves
  linarith

end

end UnivariateML.BW1LeftCover

end
