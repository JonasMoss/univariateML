module

public import UnivariateML.Family.BW1HeldRect

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false
set_option linter.style.longLine false
set_option linter.flexible false

/-! The compact exclusion uses two deformation slabs and rational
rectangles in the log-rate coordinate. Each rectangle stores entropy
weights and checks the four strict corner comparisons. -/

@[expose] public section

open Real Set
open UnivariateML.BW1HeldPower UnivariateML.BW1HeldRect

namespace UnivariateML.BW1HeldCover

private theorem log_cell (x y : ℝ) (e : ℤ) (l h : ℝ)
    (hy : y ∈ Icc (1 : ℝ) 2) (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) -
      |(e : ℝ)| / 20000000000 + BW1Bounds.logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) + |(e : ℝ)| / 20000000000 +
      BW1Bounds.logSum y + BW1Bounds.logError y ≤ h) :
    log x ∈ Icc l h := BW1Bounds.log_enclosure hy he hl hh

local macro "bw_num" : tactic =>
  `(tactic| norm_num [mem_Icc, BW1Bounds.logSum, BW1Bounds.logError])
local macro "exp_num" : tactic => `(tactic| norm_num [Finset.sum_range_succ])

local macro "bw_check " n:ident " [" x:term "," y:term "," e:term "," l:term "," h:term "]" : tactic =>
  `(tactic| have $n := log_cell $x $y $e $l $h (by bw_num) (by bw_num) (by bw_num) (by bw_num))
set_option maxHeartbeats 2000000 in
-- One rational chord at a fixed trial rate on this deformation slab.
private theorem trial00 : ∀ r ∈ Icc (599/100) (1201/200),
    mix ((r-(599/100))/((1201/200)-(599/100))) (-651760464959/100000000000) (-652261690739/100000000000) ≤
      (-453/100)-log (G r (-453/100))-G r (-453/100) := by
  apply trial_line (g₀ := (619841782901/400000000000)) (g₁ := (621060797213/400000000000)) (g := (620451290057/400000000000)) (by norm_num) (by norm_num)
  · have he0 : exp (-453/100) ≤ (134758451/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(12634758451/12500000000), (12634758451/12500000000), 0, (1072297889/100000000000), (107229789/10000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-453/100) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(134758451/12500000000) = (12634758451/12500000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (57/100) ≤ (22103338143/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(34603338143/12500000000), (34603338143/25000000000), 1, (25455537779/25000000000), (101822151127/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (57/100) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(22103338143/12500000000) = (34603338143/12500000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (73/50) ≤ (86119190567/20000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(106119190567/20000000000), (106119190567/80000000000), 2, (41720765701/25000000000), (6675322513/4000000000)]
    have d2 := log_le_log (show 0 < 1+exp (73/50) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(86119190567/20000000000) = (106119190567/20000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (347/100) ≤ (803418561119/25000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(828418561119/25000000000), (828418561119/800000000000), 5, (10939508469/3125000000), (350064271059/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (347/100) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(803418561119/25000000000) = (828418561119/25000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · have he0 : exp (-453/100) ≤ (134758451/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(12634758451/12500000000), (12634758451/12500000000), 0, (1072297889/100000000000), (107229789/10000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-453/100) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(134758451/12500000000) = (12634758451/12500000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (57/100) ≤ (22103338143/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(34603338143/12500000000), (34603338143/25000000000), 1, (25455537779/25000000000), (101822151127/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (57/100) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(22103338143/12500000000) = (34603338143/12500000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (59/40) ≤ (437103577293/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(537103577293/100000000000), (537103577293/400000000000), 2, (42025519279/25000000000), (168102077137/100000000000)]
    have d2 := log_le_log (show 0 < 1+exp (59/40) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(437103577293/100000000000) = (537103577293/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (347/100) ≤ (803418561119/25000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(828418561119/25000000000), (828418561119/800000000000), 5, (10939508469/3125000000), (350064271059/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (347/100) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(803418561119/25000000000) = (828418561119/25000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · bw_check lg [(620451290057/400000000000), (620451290057/400000000000), 0, (43898255333/100000000000), (21949127667/50000000000)]
    linarith only [lg.2]
  · bw_check lg [(620451290057/400000000000), (620451290057/400000000000), 0, (43898255333/100000000000), (21949127667/50000000000)]
    linarith only [lg.2]

set_option maxHeartbeats 2000000 in
-- One rational chord at a fixed trial rate on this deformation slab.
private theorem trial01 : ∀ r ∈ Icc (599/100) (1201/200),
    mix ((r-(599/100))/((1201/200)-(599/100))) (-651802656331/100000000000) (-326135602931/50000000000) ≤
      (-271/200)-log (G r (-271/200))-G r (-271/200) := by
  apply trial_line (g₀ := (1528880086309/400000000000)) (g₁ := (382591443421/100000000000)) (g := (3059245859993/800000000000)) (by norm_num) (by norm_num)
  · have he0 : exp (-271/200) ≤ (12897364723/50000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(62897364723/50000000000), (62897364723/50000000000), 0, (2294812611/10000000000), (22948126111/100000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-271/200) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(12897364723/50000000000) = (62897364723/50000000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (749/200) ≤ (846180144377/20000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(866180144377/20000000000), (866180144377/640000000000), 5, (188418031599/50000000000), (376836063249/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (749/200) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(846180144377/20000000000) = (866180144377/20000000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (927/200) ≤ (10302791799529/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(10402791799529/100000000000), (10402791799529/6400000000000), 6, (464465930501/100000000000), (232232965281/50000000000)]
    have d2 := log_le_log (show 0 < 1+exp (927/200) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(10302791799529/100000000000) = (10402791799529/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (1329/200) ≤ (76893004764129/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(76993004764129/100000000000), (76993004764129/51200000000000), 9, (83078745787/12500000000), (664629966387/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (1329/200) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(76893004764129/100000000000) = (76993004764129/100000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · have he0 : exp (-271/200) ≤ (12897364723/50000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(62897364723/50000000000), (62897364723/50000000000), 0, (2294812611/10000000000), (22948126111/100000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-271/200) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(12897364723/50000000000) = (62897364723/50000000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (749/200) ≤ (846180144377/20000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(866180144377/20000000000), (866180144377/640000000000), 5, (188418031599/50000000000), (376836063249/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (749/200) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(846180144377/20000000000) = (866180144377/20000000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (93/20) ≤ (10458498557717/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(10558498557717/100000000000), (10558498557717/6400000000000), 6, (116487904469/25000000000), (465951617937/100000000000)]
    have d2 := log_le_log (show 0 < 1+exp (93/20) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(10458498557717/100000000000) = (10558498557717/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (1329/200) ≤ (76893004764129/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(76993004764129/100000000000), (76993004764129/51200000000000), 9, (83078745787/12500000000), (664629966387/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (1329/200) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(76893004764129/100000000000) = (76993004764129/100000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · bw_check lg [(3059245859993/800000000000), (3059245859993/1600000000000), 1, (67065599293/50000000000), (134131198597/100000000000)]
    linarith only [lg.2]
  · bw_check lg [(3059245859993/800000000000), (3059245859993/1600000000000), 1, (67065599293/50000000000), (134131198597/100000000000)]
    linarith only [lg.2]

set_option maxHeartbeats 2000000 in
-- One rational chord at a fixed trial rate on this deformation slab.
private theorem trial10 : ∀ r ∈ Icc (1201/200) (301/50),
    mix ((r-(1201/200))/((301/50)-(1201/200))) (-326130845441/50000000000) (-652763931557/100000000000) ≤
      (-453/100)-log (G r (-453/100))-G r (-453/100) := by
  apply trial_line (g₀ := (621060797213/400000000000)) (g₁ := (311141610359/200000000000)) (g := (1243344017931/800000000000)) (by norm_num) (by norm_num)
  · have he0 : exp (-453/100) ≤ (134758451/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(12634758451/12500000000), (12634758451/12500000000), 0, (1072297889/100000000000), (107229789/10000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-453/100) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(134758451/12500000000) = (12634758451/12500000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (57/100) ≤ (22103338143/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(34603338143/12500000000), (34603338143/25000000000), 1, (25455537779/25000000000), (101822151127/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (57/100) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(22103338143/12500000000) = (34603338143/12500000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (59/40) ≤ (437103577293/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(537103577293/100000000000), (537103577293/400000000000), 2, (42025519279/25000000000), (168102077137/100000000000)]
    have d2 := log_le_log (show 0 < 1+exp (59/40) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(437103577293/100000000000) = (537103577293/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (347/100) ≤ (803418561119/25000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(828418561119/25000000000), (828418561119/800000000000), 5, (10939508469/3125000000), (350064271059/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (347/100) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(803418561119/25000000000) = (828418561119/25000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · have he0 : exp (-453/100) ≤ (134758451/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(12634758451/12500000000), (12634758451/12500000000), 0, (1072297889/100000000000), (107229789/10000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-453/100) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(134758451/12500000000) = (12634758451/12500000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (57/100) ≤ (22103338143/12500000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(34603338143/12500000000), (34603338143/25000000000), 1, (25455537779/25000000000), (101822151127/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (57/100) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(22103338143/12500000000) = (34603338143/12500000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (149/100) ≤ (443709551901/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(543709551901/100000000000), (543709551901/400000000000), 2, (169324500621/100000000000), (84662250321/50000000000)]
    have d2 := log_le_log (show 0 < 1+exp (149/100) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(443709551901/100000000000) = (543709551901/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (347/100) ≤ (803418561119/25000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(828418561119/25000000000), (828418561119/800000000000), 5, (10939508469/3125000000), (350064271059/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (347/100) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(803418561119/25000000000) = (828418561119/25000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · bw_check lg [(1243344017931/800000000000), (1243344017931/800000000000), 0, (44094808977/100000000000), (22047404489/50000000000)]
    linarith only [lg.2]
  · bw_check lg [(1243344017931/800000000000), (1243344017931/800000000000), 0, (44094808977/100000000000), (22047404489/50000000000)]
    linarith only [lg.2]

set_option maxHeartbeats 2000000 in
-- One rational chord at a fixed trial rate on this deformation slab.
private theorem trial11 : ∀ r ∈ Icc (1201/200) (301/50),
    mix ((r-(1201/200))/((301/50)-(1201/200))) (-13045424117/2000000000) (-326369863843/50000000000) ≤
      (-271/200)-log (G r (-271/200))-G r (-271/200) := by
  apply trial_line (g₀ := (382591443421/100000000000)) (g₁ := (1531851672143/400000000000)) (g := (3062217445827/800000000000)) (by norm_num) (by norm_num)
  · have he0 : exp (-271/200) ≤ (12897364723/50000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(62897364723/50000000000), (62897364723/50000000000), 0, (2294812611/10000000000), (22948126111/100000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-271/200) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(12897364723/50000000000) = (62897364723/50000000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (749/200) ≤ (846180144377/20000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(866180144377/20000000000), (866180144377/640000000000), 5, (188418031599/50000000000), (376836063249/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (749/200) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(846180144377/20000000000) = (866180144377/20000000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (93/20) ≤ (10458498557717/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(10558498557717/100000000000), (10558498557717/6400000000000), 6, (116487904469/25000000000), (465951617937/100000000000)]
    have d2 := log_le_log (show 0 < 1+exp (93/20) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(10458498557717/100000000000) = (10558498557717/100000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (1329/200) ≤ (76893004764129/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(76993004764129/100000000000), (76993004764129/51200000000000), 9, (83078745787/12500000000), (664629966387/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (1329/200) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(76893004764129/100000000000) = (76993004764129/100000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · have he0 : exp (-271/200) ≤ (12897364723/50000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc0 [(62897364723/50000000000), (62897364723/50000000000), 0, (2294812611/10000000000), (22948126111/100000000000)]
    have d0 := log_le_log (show 0 < 1+exp (-271/200) by positivity) (add_le_add_right he0 1)
    rw [show (1 : ℝ)+(12897364723/50000000000) = (62897364723/50000000000) by norm_num] at d0
    have hs0 := d0.trans lc0.2
    have he1 : exp (749/200) ≤ (846180144377/20000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc1 [(866180144377/20000000000), (866180144377/640000000000), 5, (188418031599/50000000000), (376836063249/100000000000)]
    have d1 := log_le_log (show 0 < 1+exp (749/200) by positivity) (add_le_add_right he1 1)
    rw [show (1 : ℝ)+(846180144377/20000000000) = (866180144377/20000000000) by norm_num] at d1
    have hs1 := d1.trans lc1.2
    have he2 : exp (933/200) ≤ (2654139630551/25000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc2 [(2679139630551/25000000000), (2679139630551/1600000000000), 6, (93487503267/20000000000), (116859379099/25000000000)]
    have d2 := log_le_log (show 0 < 1+exp (933/200) by positivity) (add_le_add_right he2 1)
    rw [show (1 : ℝ)+(2654139630551/25000000000) = (2679139630551/25000000000) by norm_num] at d2
    have hs2 := d2.trans lc2.2
    have he3 : exp (1329/200) ≤ (76893004764129/100000000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
    bw_check lc3 [(76993004764129/100000000000), (76993004764129/51200000000000), 9, (83078745787/12500000000), (664629966387/100000000000)]
    have d3 := log_le_log (show 0 < 1+exp (1329/200) by positivity) (add_le_add_right he3 1)
    rw [show (1 : ℝ)+(76893004764129/100000000000) = (76993004764129/100000000000) by norm_num] at d3
    have hs3 := d3.trans lc3.2
    norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at hs0 hs1 hs2 hs3 ⊢
    linarith only [hs0,hs1,hs2,hs3]
  · bw_check lg [(3062217445827/800000000000), (3062217445827/1600000000000), 1, (33557071507/25000000000), (134228286039/100000000000)]
    linarith only [lg.2]
  · bw_check lg [(3062217445827/800000000000), (3062217445827/1600000000000), 1, (33557071507/25000000000), (134228286039/100000000000)]
    linarith only [lg.2]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_0 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-16) (-3057/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(160897/1000000000000),(13194987/500000000000),(64744309/1000000000000),(9587959/20000000000)]
  bw_check w0 [(160897/1000000000000), (329517056/244140625), (-23), (-1564250142917/100000000000), (-782125071343/50000000000)]
  bw_check v0 [(999999839103/1000000000000), (999999839103/500000000000), (-1), (-8047/50000000000), (-16081/100000000000)]
  bw_check w1 [(13194987/500000000000), (422239584/244140625), (-16), (-263563159833/25000000000), (-1054252639171/100000000000)]
  bw_check v1 [(499986805013/500000000000), (499986805013/250000000000), (-1), (-2639037/100000000000), (-2639023/100000000000)]
  bw_check w2 [(64744309/1000000000000), (258977236/244140625), (-14), (-964506475371/100000000000), (-96450647523/10000000000)]
  bw_check v2 [(999935255691/1000000000000), (999935255691/500000000000), (-1), (-1294929/20000000000), (-809329/12500000000)]
  bw_check w3 [(9587959/20000000000), (19175918/9765625), (-12), (-23884310977/3125000000), (-764297951141/100000000000)]
  bw_check v3 [(19990412041/20000000000), (19990412041/10000000000), (-1), (-23975647/50000000000), (-47951281/100000000000)]
  have hA : (71351271/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-6257/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (57069313/400000000000)) (v := (64744309/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(146520716683/1600000000000000), (146520716683/97656250000), (-14), (-929834735851/100000000000), (-92983473571/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(309738951863/1600000000000000), (309738951863/195312500000), (-13), (-427489216789/50000000000), (-854978433447/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(146909182537/1600000000000000), (146909182537/97656250000), (-14), (-929569959779/100000000000), (-464784979819/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(310127417717/1600000000000000), (310127417717/195312500000), (-13), (-854853094981/100000000000), (-17097061897/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_1 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-3057/200) (-1457/100), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(41113/125000000000),(53944547/1000000000000),(33085127/250000000000),(979488591/1000000000000)]
  bw_check w0 [(41113/125000000000), (336797696/244140625), (-22), (-186593749037/12500000000), (-59709999683/4000000000)]
  bw_check v0 [(124999958887/125000000000), (124999958887/62500000000), (-1), (-6579/20000000000), (-16441/50000000000)]
  bw_check w1 [(53944547/1000000000000), (431556376/244140625), (-15), (-61422212169/6250000000), (-982755394553/100000000000)]
  bw_check v1 [(999946055453/1000000000000), (999946055453/500000000000), (-1), (-1078921/20000000000), (-5394591/100000000000)]
  bw_check w2 [(33085127/250000000000), (264681016/244140625), (-13), (-223253308783/25000000000), (-893013235001/100000000000)]
  bw_check v2 [(249966914873/250000000000), (249966914873/125000000000), (-1), (-13234931/100000000000), (-6617459/50000000000)]
  bw_check w3 [(979488591/1000000000000), (979488591/976562500), (-10), (-692847996883/100000000000), (-346423998391/50000000000)]
  bw_check v3 [(999020511409/1000000000000), (999020511409/500000000000), (-1), (-19599373/20000000000), (-24499213/25000000000)]
  have hA : (291648107/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5971/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (23322051/80000000000)) (v := (33085127/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(149743642513/800000000000000), (149743642513/97656250000), (-13), (-214586055627/25000000000), (-858344222377/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(316496307163/800000000000000), (316496307163/195312500000), (-12), (-156701108667/20000000000), (-391752771607/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(150140664037/800000000000000), (150140664037/97656250000), (-13), (-429039719613/50000000000), (-171615887819/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(316893328687/800000000000000), (316893328687/195312500000), (-12), (-156676035849/20000000000), (-195845044781/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_2 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1457/100) (-2771/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(672341/1000000000000),(110266513/1000000000000),(135245663/500000000000),(1000105889/500000000000)]
  bw_check w0 [(672341/1000000000000), (344238592/244140625), (-21), (-28425000371/2000000000), (-1421250018339/100000000000)]
  bw_check v0 [(999999327659/1000000000000), (999999327659/500000000000), (-1), (-67239/100000000000), (-2689/4000000000)]
  bw_check w1 [(110266513/1000000000000), (441066052/244140625), (-14), (-227815256941/25000000000), (-911261027623/100000000000)]
  bw_check v1 [(999889733487/1000000000000), (999889733487/500000000000), (-1), (-172301/1562500000), (-11027251/100000000000)]
  bw_check w2 [(135245663/500000000000), (270491326/244140625), (-12), (-410763526361/50000000000), (-821527052601/100000000000)]
  bw_check v2 [(499864754337/500000000000), (499864754337/250000000000), (-1), (-6763199/25000000000), (-27052783/100000000000)]
  bw_check w3 [(1000105889/500000000000), (1000105889/976562500), (-9), (-621450221539/100000000000), (-77681277681/12500000000)]
  bw_check v3 [(498999894111/500000000000), (498999894111/250000000000), (-1), (-50055373/25000000000), (-200221479/100000000000)]
  have hA : (148980461/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-1137/80)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1190820979/2000000000000)) (v := (135245663/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(153022169107/400000000000000), (153022169107/97656250000), (-12), (-196715925489/25000000000), (-157372740367/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(20206848069/25000000000000), (20206848069/12207031250), (-11), (-356030477201/50000000000), (-712060954291/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9589244131/25000000000000), (9589244131/6103515625), (-12), (-7865989037/1000000000), (-786598903579/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(323715306093/400000000000000), (323715306093/195312500000), (-11), (-711935538191/100000000000), (-4449597113/625000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_3 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-2771/200) (-657/50), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(1374389/1000000000000),(56344847/250000000000),(552778637/1000000000000),(204014211/50000000000)]
  bw_check w0 [(1374389/1000000000000), (351843584/244140625), (-20), (-269950025801/20000000000), (-337437532201/25000000000)]
  bw_check v0 [(999998625611/1000000000000), (999998625611/500000000000), (-1), (-34361/25000000000), (-13743/10000000000)]
  bw_check w1 [(56344847/250000000000), (450758776/244140625), (-13), (-419886270369/50000000000), (-839772540607/100000000000)]
  bw_check v1 [(249943655153/250000000000), (249943655153/125000000000), (-1), (-5635121/25000000000), (-2254047/10000000000)]
  bw_check w2 [(552778637/1000000000000), (552778637/488281250), (-11), (-375027646589/50000000000), (-750055293067/100000000000)]
  bw_check v2 [(999447221363/1000000000000), (999447221363/500000000000), (-1), (-1727911/3125000000), (-55293139/100000000000)]
  bw_check w3 [(204014211/50000000000), (204014211/195312500), (-8), (-110031772631/20000000000), (-275079431537/50000000000)]
  bw_check v3 [(49795985789/50000000000), (49795985789/25000000000), (-1), (-204431567/50000000000), (-408863121/100000000000)]
  have hA : (1217085399/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5399/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2429908317/2000000000000)) (v := (552778637/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(1250724523827/1600000000000000), (1250724523827/781250000000), (-11), (-715403590621/100000000000), (-71540359051/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(2640632081151/1600000000000000), (2640632081151/1562500000000), (-10), (-128134811909/20000000000), (-160168514861/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(1254041195649/1600000000000000), (1254041195649/781250000000), (-11), (-715138761561/100000000000), (-14302775229/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2643948752973/1600000000000000), (2643948752973/1562500000000), (-10), (-320274268461/50000000000), (-640548536821/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_4 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-657/50) (-497/40), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(2809503/1000000000000),(92121829/200000000000),(1129330873/1000000000000),(519092283/62500000000)]
  bw_check w0 [(2809503/1000000000000), (359616384/244140625), (-19), (-9986330437/781250000), (-255650059149/20000000000)]
  bw_check v0 [(999997190497/1000000000000), (999997190497/500000000000), (-1), (-56191/20000000000), (-140471/50000000000)]
  bw_check w1 [(92121829/200000000000), (92121829/48828125), (-12), (-96037008959/12500000000), (-768296071551/100000000000)]
  bw_check v1 [(199907878171/200000000000), (199907878171/100000000000), (-1), (-4607153/10000000000), (-46071517/100000000000)]
  bw_check w2 [(1129330873/1000000000000), (1129330873/976562500), (-10), (-84826624623/12500000000), (-678612996883/100000000000)]
  bw_check v2 [(998870669127/1000000000000), (998870669127/500000000000), (-1), (-112996909/100000000000), (-3531153/3125000000)]
  bw_check w3 [(519092283/62500000000), (519092283/488281250), (-7), (-23954200797/5000000000), (-479084015869/100000000000)]
  bw_check v3 [(61980907717/62500000000), (61980907717/31250000000), (-1), (-834015921/100000000000), (-834015909/100000000000)]
  have hA : (2483413159/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5113/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (9898226049/4000000000000)) (v := (1129330873/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(1277313368387/800000000000000), (1277313368387/781250000000), (-10), (-643985278693/100000000000), (-5031134989/781250000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(1346379846697/400000000000000), (1346379846697/781250000000), (-9), (-284702257599/50000000000), (-569404515107/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(640350680503/400000000000000), (640350680503/390625000000), (-10), (-40232524137/6250000000), (-643720386091/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2696147686013/800000000000000), (2696147686013/1562500000000), (-9), (-569278775681/100000000000), (-56927877559/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_5 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-497/40) (-1171/100), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(5743133/1000000000000),(941118439/1000000000000),(1152922003/500000000000),(4207992447/250000000000)]
  bw_check w0 [(5743133/1000000000000), (367560512/244140625), (-18), (-241350113569/20000000000), (-75421910479/6250000000)]
  bw_check v0 [(999994256867/1000000000000), (999994256867/500000000000), (-1), (-7179/1250000000), (-287153/50000000000)]
  bw_check w1 [(941118439/1000000000000), (941118439/488281250), (-11), (-696844156171/100000000000), (-696844156059/100000000000)]
  bw_check v1 [(999058881561/1000000000000), (999058881561/500000000000), (-1), (-47078081/50000000000), (-23539037/25000000000)]
  bw_check w2 [(1152922003/500000000000), (1152922003/976562500), (-9), (-15180771267/2500000000), (-607230850589/100000000000)]
  bw_check v2 [(498847077997/500000000000), (498847077997/250000000000), (-1), (-11542533/5000000000), (-230850647/100000000000)]
  bw_check w3 [(4207992447/250000000000), (4207992447/3906250000), (-6), (-408447523759/100000000000), (-204223761849/50000000000)]
  bw_check v3 [(245792007553/250000000000), (245792007553/125000000000), (-1), (-212190467/12500000000), (-424380931/25000000000)]
  have hA : (252888103/50000000000) ≤ Lomax.avg (fun i ↦ p i*((-4827/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (10042337683/2000000000000)) (v := (1152922003/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(1303348296661/400000000000000), (1303348296661/781250000000), (-9), (-28632639907/5000000000), (-572652798049/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(273940258533/40000000000000), (273940258533/156250000000), (-8), (-62296558567/12500000000), (-99674493691/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(130680706267/40000000000000), (130680706267/78125000000), (-9), (-572387774219/100000000000), (-35774235883/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2742861351339/400000000000000), (2742861351339/1562500000000), (-8), (-498246288311/100000000000), (-49824628823/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_6 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1171/100) (-2199/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(2347993/200000000000),(1921933089/1000000000000),(4702253843/1000000000000),(33813393781/1000000000000)]
  bw_check w0 [(2347993/200000000000), (75135776/48828125), (-17), (-141906396569/12500000000), (-1135251172381/100000000000)]
  bw_check v0 [(199997652007/200000000000), (199997652007/100000000000), (-1), (-146751/12500000000), (-234799/20000000000)]
  bw_check w1 [(1921933089/1000000000000), (1921933089/976562500), (-10), (-312721189133/50000000000), (-156360594541/25000000000)]
  bw_check v1 [(998078066911/1000000000000), (998078066911/500000000000), (-1), (-96189121/50000000000), (-192378229/100000000000)]
  bw_check w2 [(4702253843/1000000000000), (4702253843/3906250000), (-8), (-535971334447/100000000000), (-267985667183/50000000000)]
  bw_check v2 [(995297746157/1000000000000), (995297746157/500000000000), (-1), (-235667213/50000000000), (-471334413/100000000000)]
  bw_check w3 [(33813393781/1000000000000), (33813393781/31250000000), (-5), (-84672457237/25000000000), (-338689828897/100000000000)]
  bw_check v3 [(966186606219/1000000000000), (966186606219/500000000000), (-1), (-3439828933/100000000000), (-3439828921/100000000000)]
  have hA : (2565447223/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-4541/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (20224660339/2000000000000)) (v := (4702253843/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(10620502608717/1600000000000000), (10620502608717/6250000000000), (-8), (-125374314181/25000000000), (-501497256643/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(177512066581/12800000000000), (177512066581/100000000000), (-7), (-85563237257/20000000000), (-213908093107/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(425948645271/64000000000000), (425948645271/250000000000), (-8), (-501231957467/100000000000), (-250615978693/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(22217221845683/1600000000000000), (22217221845683/12500000000000), (-7), (-427689116157/100000000000), (-213844558043/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_7 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-2199/200) (-257/25), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11999193/500000000000),(245057581/62500000000),(597832417/62500000000),(66763632593/1000000000000)]
  bw_check w0 [(11999193/500000000000), (383974176/244140625), (-16), (-265938099513/25000000000), (-1063752397891/100000000000)]
  bw_check v0 [(499988000807/500000000000), (499988000807/250000000000), (-1), (-18749/781250000), (-2399859/100000000000)]
  bw_check w1 [(245057581/62500000000), (245057581/244140625), (-8), (-554142862863/100000000000), (-277071431391/50000000000)]
  bw_check v1 [(62254942419/62500000000), (62254942419/31250000000), (-1), (-392862831/100000000000), (-392862817/100000000000)]
  bw_check w2 [(597832417/62500000000), (597832417/488281250), (-7), (-232480568023/50000000000), (-18598445439/4000000000)]
  bw_check v2 [(61902167583/62500000000), (61902167583/31250000000), (-1), (-961136021/100000000000), (-961136009/100000000000)]
  bw_check w3 [(66763632593/1000000000000), (66763632593/62500000000), (-4), (-16916229807/6250000000), (-270659676871/100000000000)]
  bw_check v3 [(933236367407/1000000000000), (933236367407/500000000000), (-1), (-6909676899/100000000000), (-863709611/12500000000)]
  have hA : (322893577/15625000000) ≤ Lomax.avg (fun i ↦ p i*((-851/80)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (80273870947/4000000000000)) (v := (597832417/250000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(21556442783363/1600000000000000), (21556442783363/12500000000000), (-7), (-215354208379/50000000000), (-430708416687/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(8902953974841/320000000000000), (8902953974841/5000000000000), (-6), (-89548446677/25000000000), (-358193786647/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4322766939079/320000000000000), (4322766939079/2500000000000), (-7), (-43044253037/10000000000), (-430442530299/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(44572161786237/1600000000000000), (44572161786237/25000000000000), (-6), (-2797382359/781250000), (-358064941891/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_8 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-257/25) (-1913/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(49055951/1000000000000),(7982413707/1000000000000),(9679965237/500000000000),(63791521561/500000000000)]
  bw_check w0 [(49055951/1000000000000), (392447608/244140625), (-15), (-496127452737/50000000000), (-992254905323/100000000000)]
  bw_check v0 [(999950944049/1000000000000), (999950944049/500000000000), (-1), (-122643/2500000000), (-4905707/100000000000)]
  bw_check w1 [(7982413707/1000000000000), (7982413707/7812500000), (-7), (-483051444399/100000000000), (-60381430541/12500000000)]
  bw_check v1 [(992017586293/1000000000000), (992017586293/500000000000), (-1), (-400722189/50000000000), (-160288873/20000000000)]
  bw_check w2 [(9679965237/500000000000), (9679965237/7812500000), (-6), (-19722748943/5000000000), (-394454978799/100000000000)]
  bw_check v2 [(490320034763/500000000000), (490320034763/250000000000), (-1), (-1954978839/100000000000), (-1954978827/100000000000)]
  bw_check w3 [(63791521561/500000000000), (63791521561/62500000000), (-3), (-25737347599/12500000000), (-205898780761/100000000000)]
  bw_check v3 [(436208478439/500000000000), (436208478439/250000000000), (-1), (-853048799/6250000000), (-13648780773/100000000000)]
  have hA : (20512637087/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-3969/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (77487221627/2000000000000)) (v := (9679965237/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(5427626687707/200000000000000), (5427626687707/3125000000000), (-6), (-45085192531/12500000000), (-360681540187/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(877437042723/16000000000000), (877437042723/500000000000), (-5), (-58066775897/20000000000), (-145166939717/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(87074346169/3200000000000), (87074346169/50000000000), (-6), (-90103594541/25000000000), (-180207189051/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(10982482981893/200000000000000), (10982482981893/6250000000000), (-5), (-58040316389/20000000000), (-145100790947/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_9 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1913/200) (-177/20), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(20054877/200000000000),(8091329611/500000000000),(1939556723/50000000000),(115071848017/500000000000)]
  bw_check w0 [(20054877/200000000000), (80219508/48828125), (-14), (-920760028003/100000000000), (-460380013931/50000000000)]
  bw_check v0 [(199979945123/200000000000), (199979945123/100000000000), (-1), (-5013973/50000000000), (-10027933/100000000000)]
  bw_check w1 [(8091329611/500000000000), (8091329611/7812500000), (-6), (-412381502869/100000000000), (-51547687851/12500000000)]
  bw_check v1 [(491908670389/500000000000), (491908670389/250000000000), (-1), (-32630057/2000000000), (-1631502837/100000000000)]
  bw_check w2 [(1939556723/50000000000), (1939556723/1562500000), (-5), (-324956355197/100000000000), (-162478177573/50000000000)]
  bw_check v2 [(48060443277/50000000000), (48060443277/25000000000), (-1), (-197817759/5000000000), (-123636099/3125000000)]
  bw_check w3 [(115071848017/500000000000), (115071848017/62500000000), (-3), (-14690513999/10000000000), (-146905139959/100000000000)]
  bw_check v3 [(384928151983/500000000000), (384928151983/250000000000), (-1), (-13077569991/50000000000), (-26155139971/100000000000)]
  have hA : (39691282381/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-3683/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (285217764101/4000000000000)) (v := (1939556723/200000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(86109589949377/1600000000000000), (86109589949377/50000000000000), (-5), (-36526726521/12500000000), (-292213812117/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(167681870482263/1600000000000000), (167681870482263/100000000000000), (-4), (-9022761409/4000000000), (-14098064699/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(86342336756137/1600000000000000), (86342336756137/50000000000000), (-5), (-291943885409/100000000000), (-145971942679/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(167914617289023/1600000000000000), (167914617289023/100000000000000), (-4), (-225430328861/100000000000), (-11271516441/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_10 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-177/20) (-1627/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(102479051/500000000000),(6506136439/200000000000),(38104721399/500000000000),(94826202159/250000000000)]
  bw_check w0 [(102479051/500000000000), (409916204/244140625), (-13), (-849270498073/100000000000), (-424635248971/50000000000)]
  bw_check v0 [(499897520949/500000000000), (499897520949/250000000000), (-1), (-4099583/20000000000), (-10248951/50000000000)]
  bw_check w1 [(6506136439/200000000000), (6506136439/6250000000), (-5), (-171278578383/50000000000), (-68511431343/20000000000)]
  bw_check v1 [(193493863561/200000000000), (193493863561/100000000000), (-1), (-3307156749/100000000000), (-3307156737/100000000000)]
  bw_check w2 [(38104721399/500000000000), (38104721399/31250000000), (-4), (-25742699029/10000000000), (-257426990249/100000000000)]
  bw_check v2 [(461895278601/500000000000), (461895278601/250000000000), (-1), (-7926990277/100000000000), (-3963495133/50000000000)]
  bw_check w3 [(94826202159/250000000000), (94826202159/62500000000), (-2), (-96941515279/100000000000), (-48470757629/50000000000)]
  bw_check v3 [(155173797841/250000000000), (155173797841/125000000000), (-1), (-11922878819/25000000000), (-9538303053/20000000000)]
  have hA : (147365400413/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-3397/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (488249891731/4000000000000)) (v := (38104721399/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(165736277814873/1600000000000000), (165736277814873/100000000000000), (-4), (-2834201339/1250000000), (-226736107079/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(305375746849939/1600000000000000), (305375746849939/200000000000000), (-3), (-16562159331/10000000000), (-165621593279/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(166193534471661/1600000000000000), (166193534471661/100000000000000), (-4), (-113230296441/50000000000), (-226460592841/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(305833003506727/1600000000000000), (305833003506727/200000000000000), (-3), (-33094393911/20000000000), (-41367992381/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_11 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1627/200) (-371/50), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(13090093/31250000000),(12862831451/200000000000),(144303134091/1000000000000),(555396648321/1000000000000)]
  bw_check w0 [(13090093/31250000000), (418882976/244140625), (-12), (-777791897109/100000000000), (-194447974247/25000000000)]
  bw_check v0 [(31236909907/31250000000), (31236909907/15625000000), (-1), (-20948539/50000000000), (-5237133/12500000000)]
  bw_check w1 [(12862831451/200000000000), (12862831451/12500000000), (-4), (-27439754971/10000000000), (-274397549669/100000000000)]
  bw_check v1 [(187137168549/200000000000), (187137168549/100000000000), (-1), (-3323774849/50000000000), (-6647549687/100000000000)]
  bw_check w2 [(144303134091/1000000000000), (144303134091/125000000000), (-3), (-193583909429/100000000000), (-96791954699/50000000000)]
  bw_check v2 [(855696865909/1000000000000), (855696865909/500000000000), (-1), (-15583909421/100000000000), (-1558390941/10000000000)]
  bw_check w3 [(555396648321/1000000000000), (555396648321/500000000000), (-1), (-1837727309/3125000000), (-58807273877/100000000000)]
  bw_check v3 [(444603351679/1000000000000), (444603351679/250000000000), (-2), (-81057273893/100000000000), (-5066079617/6250000000)]
  have hA : (129163287541/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-3111/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (764432822643/4000000000000)) (v := (144303134091/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(151787858545489/800000000000000), (151787858545489/100000000000000), (-3), (-83106392463/50000000000), (-33242556979/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(130550876091719/400000000000000), (130550876091719/100000000000000), (-2), (-11197015413/10000000000), (-111970154109/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(76110383973881/400000000000000), (76110383973881/50000000000000), (-3), (-82963991999/50000000000), (-165927983967/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(261534661585711/800000000000000), (261534661585711/200000000000000), (-2), (-22360898079/20000000000), (-55902245187/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_12 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-371/50) (-1341/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(855900637/1000000000000),(123196744811/1000000000000),(64088777061/250000000000),(718594392571/1000000000000)]
  bw_check w0 [(855900637/1000000000000), (855900637/488281250), (-11), (-88291953341/12500000000), (-706335626617/100000000000)]
  bw_check v0 [(999144099363/1000000000000), (999144099363/500000000000), (-1), (-42813359/50000000000), (-5351669/6250000000)]
  bw_check w1 [(123196744811/1000000000000), (123196744811/62500000000), (-4), (-209397265039/100000000000), (-52349316249/25000000000)]
  bw_check v1 [(876803255189/1000000000000), (876803255189/500000000000), (-1), (-6573632513/50000000000), (-2629453003/20000000000)]
  bw_check w2 [(64088777061/250000000000), (64088777061/62500000000), (-2), (-6805958271/5000000000), (-136119165399/100000000000)]
  bw_check v2 [(185911222939/250000000000), (185911222939/125000000000), (-1), (-3702395677/12500000000), (-5923833081/20000000000)]
  bw_check w3 [(718594392571/1000000000000), (718594392571/500000000000), (-1), (-6609164153/20000000000), (-16522910377/50000000000)]
  bw_check v3 [(281405607429/1000000000000), (281405607429/250000000000), (-2), (-126795820769/100000000000), (-31698955187/25000000000)]
  have hA : (10602992367/25000000000) ≤ Lomax.avg (fun i ↦ p i*((-113/16)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1099002146263/4000000000000)) (v := (64088777061/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(520665139247659/1600000000000000), (520665139247659/400000000000000), (-2), (-112265180017/100000000000), (-28066294999/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(834979753078877/1600000000000000), (834979753078877/800000000000000), (-1), (-65035143153/100000000000), (-32517571571/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(522203269897123/1600000000000000), (522203269897123/400000000000000), (-2), (-11197019903/10000000000), (-111970199009/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(836517883728341/1600000000000000), (836517883728341/800000000000000), (-1), (-16212775221/25000000000), (-64851100873/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_13 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1341/200) (-599/100), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(218507301/125000000000),(223133200787/1000000000000),(413382421083/1000000000000),(839228646367/1000000000000)]
  bw_check w0 [(218507301/125000000000), (437014602/244140625), (-10), (-158731239713/25000000000), (-634924958751/100000000000)]
  bw_check v0 [(124781492699/125000000000), (124781492699/62500000000), (-1), (-174958809/100000000000), (-43739699/25000000000)]
  bw_check w1 [(223133200787/1000000000000), (223133200787/125000000000), (-3), (-74999318651/50000000000), (-149998637271/100000000000)]
  bw_check v1 [(776866799213/1000000000000), (776866799213/500000000000), (-1), (-12624318647/50000000000), (-25248637283/100000000000)]
  bw_check w2 [(413382421083/1000000000000), (413382421083/250000000000), (-2), (-1766764311/2000000000), (-88338215529/100000000000)]
  bw_check v2 [(586617578917/1000000000000), (586617578917/500000000000), (-1), (-26669107773/50000000000), (-10667643107/20000000000)]
  bw_check w3 [(839228646367/1000000000000), (839228646367/500000000000), (-1), (-219090109/1250000000), (-17527208709/100000000000)]
  bw_check v3 [(160771353633/1000000000000), (160771353633/125000000000), (-3), (-22847151091/12500000000), (-182777208697/100000000000)]
  have hA : (653847550789/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-2539/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (295498465329/800000000000)) (v := (413382421083/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(208408632822229/400000000000000), (208408632822229/200000000000000), (-1), (-8149547673/12500000000), (-65196381373/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(628098668354693/800000000000000), (628098668354693/400000000000000), (-1), (-24191445837/100000000000), (-12095722913/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(418057412907707/800000000000000), (418057412907707/400000000000000), (-1), (-64899295317/100000000000), (-32449647653/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(314669407808971/400000000000000), (314669407808971/200000000000000), (-1), (-11997097923/50000000000), (-4798839167/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_14 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-599/100) (-2253/400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(1492375111/500000000000),(329322694741/1000000000000),(109285672899/200000000000),(899234698377/1000000000000)]
  bw_check w0 [(1492375111/500000000000), (1492375111/976562500), (-9), (-581423921373/100000000000), (-290711960641/50000000000)]
  bw_check v0 [(498507624889/500000000000), (498507624889/250000000000), (-1), (-37365169/12500000000), (-298921339/100000000000)]
  bw_check w1 [(329322694741/1000000000000), (329322694741/250000000000), (-2), (-111071717393/100000000000), (-27767929343/25000000000)]
  bw_check v1 [(670677305259/1000000000000), (670677305259/500000000000), (-1), (-39946717389/100000000000), (-19973358689/50000000000)]
  bw_check w2 [(109285672899/200000000000), (109285672899/100000000000), (-1), (-15108801513/25000000000), (-60435206041/100000000000)]
  bw_check v2 [(90714327101/200000000000), (90714327101/50000000000), (-2), (-9882525757/12500000000), (-15812041207/20000000000)]
  bw_check w3 [(899234698377/1000000000000), (899234698377/500000000000), (-1), (-5310560629/50000000000), (-10621121247/100000000000)]
  bw_check v3 [(100765301623/1000000000000), (100765301623/62500000000), (-4), (-22949612127/10000000000), (-229496121229/100000000000)]
  have hA : (174400982999/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-4649/800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (355594101567/800000000000)) (v := (109285672899/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(20263099001413/25600000000000), (20263099001413/12800000000000), (-1), (-5844772571/25000000000), (-23379090273/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(608277388083487/640000000000000), (608277388083487/320000000000000), (-1), (-5083716807/100000000000), (-1270929199/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(507888903110113/640000000000000), (507888903110113/320000000000000), (-1), (-1156027237/5000000000), (-23120544729/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(24383552646331/25600000000000), (24383552646331/12800000000000), (-1), (-4868351839/100000000000), (-1217087957/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_15 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-2253/400) (-211/40), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(852396297/200000000000),(412473352197/1000000000000),(126536866261/200000000000),(115915147751/125000000000)]
  bw_check w0 [(852396297/200000000000), (852396297/781250000), (-8), (-109160421797/20000000000), (-68225263613/12500000000)]
  bw_check v0 [(199147603703/200000000000), (199147603703/100000000000), (-1), (-213554483/50000000000), (-427108953/100000000000)]
  bw_check w1 [(412473352197/1000000000000), (412473352197/250000000000), (-2), (-88558367611/100000000000), (-8855836759/10000000000)]
  bw_check v1 [(587526647803/1000000000000), (587526647803/500000000000), (-1), (-53183367607/100000000000), (-13295841899/25000000000)]
  bw_check w2 [(126536866261/200000000000), (126536866261/100000000000), (-1), (-45778366799/100000000000), (-11444591697/25000000000)]
  bw_check v2 [(73463133739/200000000000), (73463133739/50000000000), (-2), (-100153366803/100000000000), (-50076683391/50000000000)]
  bw_check w3 [(115915147751/125000000000), (115915147751/62500000000), (-1), (-7545529881/100000000000), (-754552987/10000000000)]
  bw_check v3 [(9084852249/125000000000), (9084852249/7812500000), (-4), (-262170529893/100000000000), (-65542632463/25000000000)]
  have hA : (519917966501/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-4363/800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (395348169399/800000000000)) (v := (126536866261/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(608200987699657/640000000000000), (608200987699657/320000000000000), (-1), (-5096277719/100000000000), (-5096277707/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(721270564147771/640000000000000), (721270564147771/640000000000000), 0, (11954615287/100000000000), (1494326911/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(609719430094789/640000000000000), (609719430094789/320000000000000), (-1), (-4846927571/100000000000), (-4846927559/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(722789006542903/640000000000000), (722789006542903/640000000000000), 0, (1216491727/10000000000), (12164917271/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_16 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-211/40) (-4077/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(5565291939/1000000000000),(119651704749/250000000000),(692508911451/1000000000000),(943447696923/1000000000000)]
  bw_check w0 [(5565291939/1000000000000), (5565291939/3906250000), (-8), (-129780145903/25000000000), (-519120583531/100000000000)]
  bw_check v0 [(994434708061/1000000000000), (994434708061/500000000000), (-1), (-69760449/12500000000), (-558083579/100000000000)]
  bw_check w1 [(119651704749/250000000000), (119651704749/62500000000), (-2), (-7368758559/10000000000), (-2302737049/3125000000)]
  bw_check v1 [(130348295251/250000000000), (130348295251/125000000000), (-1), (-32562542793/50000000000), (-2605003423/4000000000)]
  bw_check w2 [(692508911451/1000000000000), (692508911451/500000000000), (-1), (-36743417253/100000000000), (-18371708621/50000000000)]
  bw_check v2 [(307491088549/1000000000000), (307491088549/250000000000), (-2), (-117930917257/100000000000), (-29482729309/25000000000)]
  bw_check w3 [(943447696923/1000000000000), (943447696923/500000000000), (-1), (-1455358773/25000000000), (-5821435081/100000000000)]
  bw_check v3 [(56552303077/1000000000000), (56552303077/31250000000), (-5), (-287258935107/100000000000), (-17953683441/6250000000)]
  have hA : (47087302147/40000000000) ≤ Lomax.avg (fun i ↦ p i*((-8297/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2120128719309/4000000000000)) (v := (692508911451/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(7222479829721401/6400000000000000), (7222479829721401/6400000000000000), 0, (3022509257/25000000000), (12090037029/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(313153465737751/256000000000000), (313153465737751/256000000000000), 0, (20151593177/100000000000), (10075796589/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(289564001743849/256000000000000), (289564001743849/256000000000000), 0, (12319890493/100000000000), (6159945247/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(7845456857318599/6400000000000000), (7845456857318599/6400000000000000), 0, (254545787/1250000000), (20363662961/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_17 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-4077/800) (-1967/400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(6647300199/1000000000000),(13081610987/25000000000),(5833690831/8000000000),(952262569119/1000000000000)]
  bw_check w0 [(6647300199/1000000000000), (6647300199/3906250000), (-8), (-501354449219/100000000000), (-250677224569/50000000000)]
  bw_check v0 [(993352699801/1000000000000), (993352699801/500000000000), (-1), (-333474597/50000000000), (-666949181/100000000000)]
  bw_check w1 [(13081610987/25000000000), (13081610987/12500000000), (-1), (-8095854029/12500000000), (-64766832221/100000000000)]
  bw_check v1 [(11918389013/25000000000), (11918389013/6250000000), (-2), (-74079332237/100000000000), (-14815866443/20000000000)]
  bw_check w2 [(5833690831/8000000000), (5833690831/4000000000), (-1), (-31579166603/100000000000), (-246712239/781250000)]
  bw_check v2 [(2166309169/8000000000), (2166309169/2000000000), (-2), (-130641666607/100000000000), (-65320833293/50000000000)]
  bw_check w3 [(952262569119/1000000000000), (952262569119/500000000000), (-1), (-4891447437/100000000000), (-195657897/4000000000)]
  bw_check v3 [(47737430881/1000000000000), (47737430881/31250000000), (-5), (-304203947453/100000000000), (-152101973701/50000000000)]
  have hA : (318494934633/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-8011/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2211385662673/4000000000000)) (v := (5833690831/32000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(7828491640596061/6400000000000000), (7828491640596061/6400000000000000), 0, (10073593129/50000000000), (20147186259/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(8460947940120539/6400000000000000), (8460947940120539/6400000000000000), 0, (27916322663/100000000000), (3489540333/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(7845992713089061/6400000000000000), (7845992713089061/6400000000000000), 0, (20370492867/100000000000), (5092623217/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(8478449012613539/6400000000000000), (8478449012613539/6400000000000000), 0, (1124918173/4000000000), (14061477163/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_18 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1967/400) (-309/64), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(379685431/50000000000),(278276917883/500000000000),(188714291007/250000000000),(191600075163/200000000000)]
  bw_check w0 [(379685431/50000000000), (379685431/195312500), (-8), (-1220108797/250000000), (-244021759359/50000000000)]
  bw_check v0 [(49620314569/50000000000), (49620314569/25000000000), (-1), (-762268767/100000000000), (-381134377/50000000000)]
  bw_check w1 [(278276917883/500000000000), (278276917883/250000000000), (-1), (-58599137307/100000000000), (-3662446081/6250000000)]
  bw_check v1 [(221723082117/500000000000), (221723082117/125000000000), (-2), (-81317887311/100000000000), (-8131788729/10000000000)]
  bw_check w2 [(188714291007/250000000000), (188714291007/125000000000), (-1), (-28122673439/100000000000), (-7030668357/25000000000)]
  bw_check v2 [(61285708993/250000000000), (61285708993/31250000000), (-3), (-17573927931/12500000000), (-28118284683/20000000000)]
  bw_check w3 [(191600075163/200000000000), (191600075163/100000000000), (-1), (-4290710877/100000000000), (-858142173/20000000000)]
  bw_check v3 [(8399924837/200000000000), (8399924837/6250000000), (-5), (-79252365223/25000000000), (-317009460841/100000000000)]
  have hA : (1349202600839/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-15593/3200)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2277005084229/4000000000000)) (v := (188714291007/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(16926064991757781/12800000000000000), (16926064991757781/12800000000000000), 0, (27940957007/100000000000), (1746309813/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(703091537833891/512000000000000), (703091537833891/512000000000000), 0, (15858123429/50000000000), (31716246859/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(135698385085049/102400000000000), (135698385085049/102400000000000), 0, (28154795353/100000000000), (14077397677/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(17613521589720619/12800000000000000), (17613521589720619/12800000000000000), 0, (31922170829/100000000000), (3192217083/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_19 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-309/64) (-3791/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(8297758371/1000000000000),(289243139693/500000000000),(771016972173/1000000000000),(961452818181/1000000000000)]
  bw_check w0 [(8297758371/1000000000000), (8297758371/7812500000), (-7), (-479176987673/100000000000), (-239588493801/50000000000)]
  bw_check v0 [(991702241629/1000000000000), (991702241629/500000000000), (-1), (-166647529/20000000000), (-6509669/781250000)]
  bw_check w1 [(289243139693/500000000000), (289243139693/250000000000), (-1), (-1710438907/3125000000), (-54734045013/100000000000)]
  bw_check v1 [(210756860307/500000000000), (210756860307/125000000000), (-2), (-21597573757/25000000000), (-86390295007/100000000000)]
  bw_check w2 [(771016972173/1000000000000), (771016972173/500000000000), (-1), (-26004489251/100000000000), (-650112231/2500000000)]
  bw_check v2 [(228983027827/1000000000000), (228983027827/125000000000), (-3), (-147410739259/100000000000), (-36852684807/25000000000)]
  bw_check w3 [(961452818181/1000000000000), (961452818181/500000000000), (-1), (-1965489313/50000000000), (-1965489307/50000000000)]
  bw_check v3 [(38547181819/1000000000000), (38547181819/31250000000), (-5), (-162793614321/50000000000), (-325587228591/100000000000)]
  have hA : (1400553751231/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-15307/3200)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2319253828111/4000000000000)) (v := (771016972173/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(703077212440191/512000000000000), (703077212440191/512000000000000), 0, (31714209351/100000000000), (3964276169/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(18240236905844521/12800000000000000), (18240236905844521/12800000000000000), 0, (35418480189/100000000000), (3541848019/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(17613939125669079/12800000000000000), (17613939125669079/12800000000000000), 0, (31924541343/100000000000), (997641917/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(731089828820353/512000000000000), (731089828820353/512000000000000), 0, (695726/1953125), (35621171201/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_20 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-3791/800) (-15021/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(8867931289/1000000000000),(148684894623/250000000000),(391317949677/500000000000),(96386167127/100000000000)]
  bw_check w0 [(8867931289/1000000000000), (8867931289/7812500000), (-7), (-236265686787/50000000000), (-472531373503/100000000000)]
  bw_check v0 [(991132068711/1000000000000), (991132068711/500000000000), (-1), (-178149709/20000000000), (-890748533/100000000000)]
  bw_check w1 [(148684894623/250000000000), (148684894623/125000000000), (-1), (-207852661/400000000), (-51963165239/100000000000)]
  bw_check v1 [(101315105377/250000000000), (101315105377/62500000000), (-2), (-45161270127/50000000000), (-90322540233/100000000000)]
  bw_check w2 [(391317949677/500000000000), (391317949677/250000000000), (-1), (-306359623/1250000000), (-24508769829/100000000000)]
  bw_check v2 [(108682050323/500000000000), (108682050323/62500000000), (-3), (-9538634053/6250000000), (-152618144817/100000000000)]
  bw_check w3 [(96386167127/100000000000), (96386167127/50000000000), (-1), (-147229957/4000000000), (-3680748913/100000000000)]
  bw_check v3 [(3613832873/100000000000), (3613832873/3125000000), (-5), (-166020061971/50000000000), (-332040123891/100000000000)]
  have hA : (1439678893769/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-6037/1280)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (470021016081/800000000000)) (v := (391317949677/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(36482148130819493/25600000000000000), (36482148130819493/25600000000000000), 0, (7084613943/20000000000), (8855767429/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(37154278183815323/25600000000000000), (37154278183815323/25600000000000000), 0, (37248657277/100000000000), (18624328639/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(36557281177157477/25600000000000000), (36557281177157477/25600000000000000), 0, (8907200657/25000000000), (35628802629/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(37229411230153307/25600000000000000), (37229411230153307/25600000000000000), 0, (9362668047/25000000000), (37450672189/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_21 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-15021/3200) (-7439/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(9269448197/1000000000000),(121092634441/200000000000),(79014194783/100000000000),(193077276543/200000000000)]
  bw_check w0 [(9269448197/1000000000000), (9269448197/7812500000), (-7), (-234051571357/50000000000), (-468103142643/100000000000)]
  bw_check v0 [(990730551803/1000000000000), (990730551803/500000000000), (-1), (-232816923/25000000000), (-931267679/100000000000)]
  bw_check w1 [(121092634441/200000000000), (121092634441/100000000000), (-1), (-50176154001/100000000000), (-5017615399/10000000000)]
  bw_check v1 [(78907365559/200000000000), (78907365559/50000000000), (-2), (-18600855801/20000000000), (-11625534873/12500000000)]
  bw_check w2 [(79014194783/100000000000), (79014194783/50000000000), (-1), (-23554266891/100000000000), (-18401771/78125000)]
  bw_check v2 [(20985805217/100000000000), (20985805217/12500000000), (-3), (-156132391899/100000000000), (-39033097967/25000000000)]
  bw_check w3 [(193077276543/200000000000), (193077276543/100000000000), (-1), (-3522686123/100000000000), (-3522686111/100000000000)]
  bw_check v3 [(6922723457/200000000000), (6922723457/6250000000), (-5), (-16817540557/5000000000), (-336350811089/100000000000)]
  have hA : (293209374827/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-29899/6400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2370260950947/4000000000000)) (v := (79014194783/400000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(37153925848374739/25600000000000000), (37153925848374739/25600000000000000), 0, (37247708969/100000000000), (3724770897/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(37831820480345581/25600000000000000), (37831820480345581/25600000000000000), 0, (19527910433/50000000000), (39055820867/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(37229779475366419/25600000000000000), (37229779475366419/25600000000000000), 0, (37451661307/100000000000), (9362915327/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(37907674107337261/25600000000000000), (37907674107337261/25600000000000000), 0, (19628061157/50000000000), (7851224463/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_22 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-7439/1600) (-29613/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(9582356959/1000000000000),(24537614327/40000000000),(198911349429/250000000000),(966489022699/1000000000000)]
  bw_check w0 [(9582356959/1000000000000), (9582356959/7812500000), (-7), (-232391584421/50000000000), (-464783168771/100000000000)]
  bw_check v0 [(990417643041/1000000000000), (990417643041/500000000000), (-1), (-1504463/156250000), (-962856307/100000000000)]
  bw_check w1 [(24537614327/40000000000), (24537614327/20000000000), (-1), (-48867223529/100000000000), (-24433611759/50000000000)]
  bw_check v1 [(15462385673/40000000000), (15462385673/10000000000), (-2), (-95046911033/100000000000), (-23761727753/25000000000)]
  bw_check w2 [(198911349429/250000000000), (198911349429/125000000000), (-1), (-22860167269/100000000000), (-11430083629/50000000000)]
  bw_check v2 [(51088650571/250000000000), (51088650571/31250000000), (-3), (-158789854777/100000000000), (-79394927373/50000000000)]
  bw_check w3 [(966489022699/1000000000000), (966489022699/500000000000), (-1), (-3408533823/100000000000), (-3408533811/100000000000)]
  bw_check v3 [(33510977301/1000000000000), (33510977301/31250000000), (-5), (-339588221341/100000000000), (-33958822129/10000000000)]
  have hA : (148596960847/100000000000) ≤ Lomax.avg (fun i ↦ p i*((-59369/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2385157135549/4000000000000)) (v := (198911349429/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(75664184525099757/51200000000000000), (75664184525099757/51200000000000000), 0, (39056539259/100000000000), (1952826963/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(76346339465866771/51200000000000000), (76346339465866771/51200000000000000), 0, (19977027717/50000000000), (7990811087/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(75816948441461229/51200000000000000), (75816948441461229/51200000000000000), 0, (19629116491/50000000000), (39258232983/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(76499103382228243/51200000000000000), (76499103382228243/51200000000000000), 0, (20076974411/50000000000), (40153948823/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_23 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-29613/6400) (-2947/640), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(391870059/40000000000),(618725145203/1000000000000),(799254362567/1000000000000),(967205197323/1000000000000)]
  bw_check w0 [(391870059/40000000000), (391870059/312500000), (-7), (-462570443069/100000000000), (-231285221499/50000000000)]
  bw_check v0 [(39608129941/40000000000), (39608129941/20000000000), (-1), (-984505543/100000000000), (-98450553/10000000000)]
  bw_check w1 [(618725145203/1000000000000), (618725145203/500000000000), (-1), (-12002353383/25000000000), (-48009413521/100000000000)]
  bw_check v1 [(381274854797/1000000000000), (381274854797/250000000000), (-2), (-24105869009/25000000000), (-19284695203/20000000000)]
  bw_check w2 [(799254362567/1000000000000), (799254362567/500000000000), (-1), (-11203801639/50000000000), (-22407603267/100000000000)]
  bw_check v2 [(200745637433/1000000000000), (200745637433/125000000000), (-3), (-80285832893/50000000000), (-32114333151/20000000000)]
  bw_check w3 [(967205197323/1000000000000), (967205197323/500000000000), (-1), (-3334460617/100000000000), (-666892121/20000000000)]
  bw_check v3 [(32794802677/1000000000000), (32794802677/31250000000), (-5), (-85437130783/25000000000), (-341748523081/100000000000)]
  have hA : (1499320426043/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-59083/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (299372682071/500000000000)) (v := (799254362567/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(9543249380788243/6400000000000000), (9543249380788243/6400000000000000), 0, (7990720861/20000000000), (19976802153/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(9628869967860549/6400000000000000), (9628869967860549/6400000000000000), 0, (20423394179/50000000000), (40846788359/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9562431485489851/6400000000000000), (9562431485489851/6400000000000000), 0, (1254825137/3125000000), (8030880877/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(9648052072562157/6400000000000000), (9648052072562157/6400000000000000), 0, (10261451171/25000000000), (8209160937/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_24 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-2947/640) (-29327/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10015894319/1000000000000),(623981968979/1000000000000),(100351923441/125000000000),(38716262983/40000000000)]
  bw_check w0 [(10015894319/1000000000000), (10015894319/7812500000), (-7), (-230179100809/50000000000), (-460358201547/100000000000)]
  bw_check v0 [(989984105681/1000000000000), (989984105681/500000000000), (-1), (-100663909/10000000000), (-1006639077/100000000000)]
  bw_check w1 [(623981968979/1000000000000), (623981968979/500000000000), (-1), (-23581690347/50000000000), (-47163380683/100000000000)]
  bw_check v1 [(376018031021/1000000000000), (376018031021/250000000000), (-2), (-48905909099/50000000000), (-97811818177/100000000000)]
  bw_check w2 [(100351923441/125000000000), (100351923441/62500000000), (-1), (-2745381187/12500000000), (-4392609897/20000000000)]
  bw_check v2 [(24648076559/125000000000), (24648076559/15625000000), (-3), (-40590371751/25000000000), (-162361486973/100000000000)]
  bw_check w3 [(38716262983/40000000000), (38716262983/20000000000), (-1), (-815492757/25000000000), (-407746377/12500000000)]
  bw_check v3 [(1283737017/40000000000), (1283737017/1250000000), (-5), (-68782081709/20000000000), (-171955204247/50000000000)]
  have hA : (47272683809/31250000000) ≤ Lomax.avg (fun i ↦ p i*((-58797/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2404719825401/4000000000000)) (v := (100351923441/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(77030619940430569/51200000000000000), (77030619940430569/51200000000000000), 0, (1276448351/3125000000), (40846347233/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(15543673962099051/10240000000000000), (15543673962099051/10240000000000000), 0, (10433802927/25000000000), (41735211709/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(15436952098967189/10240000000000000), (15436952098967189/10240000000000000), 0, (20523125129/50000000000), (41046250259/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(77872510364900631/51200000000000000), (77872510364900631/51200000000000000), 0, (41933347491/100000000000), (10483336873/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_25 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-29327/6400) (-58511/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(5091714703/500000000000),(627905585123/1000000000000),(805454741627/1000000000000),(484211533939/500000000000)]
  bw_check w0 [(5091714703/500000000000), (5091714703/3906250000), (-7), (-229349672403/50000000000), (-91739868947/20000000000)]
  bw_check v0 [(494908285297/500000000000), (494908285297/250000000000), (-1), (-1023563529/100000000000), (-1023563517/100000000000)]
  bw_check w1 [(627905585123/1000000000000), (627905585123/500000000000), (-1), (-23268273301/50000000000), (-46536546591/100000000000)]
  bw_check v1 [(372094414877/1000000000000), (372094414877/250000000000), (-2), (-24715191339/25000000000), (-19772153067/20000000000)]
  bw_check w2 [(805454741627/1000000000000), (805454741627/500000000000), (-1), (-21634826467/100000000000), (-2704353307/12500000000)]
  bw_check v2 [(194545258373/1000000000000), (194545258373/125000000000), (-3), (-6548361809/4000000000), (-81854522597/50000000000)]
  bw_check w3 [(484211533939/500000000000), (484211533939/250000000000), (-1), (-802155841/25000000000), (-401077919/12500000000)]
  bw_check v3 [(15788466061/500000000000), (15788466061/15625000000), (-5), (-345532842131/100000000000), (-2159580263/625000000)]
  have hA : (1522815540401/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-23433/5120)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1205983412017/2000000000000)) (v := (805454741627/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(77718376385416577/51200000000000000), (77718376385416577/51200000000000000), 0, (5216902521/12500000000), (41735220169/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(78063287641253439/51200000000000000), (78063287641253439/51200000000000000), 0, (21089017283/50000000000), (42178034567/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(77873023695808961/51200000000000000), (77873023695808961/51200000000000000), 0, (41934006683/100000000000), (10483501671/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(78217934951645823/51200000000000000), (78217934951645823/51200000000000000), 0, (42375943641/100000000000), (21187971821/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_0_26 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-58511/12800) (-114/25), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10296657283/1000000000000),(31525601611/50000000000),(161439874739/200000000000),(484381459937/500000000000)]
  bw_check w0 [(10296657283/1000000000000), (10296657283/7812500000), (-7), (-228796798617/50000000000), (-457593597163/100000000000)]
  bw_check v0 [(989703342717/1000000000000), (989703342717/500000000000), (-1), (-1035003463/100000000000), (-20700069/2000000000)]
  bw_check w1 [(31525601611/50000000000), (31525601611/25000000000), (-1), (-46122304019/100000000000), (-5765288001/12500000000)]
  bw_check v1 [(18474398389/50000000000), (18474398389/12500000000), (-2), (-99563710273/100000000000), (-24890927563/25000000000)]
  bw_check w2 [(161439874739/200000000000), (161439874739/100000000000), (-1), (-21418458589/100000000000), (-10709229289/50000000000)]
  bw_check v2 [(38560125261/200000000000), (38560125261/25000000000), (-3), (-164609864847/100000000000), (-10288116551/6250000000)]
  bw_check w3 [(484381459937/500000000000), (484381459937/250000000000), (-1), (-158676809/5000000000), (-3173536169/100000000000)]
  bw_check v3 [(15618540063/500000000000), (15618540063/7812500000), (-6), (-6932298849/2000000000), (-346614942387/100000000000)]
  have hA : (382389700593/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-116879/25600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (75524093221/125000000000)) (v := (161439874739/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(4878945026017627/3200000000000000), (4878945026017627/3200000000000000), 0, (42177820349/100000000000), (843556407/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(4900544916678833/3200000000000000), (4900544916678833/3200000000000000), 0, (42619559661/100000000000), (21309779831/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4888631418501967/3200000000000000), (4888631418501967/3200000000000000), 0, (42376158099/100000000000), (423761581/1000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(4910231309163173/3200000000000000), (4910231309163173/3200000000000000), 0, (4281702407/10000000000), (42817024071/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_0 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-9/2) (-230089/51200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(550999681/50000000000),(646350841209/1000000000000),(102206821311/125000000000),(242693515193/250000000000)]
  bw_check w0 [(550999681/50000000000), (550999681/390625000), (-7), (-450804405449/100000000000), (-225402202689/50000000000)]
  bw_check v0 [(49449000319/50000000000), (49449000319/25000000000), (-1), (-1108116361/100000000000), (-277029087/25000000000)]
  bw_check w1 [(646350841209/1000000000000), (646350841209/500000000000), (-1), (-21820641241/50000000000), (-43641282471/100000000000)]
  bw_check v1 [(353649158791/1000000000000), (353649158791/250000000000), (-2), (-6496562089/6250000000), (-103944993403/100000000000)]
  bw_check w2 [(102206821311/125000000000), (102206821311/62500000000), (-1), (-5032882927/25000000000), (-20131531697/100000000000)]
  bw_check v2 [(22793178689/125000000000), (22793178689/15625000000), (-3), (-85092621327/50000000000), (-170185242623/100000000000)]
  bw_check w3 [(242693515193/250000000000), (242693515193/125000000000), (-1), (-2966152497/100000000000), (-593230497/20000000000)]
  bw_check v3 [(7306484807/250000000000), (7306484807/3906250000), (-6), (-11039683233/3125000000), (-70653972679/20000000000)]
  have hA : (1227555109/781250000) ≤ Lomax.avg (fun i ↦ p i*((-460489/102400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2445799466089/4000000000000)) (v := (102206821311/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(642203810643303537/409600000000000000), (642203810643303537/409600000000000000), 0, (11243116041/25000000000), (8994492833/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(128745019582242179/81920000000000000), (128745019582242179/81920000000000000), 0, (5651133683/12500000000), (9041813893/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(128691945612714621/81920000000000000), (128691945612714621/81920000000000000), 0, (4516783687/10000000000), (45167836871/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(644981015331480463/409600000000000000), (644981015331480463/409600000000000000), 0, (5675497613/12500000000), (9080796181/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_1 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-230089/51200) (-114889/25600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(1385798853/125000000000),(64773805737/100000000000),(32742338511/40000000000),(48547295263/50000000000)]
  bw_check w0 [(1385798853/125000000000), (1385798853/976562500), (-7), (-225101848753/50000000000), (-90040739487/20000000000)]
  bw_check v0 [(123614201147/125000000000), (123614201147/62500000000), (-1), (-1114830291/100000000000), (-1114830279/100000000000)]
  bw_check w1 [(64773805737/100000000000), (64773805737/50000000000), (-1), (-8685377937/20000000000), (-21713444837/50000000000)]
  bw_check v1 [(35226194263/100000000000), (35226194263/25000000000), (-2), (-52169011251/50000000000), (-104338022481/100000000000)]
  bw_check w2 [(32742338511/40000000000), (32742338511/20000000000), (-1), (-5005261451/25000000000), (-20021045793/100000000000)]
  bw_check v2 [(7257661489/40000000000), (7257661489/5000000000), (-3), (-2666909041/1562500000), (-170682178593/100000000000)]
  bw_check w3 [(48547295263/50000000000), (48547295263/25000000000), (-1), (-2948452263/100000000000), (-2948452251/100000000000)]
  bw_check v3 [(1452704737/50000000000), (1452704737/781250000), (-6), (-44232448137/12500000000), (-70771917007/20000000000)]
  have hA : (98436658817/62500000000) ≤ Lomax.avg (fun i ↦ p i*((-459867/102400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2448328816229/4000000000000)) (v := (32742338511/160000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(643724404061832781/409600000000000000), (643724404061832781/409600000000000000), 0, (22604480839/50000000000), (45208961679/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(645247264585527219/409600000000000000), (645247264585527219/409600000000000000), 0, (9089050511/20000000000), (11361313139/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(644981709860655181/409600000000000000), (644981709860655181/409600000000000000), 0, (22702044293/50000000000), (45404088587/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(646504570384349619/409600000000000000), (646504570384349619/409600000000000000), 0, (11409979847/25000000000), (45639919389/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_2 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-114889/25600) (-57289/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11186728991/1000000000000),(649814211639/1000000000000),(819907756191/1000000000000),(485600917729/500000000000)]
  bw_check w0 [(11186728991/1000000000000), (11186728991/7812500000), (-7), (-89860542301/20000000000), (-224651355717/50000000000)]
  bw_check v0 [(988813271009/1000000000000), (988813271009/500000000000), (-1), (-1124977109/100000000000), (-140622137/12500000000)]
  bw_check w1 [(649814211639/1000000000000), (649814211639/500000000000), (-1), (-10776719631/25000000000), (-43106878513/100000000000)]
  bw_check v1 [(350185788361/1000000000000), (350185788361/250000000000), (-2), (-104929144153/100000000000), (-26232286033/25000000000)]
  bw_check w2 [(819907756191/1000000000000), (819907756191/500000000000), (-1), (-3971268751/20000000000), (-310255371/1562500000)]
  bw_check v2 [(180092243809/1000000000000), (180092243809/125000000000), (-3), (-42857152347/25000000000), (-171428609357/100000000000)]
  bw_check w3 [(485600917729/500000000000), (485600917729/250000000000), (-1), (-730524221/25000000000), (-365262109/12500000000)]
  bw_check v3 [(14399082271/500000000000), (14399082271/7812500000), (-6), (-35474436253/10000000000), (-354744362469/100000000000)]
  have hA : (3087046353/1953125000) ≤ Lomax.avg (fun i ↦ p i*((-229467/51200)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2452110532279/4000000000000)) (v := (819907756191/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(322622820710416687/204800000000000000), (322622820710416687/204800000000000000), 0, (22722500499/50000000000), (45445000999/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(12965921338459769/8192000000000000), (12965921338459769/8192000000000000), 0, (2869790073/6250000000), (45916641169/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2586020078937371/1638400000000000), (2586020078937371/1638400000000000), 0, (45639988893/100000000000), (22819994447/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(324777722618248913/204800000000000000), (324777722618248913/204800000000000000), 0, (46110712477/100000000000), (23055356239/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_3 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-57289/12800) (-28489/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11390106423/1000000000000),(130789895443/200000000000),(164516565471/200000000000),(194341429791/200000000000)]
  bw_check w0 [(11390106423/1000000000000), (11390106423/7812500000), (-7), (-447501015831/100000000000), (-5593762697/1250000000)]
  bw_check v0 [(988609893577/1000000000000), (988609893577/500000000000), (-1), (-572773527/50000000000), (-1145547041/100000000000)]
  bw_check w1 [(130789895443/200000000000), (130789895443/100000000000), (-1), (-10618129563/25000000000), (-42472518241/100000000000)]
  bw_check v1 [(69210104557/200000000000), (69210104557/50000000000), (-2), (-53058524753/50000000000), (-21223409897/20000000000)]
  bw_check w2 [(164516565471/200000000000), (164516565471/100000000000), (-1), (-19530609951/100000000000), (-976530497/5000000000)]
  bw_check v2 [(35483434529/200000000000), (35483434529/25000000000), (-3), (-21615642651/12500000000), (-172925141177/100000000000)]
  bw_check w3 [(194341429791/200000000000), (194341429791/100000000000), (-1), (-574016141/20000000000), (-2870080693/100000000000)]
  bw_check v3 [(5658570209/200000000000), (5658570209/3125000000), (-6), (-178257305987/50000000000), (-356514611913/100000000000)]
  have hA : (397938968537/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-114267/25600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (614907389987/1000000000000)) (v := (164516565471/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(40518230204189803/25600000000000000), (40518230204189803/25600000000000000), 0, (5739495623/12500000000), (9183192997/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(40900702600761717/25600000000000000), (40900702600761717/25600000000000000), 0, (46855488991/100000000000), (1464234031/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(40597198155615883/25600000000000000), (40597198155615883/25600000000000000), 0, (46110670179/100000000000), (2305533509/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(40979670552187797/25600000000000000), (40979670552187797/25600000000000000), 0, (9409675041/20000000000), (23524187603/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_4 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-28489/6400) (-56667/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11666971509/1000000000000),(329713545433/500000000000),(165220194723/200000000000),(972367526447/1000000000000)]
  bw_check w0 [(11666971509/1000000000000), (11666971509/7812500000), (-7), (-27818708609/6250000000), (-445099337673/100000000000)]
  bw_check v0 [(988333028491/1000000000000), (988333028491/500000000000), (-1), (-1173556471/100000000000), (-586778229/50000000000)]
  bw_check w1 [(329713545433/500000000000), (329713545433/250000000000), (-1), (-2602399157/6250000000), (-41638386501/100000000000)]
  bw_check v1 [(170286454567/500000000000), (170286454567/125000000000), (-2), (-53856302633/50000000000), (-21542521049/20000000000)]
  bw_check w2 [(165220194723/200000000000), (165220194723/100000000000), (-1), (-19103826889/100000000000), (-9551913439/50000000000)]
  bw_check v2 [(34779805277/200000000000), (34779805277/25000000000), (-3), (-174928045647/100000000000), (-10933002851/6250000000)]
  bw_check w3 [(972367526447/1000000000000), (972367526447/500000000000), (-1), (-2802143241/100000000000), (-2802143229/100000000000)]
  bw_check v3 [(27632473553/1000000000000), (27632473553/15625000000), (-6), (-89719090503/25000000000), (-358876361951/100000000000)]
  have hA : (401681605819/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-22729/5120)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2469562562437/4000000000000)) (v := (165220194723/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(163602140399610413/102400000000000000), (163602140399610413/102400000000000000), 0, (2342753973/5000000000), (46855079461/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(165138208313446227/102400000000000000), (165138208313446227/102400000000000000), 0, (23894801841/50000000000), (47789603683/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(163919363173478573/102400000000000000), (163919363173478573/102400000000000000), 0, (47048790633/100000000000), (23524395317/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(165455431087314387/102400000000000000), (165455431087314387/102400000000000000), 0, (47981514737/100000000000), (23990757369/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_5 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-56667/12800) (-14089/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(5975242571/500000000000),(664862434383/1000000000000),(207390952657/250000000000),(973012918289/1000000000000)]
  bw_check w0 [(5975242571/500000000000), (5975242571/3906250000), (-7), (-221349170203/50000000000), (-88539668067/20000000000)]
  bw_check v0 [(494024757429/500000000000), (494024757429/250000000000), (-1), (-300561657/25000000000), (-150280827/12500000000)]
  bw_check w1 [(664862434383/1000000000000), (664862434383/500000000000), (-1), (-5102189067/12500000000), (-1632700501/4000000000)]
  bw_check v1 [(335137565617/1000000000000), (335137565617/250000000000), (-2), (-10932141879/10000000000), (-109321418769/100000000000)]
  bw_check w2 [(207390952657/250000000000), (207390952657/125000000000), (-1), (-9342762287/50000000000), (-18685524563/100000000000)]
  bw_check v2 [(42609047343/250000000000), (42609047343/31250000000), (-3), (-11058714427/6250000000), (-176939430801/100000000000)]
  bw_check w3 [(973012918289/1000000000000), (973012918289/500000000000), (-1), (-2735792017/100000000000), (-547158401/20000000000)]
  bw_check v3 [(26987081711/1000000000000), (26987081711/15625000000), (-6), (-361239698287/100000000000), (-180619849113/50000000000)]
  have hA : (810878493067/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-113023/25600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1239694824221/2000000000000)) (v := (207390952657/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(82568774473907781/51200000000000000), (82568774473907781/51200000000000000), 0, (119473011/250000000), (47789204401/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(83339864654573243/51200000000000000), (83339864654573243/51200000000000000), 0, (48718746993/100000000000), (24359373497/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(82728050725548357/51200000000000000), (82728050725548357/51200000000000000), 0, (47981919899/100000000000), (479819199/1000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(83499140906213819/51200000000000000), (83499140906213819/51200000000000000), 0, (48909681121/100000000000), (24454840561/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_6 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-14089/3200) (-27867/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(6194281529/500000000000),(84116725347/125000000000),(834655015079/1000000000000),(19479072139/20000000000)]
  bw_check w0 [(6194281529/500000000000), (6194281529/3906250000), (-7), (-43909815663/10000000000), (-439098156559/100000000000)]
  bw_check v0 [(493805718471/500000000000), (493805718471/250000000000), (-1), (-311648527/25000000000), (-77912131/6250000000)]
  bw_check w1 [(84116725347/125000000000), (84116725347/62500000000), (-1), (-19805415781/50000000000), (-39610831551/100000000000)]
  bw_check v1 [(40883274653/125000000000), (40883274653/31250000000), (-2), (-55879634533/50000000000), (-22351853809/20000000000)]
  bw_check w2 [(834655015079/1000000000000), (834655015079/500000000000), (-1), (-9036839757/50000000000), (-18073679503/100000000000)]
  bw_check v2 [(165344984921/1000000000000), (165344984921/125000000000), (-3), (-89986058511/50000000000), (-179972116991/100000000000)]
  bw_check w3 [(19479072139/20000000000), (19479072139/10000000000), (-1), (-2639160799/100000000000), (-2639160787/100000000000)]
  bw_check v3 [(520927861/20000000000), (520927861/312500000), (-6), (-364787598319/100000000000), (-182393799129/50000000000)]
  have hA : (1644413946079/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-11209/2560)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2493930987863/4000000000000)) (v := (834655015079/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(83338254620571823/51200000000000000), (83338254620571823/51200000000000000), 0, (9743363017/20000000000), (24358407543/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(84889479695022609/51200000000000000), (84889479695022609/51200000000000000), 0, (50561063951/100000000000), (3160066497/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(83498508383466991/51200000000000000), (83498508383466991/51200000000000000), 0, (24454461799/50000000000), (48908923599/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(85049733457917777/51200000000000000), (85049733457917777/51200000000000000), 0, (12687416321/25000000000), (10149933057/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_7 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-27867/6400) (-6889/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(2599483749/200000000000),(1367075587/2000000000),(841252655167/1000000000000),(121894793559/125000000000)]
  bw_check w0 [(2599483749/200000000000), (2599483749/1562500000), (-7), (-10857511249/2500000000), (-434300449889/100000000000)]
  bw_check v0 [(197400516251/200000000000), (197400516251/100000000000), (-1), (-654131217/50000000000), (-654131211/50000000000)]
  bw_check w1 [(1367075587/2000000000), (1367075587/1000000000), (-1), (-4755916629/12500000000), (-38047333021/100000000000)]
  bw_check v1 [(632924413/2000000000), (632924413/500000000), (-2), (-1797736649/1562500000), (-23011029103/20000000000)]
  bw_check w2 [(841252655167/1000000000000), (841252655167/500000000000), (-1), (-8643162093/50000000000), (-691452967/4000000000)]
  bw_check v2 [(158747344833/1000000000000), (158747344833/125000000000), (-3), (-92022068347/50000000000), (-184044136663/100000000000)]
  bw_check w3 [(121894793559/125000000000), (121894793559/62500000000), (-1), (-2515541253/100000000000), (-2515541241/100000000000)]
  bw_check v3 [(3105206441/125000000000), (3105206441/1953125000), (-6), (-184761676887/50000000000), (-369523353713/100000000000)]
  have hA : (334965449177/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-55423/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (628236553971/1000000000000)) (v := (841252655167/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(21222217115319011/12800000000000000), (21222217115319011/12800000000000000), 0, (25280171957/50000000000), (10112068783/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(21612980251888973/12800000000000000), (21612980251888973/12800000000000000), 0, (26192445043/50000000000), (52384890087/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(21262597242767027/12800000000000000), (21262597242767027/12800000000000000), 0, (25375218011/50000000000), (50750436023/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(21653360379336989/12800000000000000), (21653360379336989/12800000000000000), 0, (5257154853/10000000000), (52571548531/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_8 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-6889/1600) (-13467/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(13966465223/1000000000000),(699090100429/1000000000000),(850746595643/1000000000000),(244216063029/250000000000)]
  bw_check w0 [(13966465223/1000000000000), (13966465223/7812500000), (-7), (-427109616429/100000000000), (-213554808179/50000000000)]
  bw_check v0 [(986033534777/1000000000000), (986033534777/500000000000), (-1), (-1406491407/100000000000), (-281298279/20000000000)]
  bw_check w1 [(699090100429/1000000000000), (699090100429/500000000000), (-1), (-17898782303/50000000000), (-7159512919/20000000000)]
  bw_check v1 [(300909899571/1000000000000), (300909899571/250000000000), (-2), (-12009443961/10000000000), (-120094439589/100000000000)]
  bw_check w2 [(850746595643/1000000000000), (850746595643/500000000000), (-1), (-646563869/4000000000), (-8082048357/50000000000)]
  bw_check v2 [(149253404357/1000000000000), (149253404357/125000000000), (-3), (-190210971733/100000000000), (-95105485851/50000000000)]
  bw_check w3 [(244216063029/250000000000), (244216063029/125000000000), (-1), (-1170379011/50000000000), (-234075801/10000000000)]
  bw_check v3 [(5783936971/250000000000), (5783936971/3906250000), (-6), (-94159408261/25000000000), (-376637632983/100000000000)]
  have hA : (1720873839273/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5449/1280)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2540667413411/4000000000000)) (v := (850746595643/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(8644677376645423/5120000000000000), (8644677376645423/5120000000000000), 0, (52378936031/100000000000), (1636841751/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(44803682014368757/25600000000000000), (44803682014368757/25600000000000000), 0, (55969797237/100000000000), (27984898619/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(43305058556408843/25600000000000000), (43305058556408843/25600000000000000), 0, (6570963781/12500000000), (52567710249/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(8977070737510097/5120000000000000), (8977070737510097/5120000000000000), 0, (11230383831/20000000000), (14037979789/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_9 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-13467/3200) (-3289/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(15370070047/1000000000000),(179782804527/250000000000),(431335640189/500000000000),(978961871271/1000000000000)]
  bw_check w0 [(15370070047/1000000000000), (15370070047/7812500000), (-7), (-208766658217/50000000000), (-208766658181/50000000000)]
  bw_check v0 [(984629929953/1000000000000), (984629929953/500000000000), (-1), (-48404419/3125000000), (-387235349/25000000000)]
  bw_check w1 [(179782804527/250000000000), (179782804527/125000000000), (-1), (-32971143711/100000000000), (-329711437/1000000000)]
  bw_check v1 [(70217195473/250000000000), (70217195473/62500000000), (-2), (-25397353743/20000000000), (-63493384347/50000000000)]
  bw_check w2 [(431335640189/500000000000), (431335640189/250000000000), (-1), (-14772156389/100000000000), (-7386078189/50000000000)]
  bw_check v2 [(68664359811/500000000000), (68664359811/62500000000), (-3), (-99268890699/50000000000), (-198537781367/100000000000)]
  bw_check w3 [(978961871271/1000000000000), (978961871271/500000000000), (-1), (-1063129193/50000000000), (-1063129187/50000000000)]
  bw_check v3 [(21038128729/1000000000000), (21038128729/15625000000), (-6), (-77228376681/20000000000), (-24133867709/6250000000)]
  have hA : (1783038437109/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-26623/6400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (644033609951/1000000000000)) (v := (431335640189/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(11200799489438303/6400000000000000), (11200799489438303/6400000000000000), 0, (55968716837/100000000000), (27984358419/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(464055535793113/256000000000000), (464055535793113/256000000000000), 0, (59482678979/100000000000), (2974133949/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(89772028801339/51200000000000), (89772028801339/51200000000000), 0, (28076695573/50000000000), (56153391147/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(11622092505556897/6400000000000000), (11622092505556897/6400000000000000), 0, (59660982277/100000000000), (29830491139/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_10 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-3289/800) (-6267/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(1773950447/100000000000),(186903988681/250000000000),(879047124853/1000000000000),(6136023233/6250000000)]
  bw_check w0 [(1773950447/100000000000), (1773950447/1562500000), (-6), (-201598061783/50000000000), (-80639224701/20000000000)]
  bw_check v0 [(98226049553/100000000000), (98226049553/50000000000), (-1), (-357974709/20000000000), (-1789873533/100000000000)]
  bw_check w1 [(186903988681/250000000000), (186903988681/125000000000), (-1), (-14543293121/50000000000), (-29086586231/100000000000)]
  bw_check v1 [(63096011319/250000000000), (63096011319/62500000000), (-2), (-68840168123/50000000000), (-5507213449/4000000000)]
  bw_check w2 [(879047124853/1000000000000), (879047124853/500000000000), (-1), (-12891677089/100000000000), (-6445838539/50000000000)]
  bw_check v2 [(120952875147/1000000000000), (120952875147/62500000000), (-4), (-211235427101/100000000000), (-211235427059/100000000000)]
  bw_check w3 [(6136023233/6250000000), (6136023233/3125000000), (-1), (-1840461339/100000000000), (-1840461327/100000000000)]
  bw_check v3 [(113976767/6250000000), (113976767/97656250), (-6), (-2502713821/625000000), (-400434211299/100000000000)]
  have hA : (187784962041/100000000000) ≤ Lomax.avg (fun i ↦ p i*((-2569/640)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2626166301327/4000000000000)) (v := (879047124853/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(23198640290538831/12800000000000000), (23198640290538831/12800000000000000), 0, (29732424893/50000000000), (59464849787/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(993284629198569/512000000000000), (993284629198569/512000000000000), 0, (33134631679/50000000000), (25886431/39062500)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(929633382101271/512000000000000), (929633382101271/512000000000000), 0, (59646567059/100000000000), (2982328353/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(24874309991957169/12800000000000000), (24874309991957169/12800000000000000), 0, (66439037271/100000000000), (66439037273/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_11 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-6267/1600) (-1489/400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10731926111/500000000000),(391251483071/500000000000),(898239296767/1000000000000),(492468323641/500000000000)]
  bw_check w0 [(10731926111/500000000000), (10731926111/7812500000), (-6), (-76827701021/20000000000), (-96034626261/25000000000)]
  bw_check v0 [(489268073889/500000000000), (489268073889/250000000000), (-1), (-542438771/25000000000), (-33902423/1562500000)]
  bw_check w1 [(391251483071/500000000000), (391251483071/250000000000), (-1), (-12262878301/50000000000), (-24525756591/100000000000)]
  bw_check v1 [(108748516929/500000000000), (108748516929/62500000000), (-3), (-152557006611/100000000000), (-7627850329/5000000000)]
  bw_check w2 [(898239296767/1000000000000), (898239296767/500000000000), (-1), (-2682969219/25000000000), (-20960697/195312500)]
  bw_check v2 [(101760703233/1000000000000), (101760703233/62500000000), (-4), (-28564140861/12500000000), (-228513126847/100000000000)]
  bw_check w3 [(492468323641/500000000000), (492468323641/250000000000), (-1), (-75889787/5000000000), (-94862233/6250000000)]
  bw_check v3 [(7531676359/500000000000), (7531676359/3906250000), (-7), (-104887261441/25000000000), (-104887261423/25000000000)]
  have hA : (250871541953/125000000000) ≤ Lomax.avg (fun i ↦ p i*((-12223/3200)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2687142762413/4000000000000)) (v := (898239296767/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(24831986753754349/12800000000000000), (24831986753754349/12800000000000000), 0, (16567185991/25000000000), (13253748793/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(5300677910395047/2560000000000000), (5300677910395047/5120000000000000), 1, (2274460817/3125000000), (14556549231/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4975020447999833/2560000000000000), (4975020447999833/2560000000000000), 0, (33221111113/50000000000), (16610555557/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(26546505038220051/12800000000000000), (26546505038220051/25600000000000000), 1, (14589058621/20000000000), (18236323279/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_12 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1489/400) (-2667/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(28522496093/1000000000000),(207012685021/250000000000),(921966811721/1000000000000),(98870320351/100000000000)]
  bw_check w0 [(28522496093/1000000000000), (28522496093/15625000000), (-6), (-11115819271/3125000000), (-355706216611/100000000000)]
  bw_check v0 [(971477503907/1000000000000), (971477503907/500000000000), (-1), (-723429163/25000000000), (-18085729/625000000)]
  bw_check w1 [(207012685021/250000000000), (207012685021/125000000000), (-1), (-9434042311/50000000000), (-18868084611/100000000000)]
  bw_check v1 [(42987314979/250000000000), (42987314979/31250000000), (-3), (-17605558463/10000000000), (-176055584599/100000000000)]
  bw_check w2 [(921966811721/1000000000000), (921966811721/500000000000), (-1), (-1015575651/12500000000), (-8124605197/100000000000)]
  bw_check v2 [(78033188279/1000000000000), (78033188279/62500000000), (-4), (-12753105261/5000000000), (-255062105179/100000000000)]
  bw_check w3 [(98870320351/100000000000), (98870320351/50000000000), (-1), (-1136109001/100000000000), (-284027247/25000000000)]
  bw_check v3 [(1129679649/100000000000), (1129679649/781250000), (-7), (-22416180451/5000000000), (-448323608949/100000000000)]
  have hA : (1102918769289/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-1129/320)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (172952703213/250000000000)) (v := (921966811721/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(662284199698533/320000000000000), (662284199698533/640000000000000), 1, (72737377263/100000000000), (36368688637/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(3741727324086609/1600000000000000), (3741727324086609/3200000000000000), 1, (42477186343/50000000000), (84954372697/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3316952799362991/1600000000000000), (3316952799362991/3200000000000000), 1, (4556518129/6250000000), (2916171603/4000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(749451824991387/320000000000000), (749451824991387/640000000000000), 1, (42551052171/50000000000), (85102104353/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_13 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-2667/800) (-589/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(41511980137/1000000000000),(876600575853/1000000000000),(236434289481/250000000000),(1550490457/1562500000)]
  bw_check w0 [(41511980137/1000000000000), (41511980137/31250000000), (-5), (-318177321561/100000000000), (-31817732151/10000000000)]
  bw_check v0 [(958488019863/1000000000000), (958488019863/500000000000), (-1), (-2119910773/50000000000), (-2119910767/50000000000)]
  bw_check w1 [(876600575853/1000000000000), (876600575853/500000000000), (-1), (-13170383413/100000000000), (-6585191701/50000000000)]
  bw_check v1 [(123399424147/1000000000000), (123399424147/62500000000), (-4), (-6538527607/3125000000), (-104616441691/50000000000)]
  bw_check w2 [(236434289481/250000000000), (236434289481/125000000000), (-1), (-5579059433/100000000000), (-5579059421/100000000000)]
  bw_check v2 [(13565710519/250000000000), (13565710519/7812500000), (-5), (-291391559449/100000000000), (-145695779699/50000000000)]
  bw_check w3 [(1550490457/1562500000), (1550490457/781250000), (-1), (-48223737/6250000000), (-771579779/100000000000)]
  bw_check v3 [(12009543/1562500000), (96076344/48828125), (-8), (-486834079819/100000000000), (-486834079737/100000000000)]
  have hA : (2479245860327/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5023/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1428081803197/2000000000000)) (v := (236434289481/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(7483778889304589/3200000000000000), (7483778889304589/6400000000000000), 1, (16991741073/20000000000), (2654959543/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(8372045770893123/3200000000000000), (8372045770893123/6400000000000000), 1, (12021843273/12500000000), (19234949239/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(7495127735199677/3200000000000000), (7495127735199677/6400000000000000), 1, (42555118213/50000000000), (85110236437/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(8383394616788211/3200000000000000), (8383394616788211/6400000000000000), 1, (96310210813/100000000000), (12038776353/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_14 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-589/200) (-409/160), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(2402054489/40000000000),(91288453641/100000000000),(962560657683/1000000000000),(198955325551/200000000000)]
  bw_check w0 [(2402054489/40000000000), (2402054489/1250000000), (-5), (-281255504607/100000000000), (-70313876139/25000000000)]
  bw_check v0 [(37597945511/40000000000), (37597945511/20000000000), (-1), (-387062787/6250000000), (-6193004581/100000000000)]
  bw_check w1 [(91288453641/100000000000), (91288453641/50000000000), (-1), (-9114587257/100000000000), (-4557293623/50000000000)]
  bw_check v1 [(8711546359/100000000000), (8711546359/6250000000), (-4), (-24405208727/10000000000), (-244052087229/100000000000)]
  bw_check w2 [(962560657683/1000000000000), (962560657683/500000000000), (-1), (-953954847/25000000000), (-238488711/6250000000)]
  bw_check v2 [(37439342317/1000000000000), (37439342317/31250000000), (-5), (-65700663881/20000000000), (-164251659677/50000000000)]
  bw_check w3 [(198955325551/200000000000), (198955325551/100000000000), (-1), (-523706179/100000000000), (-261853083/50000000000)]
  bw_check v3 [(1044674449/200000000000), (1044674449/781250000), (-8), (-105092241241/20000000000), (-131365301531/25000000000)]
  have hA : (690131010853/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-4401/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2930273184073/4000000000000)) (v := (962560657683/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(16744488189697901/6400000000000000), (16744488189697901/12800000000000000), 1, (96177115039/100000000000), (1923542301/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(18567118110191307/6400000000000000), (18567118110191307/12800000000000000), 1, (106509418227/100000000000), (53254709119/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(16767589645482293/6400000000000000), (16767589645482293/12800000000000000), 1, (96314984493/100000000000), (12039373063/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(18590219565975699/6400000000000000), (18590219565975699/12800000000000000), 1, (106633762221/100000000000), (13329220279/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_15 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-409/160) (-867/400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10765812633/125000000000),(469619590251/500000000000),(121788741499/125000000000),(498226544537/500000000000)]
  bw_check w0 [(10765812633/125000000000), (10765812633/7812500000), (-4), (-245193812107/100000000000), (-122596906033/50000000000)]
  bw_check v0 [(114234187367/125000000000), (114234187367/62500000000), (-1), (-4503156047/50000000000), (-9006312083/100000000000)]
  bw_check w1 [(469619590251/500000000000), (469619590251/250000000000), (-1), (-6268511393/100000000000), (-3134255691/50000000000)]
  bw_check v1 [(30380409749/500000000000), (30380409749/15625000000), (-5), (-280081011409/100000000000), (-280081011357/100000000000)]
  bw_check w2 [(121788741499/125000000000), (121788741499/62500000000), (-1), (-2602582067/100000000000), (-520516411/20000000000)]
  bw_check v2 [(3211258501/125000000000), (3211258501/1953125000), (-6), (-73233016417/20000000000), (-45770635253/12500000000)]
  bw_check w3 [(498226544537/500000000000), (498226544537/250000000000), (-1), (-355321617/100000000000), (-88830401/25000000000)]
  bw_check v3 [(1773455463/500000000000), (1773455463/976562500), (-9), (-141041955409/25000000000), (-112833564309/20000000000)]
  have hA : (15242752839/5000000000) ≤ Lomax.avg (fun i ↦ p i*((-3779/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (374516087829/500000000000)) (v := (121788741499/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(2320904486027193/800000000000000), (2320904486027193/1600000000000000), 1, (53255026281/50000000000), (106510052573/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(2553853492656831/800000000000000), (2553853492656831/1600000000000000), 1, (58037347167/50000000000), (23214938869/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2323827415823169/800000000000000), (2323827415823169/1600000000000000), 1, (106635912579/100000000000), (10663591259/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2556776422452807/800000000000000), (2556776422452807/1600000000000000), 1, (116189080629/100000000000), (363090877/312500000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_16 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-867/400) (-1423/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(61026813471/500000000000),(957987800373/1000000000000),(122804912263/125000000000),(498796392879/500000000000)]
  bw_check w0 [(61026813471/500000000000), (61026813471/31250000000), (-4), (-21032947659/10000000000), (-52582369137/25000000000)]
  bw_check v0 [(438973186529/500000000000), (438973186529/250000000000), (-1), (-6508488289/50000000000), (-13016976567/100000000000)]
  bw_check w1 [(957987800373/1000000000000), (957987800373/500000000000), (-1), (-4292023561/100000000000), (-85840471/2000000000)]
  bw_check v1 [(42012199627/1000000000000), (42012199627/31250000000), (-5), (-316979523577/100000000000), (-158489761763/50000000000)]
  bw_check w2 [(122804912263/125000000000), (122804912263/62500000000), (-1), (-1771672029/100000000000), (-1771672017/100000000000)]
  bw_check v2 [(2195087737/125000000000), (2195087737/1953125000), (-6), (-101052293013/25000000000), (-404209171991/100000000000)]
  bw_check w3 [(498796392879/500000000000), (498796392879/250000000000), (-1), (-241011629/100000000000), (-48202323/20000000000)]
  bw_check v3 [(1203607121/500000000000), (1203607121/976562500), (-9), (-602928511661/100000000000), (-60292851157/10000000000)]
  have hA : (1671417729681/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-3157/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3060073511177/4000000000000)) (v := (122804912263/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(4086134961272701/1280000000000000), (4086134961272701/2560000000000000), 1, (58036972401/50000000000), (116073944813/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(22334040530315599/6400000000000000), (22334040530315599/12800000000000000), 1, (124981400533/100000000000), (3905668767/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(20454253349518001/6400000000000000), (20454253349518001/12800000000000000), 1, (58094642909/50000000000), (116189285829/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(4471523814694019/1280000000000000), (4471523814694019/2560000000000000), 1, (31271729267/25000000000), (125086917079/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_17 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1423/800) (-507/320), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(156888678969/1000000000000),(484137905107/500000000000),(197364391141/200000000000),(249550121493/250000000000)]
  bw_check w0 [(156888678969/1000000000000), (156888678969/125000000000), (-3), (-185221877641/100000000000), (-18522187761/10000000000)]
  bw_check v0 [(843111321031/1000000000000), (843111321031/500000000000), (-1), (-17065627633/100000000000), (-8532813811/50000000000)]
  bw_check w1 [(484137905107/500000000000), (484137905107/250000000000), (-1), (-3223830443/100000000000), (-3223830431/100000000000)]
  bw_check v1 [(15862094893/500000000000), (15862094893/15625000000), (-5), (-345067580457/100000000000), (-172533790203/50000000000)]
  bw_check w2 [(197364391141/200000000000), (197364391141/100000000000), (-1), (-663282261/50000000000), (-132656451/10000000000)]
  bw_check v2 [(2635608859/200000000000), (2635608859/1562500000), (-7), (-8658406291/2000000000), (-432920314479/100000000000)]
  bw_check w3 [(249550121493/250000000000), (249550121493/125000000000), (-1), (-90056757/50000000000), (-180113501/100000000000)]
  bw_check v3 [(449878507/250000000000), (449878507/244140625), (-10), (-316011931769/50000000000), (-632023863437/100000000000)]
  have hA : (55745210393/15625000000) ≤ Lomax.avg (fun i ↦ p i*((-5381/3200)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (155509346543/200000000000)) (v := (197364391141/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(2233776224575561/640000000000000), (2233776224575561/1280000000000000), 1, (62499031507/50000000000), (4999922521/4000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(2330503038125307/640000000000000), (2330503038125307/1280000000000000), 1, (129237124303/100000000000), (64618562157/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2236144597269253/640000000000000), (2236144597269253/1280000000000000), 1, (3127600809/2500000000), (125104032371/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2332871410818999/640000000000000), (2332871410818999/1280000000000000), 1, (16167337207/12500000000), (129338697667/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_18 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-507/320) (-4759/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(44287348501/250000000000),(486230392341/500000000000),(494294600841/500000000000),(998444216101/1000000000000)]
  bw_check w0 [(44287348501/250000000000), (44287348501/31250000000), (-3), (-173076186861/100000000000), (-17307618683/10000000000)]
  bw_check v0 [(205712651499/250000000000), (205712651499/125000000000), (-1), (-19498061853/100000000000), (-9749030921/50000000000)]
  bw_check w1 [(486230392341/500000000000), (486230392341/250000000000), (-1), (-1396276429/50000000000), (-1396276423/50000000000)]
  bw_check v1 [(13769607659/500000000000), (13769607659/7812500000), (-6), (-179607213939/50000000000), (-359214427817/100000000000)]
  bw_check w2 [(494294600841/500000000000), (494294600841/250000000000), (-1), (-229528021/20000000000), (-1147640093/100000000000)]
  bw_check v2 [(5705399159/500000000000), (5705399159/3906250000), (-7), (-111829878783/25000000000), (-447319515061/100000000000)]
  bw_check w3 [(998444216101/1000000000000), (998444216101/500000000000), (-1), (-155699543/100000000000), (-15569953/10000000000)]
  bw_check v3 [(1555783899/1000000000000), (1555783899/976562500), (-10), (-646577574567/100000000000), (-323288787233/50000000000)]
  have hA : (3681523948269/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-9829/6400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3136643596469/4000000000000)) (v := (494294600841/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(18644812927100761/5120000000000000), (18644812927100761/10240000000000000), 1, (64620677053/50000000000), (129241354117/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(95175056952507523/25600000000000000), (95175056952507523/51200000000000000), 1, (4103517341/3125000000), (131312554923/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(93318969198865277/25600000000000000), (93318969198865277/51200000000000000), 1, (129343104967/100000000000), (64671552489/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(19053992303173799/5120000000000000), (19053992303173799/10240000000000000), 1, (65706110511/50000000000), (131412221033/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_1_19 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-4759/3200) (-139/100), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(191763208893/1000000000000),(243736852099/250000000000),(494817524657/500000000000),(998588100259/1000000000000)]
  bw_check w0 [(191763208893/1000000000000), (191763208893/125000000000), (-3), (-82574697761/50000000000), (-165149395491/100000000000)]
  bw_check v0 [(808236791107/1000000000000), (808236791107/500000000000), (-1), (-10645010257/50000000000), (-21290020503/100000000000)]
  bw_check w1 [(243736852099/250000000000), (243736852099/125000000000), (-1), (-2537174959/100000000000), (-2537174947/100000000000)]
  bw_check v1 [(6263147901/250000000000), (6263147901/3906250000), (-6), (-18433889999/5000000000), (-368677799919/100000000000)]
  bw_check w2 [(494817524657/500000000000), (494817524657/250000000000), (-1), (-260476023/25000000000), (-1041904079/100000000000)]
  bw_check v2 [(5182475343/500000000000), (5182475343/3906250000), (-7), (-456932529113/100000000000), (-228466264521/50000000000)]
  bw_check w3 [(998588100259/1000000000000), (998588100259/500000000000), (-1), (-70644873/50000000000), (-35322433/25000000000)]
  bw_check v3 [(1411899741/1000000000000), (1411899741/976562500), (-10), (-32814095739/5000000000), (-656281914679/100000000000)]
  have hA : (3757955660643/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-9207/6400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1577466883431/2000000000000)) (v := (494817524657/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(47587489014299823/12800000000000000), (47587489014299823/25600000000000000), 1, (131312471987/100000000000), (65656235999/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(9713734683158781/2560000000000000), (9713734683158781/5120000000000000), 1, (4167292413/3125000000), (33338339307/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9526998299333379/2560000000000000), (9526998299333379/5120000000000000), 1, (65706121783/50000000000), (131412243577/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(48616175898160977/12800000000000000), (48616175898160977/25600000000000000), 1, (26690222839/20000000000), (66725557103/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_0 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-33/25) (-1603/1280), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(108250732739/500000000000),(978412736733/1000000000000),(495543662047/500000000000),(124848433023/125000000000)]
  bw_check w0 [(108250732739/500000000000), (108250732739/62500000000), (-3), (-76507898137/50000000000), (-153015796243/100000000000)]
  bw_check v0 [(391749267261/500000000000), (391749267261/250000000000), (-1), (-12199304383/50000000000), (-4879721751/20000000000)]
  bw_check w1 [(978412736733/1000000000000), (978412736733/500000000000), (-1), (-1091183841/50000000000), (-218236767/10000000000)]
  bw_check v1 [(21587263267/1000000000000), (21587263267/15625000000), (-6), (-191782590101/50000000000), (-383565180141/100000000000)]
  bw_check w2 [(495543662047/500000000000), (495543662047/250000000000), (-1), (-895263143/100000000000), (-89526313/10000000000)]
  bw_check v2 [(4456337953/500000000000), (4456337953/3906250000), (-7), (-59003509459/12500000000), (-472028075601/100000000000)]
  bw_check w3 [(124848433023/125000000000), (124848433023/62500000000), (-1), (-60663579/50000000000), (-24265429/20000000000)]
  bw_check v3 [(151566977/125000000000), (303133954/244140625), (-10), (-671504139703/100000000000), (-335752069801/50000000000)]
  have hA : (3878740010491/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-16463/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3184788990489/4000000000000)) (v := (495543662047/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(197117330521144439/51200000000000000), (197117330521144439/102400000000000000), 1, (67402980287/50000000000), (26961192117/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(199875357786907913/51200000000000000), (199875357786907913/102400000000000000), 1, (136195442909/100000000000), (68097721461/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(197307619287370487/51200000000000000), (197307619287370487/102400000000000000), 1, (26980489959/20000000000), (134902449807/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(200065646553133961/51200000000000000), (200065646553133961/102400000000000000), 1, (27258120267/20000000000), (136290601347/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_1 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1603/1280) (-3791/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(228197778489/1000000000000),(30618637739/31250000000),(991665516931/1000000000000),(998866696343/1000000000000)]
  bw_check w0 [(228197778489/1000000000000), (228197778489/125000000000), (-3), (-73877128833/50000000000), (-29550851527/20000000000)]
  bw_check v0 [(771802221511/1000000000000), (771802221511/500000000000), (-1), (-12951347579/50000000000), (-25902695147/100000000000)]
  bw_check w1 [(30618637739/31250000000), (30618637739/15625000000), (-1), (-255130953/12500000000), (-510261903/25000000000)]
  bw_check v1 [(631362261/31250000000), (631362261/488281250), (-6), (-195094742571/50000000000), (-390189485081/100000000000)]
  bw_check w2 [(991665516931/1000000000000), (991665516931/500000000000), (-1), (-836940911/100000000000), (-836940899/100000000000)]
  bw_check v2 [(8334483069/1000000000000), (8334483069/7812500000), (-7), (-47873537843/10000000000), (-478735378359/100000000000)]
  bw_check w3 [(998866696343/1000000000000), (998866696343/500000000000), (-1), (-56697319/50000000000), (-1771791/1562500000)]
  bw_check v3 [(1133303657/1000000000000), (1133303657/976562500), (-10), (-339130916089/50000000000), (-678261832077/100000000000)]
  have hA : (786544695389/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-15597/12800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3198526399411/4000000000000)) (v := (991665516931/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(199875280199013661/51200000000000000), (199875280199013661/102400000000000000), 1, (136195404091/100000000000), (136195404103/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(202645204060903587/51200000000000000), (202645204060903587/102400000000000000), 1, (1074779027/781250000), (137571715469/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(200065679978264413/51200000000000000), (200065679978264413/102400000000000000), 1, (68145309021/50000000000), (68145309027/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(202835603840154339/51200000000000000), (202835603840154339/102400000000000000), 1, (68832814277/50000000000), (137665628567/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_2 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-3791/3200) (-1679/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(61640592831/250000000000),(12271381119/12500000000),(198492754447/200000000000),(998975953477/1000000000000)]
  bw_check w0 [(61640592831/250000000000), (61640592831/31250000000), (-3), (-28002805799/20000000000), (-70007014481/50000000000)]
  bw_check v0 [(188359407169/250000000000), (188359407169/125000000000), (-1), (-28310903987/100000000000), (-3538862997/12500000000)]
  bw_check w1 [(12271381119/12500000000), (12271381119/6250000000), (-1), (-1845883133/100000000000), (-1845883121/100000000000)]
  bw_check v1 [(228618881/12500000000), (228618881/195312500), (-6), (-400142758153/100000000000), (-100035689523/25000000000)]
  bw_check w2 [(198492754447/200000000000), (198492754447/100000000000), (-1), (-378238433/50000000000), (-756476853/100000000000)]
  bw_check v2 [(1507245553/200000000000), (1507245553/781250000), (-8), (-48880335189/10000000000), (-1909388093/390625000)]
  bw_check w3 [(998975953477/1000000000000), (998975953477/500000000000), (-1), (-51228563/50000000000), (-102457113/100000000000)]
  bw_check v3 [(1024046523/1000000000000), (1024046523/976562500), (-10), (-688399332119/100000000000), (-344199666009/50000000000)]
  have hA : (2007070432573/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-7149/6400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (804928146639/1000000000000)) (v := (198492754447/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(25330058084172893/6400000000000000), (25330058084172893/12800000000000000), 1, (34392344167/25000000000), (3439234417/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(26027125859162267/6400000000000000), (26027125859162267/25600000000000000), 2, (70142065297/50000000000), (28056826123/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(25353877214706533/6400000000000000), (25353877214706533/12800000000000000), 1, (34415841881/25000000000), (8603960471/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(26050944989695907/6400000000000000), (26050944989695907/25600000000000000), 2, (28075121061/20000000000), (70187802663/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_3 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-1679/1600) (-623/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(143084621979/500000000000),(985019875057/1000000000000),(39753584829/40000000000),(999163909703/1000000000000)]
  bw_check w0 [(143084621979/500000000000), (143084621979/125000000000), (-2), (-62558594059/50000000000), (-125117188097/100000000000)]
  bw_check v0 [(356915378021/500000000000), (356915378021/250000000000), (-1), (-16855469057/50000000000), (-33710938103/100000000000)]
  bw_check w1 [(985019875057/1000000000000), (985019875057/500000000000), (-1), (-754673017/50000000000), (-1509346021/100000000000)]
  bw_check v1 [(14980124943/1000000000000), (14980124943/7812500000), (-7), (-52512887007/12500000000), (-26256443499/6250000000)]
  bw_check w2 [(39753584829/40000000000), (39753584829/20000000000), (-1), (-24717731/4000000000), (-308971631/50000000000)]
  bw_check v2 [(246415171/40000000000), (246415171/156250000), (-8), (-63620211663/12500000000), (-508961693223/100000000000)]
  bw_check w3 [(999163909703/1000000000000), (999163909703/500000000000), (-1), (-41822003/50000000000), (-83643993/100000000000)]
  bw_check v3 [(836090297/1000000000000), (836090297/488281250), (-11), (-708677394039/100000000000), (-88584674241/12500000000)]
  have hA : (4178632803441/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-117/128)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3264192649443/4000000000000)) (v := (39753584829/160000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(52049252315938581/12800000000000000), (52049252315938581/51200000000000000), 2, (70137262959/50000000000), (140274525939/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(54876043150356219/12800000000000000), (54876043150356219/51200000000000000), 2, (72781585487/50000000000), (29112634199/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(52096956617733381/12800000000000000), (52096956617733381/51200000000000000), 2, (8772883511/6250000000), (140366136197/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(54923747452151019/12800000000000000), (54923747452151019/51200000000000000), 2, (145650064227/100000000000), (18206258031/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_4 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-623/800) (-19/80), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(75126634411/200000000000),(494983912427/500000000000),(19917731307/20000000000),(499721357127/500000000000)]
  bw_check w0 [(75126634411/200000000000), (75126634411/50000000000), (-2), (-97914221813/100000000000), (-3059819431/3125000000)]
  bw_check v0 [(124873365589/200000000000), (124873365589/100000000000), (-1), (-47101721809/100000000000), (-23550860899/50000000000)]
  bw_check w1 [(494983912427/500000000000), (494983912427/250000000000), (-1), (-1008283657/100000000000), (-201656729/20000000000)]
  bw_check v1 [(5016087573/500000000000), (5016087573/3906250000), (-7), (-89881989/19531250), (-460195783609/100000000000)]
  bw_check w2 [(19917731307/20000000000), (19917731307/10000000000), (-1), (-206095907/50000000000), (-412191801/100000000000)]
  bw_check v2 [(82268693/20000000000), (82268693/78125000), (-8), (-137337422963/25000000000), (-549349691771/100000000000)]
  bw_check w3 [(499721357127/500000000000), (499721357127/250000000000), (-1), (-55744113/100000000000), (-557441/1000000000)]
  bw_check v3 [(278642873/500000000000), (278642873/244140625), (-11), (-149848648821/20000000000), (-374621621997/50000000000)]
  have hA : (4514726103353/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-813/1600)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3360930276513/4000000000000)) (v := (19917731307/80000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(27427013612944871/6400000000000000), (27427013612944871/25600000000000000), 2, (145523043551/100000000000), (36380760893/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(30337579232405129/6400000000000000), (30337579232405129/25600000000000000), 2, (77804459613/50000000000), (155608919247/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(27450914890513271/6400000000000000), (27450914890513271/25600000000000000), 2, (232976241/160000000), (72805075323/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(30361480509973529/6400000000000000), (30361480509973529/25600000000000000), 2, (778438363/500000000), (155687672621/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_5 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-19/80) (169/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(71919872321/125000000000),(995520480901/1000000000000),(62385584163/62500000000),(19995049493/20000000000)]
  bw_check w0 [(71919872321/125000000000), (71919872321/62500000000), (-1), (-6909514031/12500000000), (-55276112237/100000000000)]
  bw_check v0 [(53080127679/125000000000), (53080127679/31250000000), (-2), (-21412778063/25000000000), (-85651112231/100000000000)]
  bw_check w1 [(995520480901/1000000000000), (995520480901/500000000000), (-1), (-17958329/4000000000), (-112239553/25000000000)]
  bw_check v1 [(4479519099/1000000000000), (4479519099/3906250000), (-8), (-270411979131/50000000000), (-540823958181/100000000000)]
  bw_check w2 [(62385584163/62500000000), (62385584163/31250000000), (-1), (-183233113/100000000000), (-1832331/1000000000)]
  bw_check v2 [(114415837/62500000000), (457663348/244140625), (-10), (-126061646629/20000000000), (-157577058261/25000000000)]
  bw_check w3 [(19995049493/20000000000), (19995049493/10000000000), (-1), (-6188901/25000000000), (-2475559/10000000000)]
  bw_check v3 [(4950507/20000000000), (9901014/9765625), (-12), (-25949992367/3125000000), (-830399755623/100000000000)]
  have hA : (32612235299/6250000000) ≤ Lomax.avg (fun i ↦ p i*((243/800)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3568801280727/4000000000000)) (v := (62385584163/250000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(15146184502453561/3200000000000000), (15146184502453561/12800000000000000), 2, (38864946057/25000000000), (155459784249/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(18236766411563143/3200000000000000), (18236766411563143/12800000000000000), 2, (174028887893/100000000000), (87014443957/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(15158162534612857/3200000000000000), (15158162534612857/12800000000000000), 2, (15553883581/10000000000), (155538835831/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(18248744443722439/3200000000000000), (18248744443722439/12800000000000000), 2, (174094547013/100000000000), (87047273517/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_6 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (169/200) (301/100), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(436486224699/500000000000),(499556819727/500000000000),(19992770817/20000000000),(199990237741/200000000000)]
  bw_check w0 [(436486224699/500000000000), (436486224699/250000000000), (-1), (-6792564111/50000000000), (-13585128211/100000000000)]
  bw_check v0 [(63513775301/500000000000), (63513775301/62500000000), (-3), (-20633512823/10000000000), (-206335128199/100000000000)]
  bw_check w1 [(499556819727/500000000000), (499556819727/250000000000), (-1), (-22168841/25000000000), (-88675351/100000000000)]
  bw_check v1 [(443180273/500000000000), (443180273/244140625), (-11), (-702838675379/100000000000), (-175709668817/25000000000)]
  bw_check w2 [(19992770817/20000000000), (19992770817/10000000000), (-1), (-18076227/50000000000), (-903811/2500000000)]
  bw_check v2 [(7229183/20000000000), (14458366/9765625), (-12), (-396268076231/50000000000), (-792536152341/100000000000)]
  bw_check w3 [(199990237741/200000000000), (199990237741/100000000000), (-1), (-4881253/100000000000), (-122031/2500000000)]
  bw_check v3 [(9762259/200000000000), (78098072/48828125), (-15), (-992754881757/100000000000), (-496377440803/50000000000)]
  have hA : (67361620931/10000000000) ≤ Lomax.avg (fun i ↦ p i*((771/400)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3871675818407/4000000000000)) (v := (19992770817/80000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(9098424803967219/1600000000000000), (9098424803967219/6400000000000000), 2, (17380976707/10000000000), (173809767091/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(12451296062707681/1600000000000000), (12451296062707681/6400000000000000), 2, (102591054477/50000000000), (12823881811/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9104422635212319/1600000000000000), (9104422635212319/6400000000000000), 2, (43468916749/25000000000), (173875667017/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(12457293893952781/1600000000000000), (12457293893952781/6400000000000000), 2, (205230267693/100000000000), (41046053543/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_7 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (301/100) (367/50), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(198875119187/200000000000),(249991379167/250000000000),(999985944743/1000000000000),(499999051277/500000000000)]
  bw_check w0 [(198875119187/200000000000), (198875119187/100000000000), (-1), (-564028063/100000000000), (-11280561/2000000000)]
  bw_check v0 [(1124880813/200000000000), (1124880813/781250000), (-8), (-518064028083/100000000000), (-259032014001/50000000000)]
  bw_check w1 [(249991379167/250000000000), (249991379167/125000000000), (-1), (-3448397/100000000000), (-53881/1562500000)]
  bw_check v1 [(8620833/250000000000), (275866656/244140625), (-15), (-1027503448171/100000000000), (-51375172401/5000000000)]
  bw_check w2 [(999985944743/1000000000000), (999985944743/500000000000), (-1), (-70277/5000000000), (-1405527/100000000000)]
  bw_check v2 [(14055257/1000000000000), (449768224/244140625), (-17), (-223450281383/20000000000), (-139656425843/12500000000)]
  bw_check w3 [(499999051277/500000000000), (499999051277/250000000000), (-1), (-189749/100000000000), (-23717/12500000000)]
  bw_check v3 [(948723/500000000000), (485746176/244140625), (-20), (-1317500178739/100000000000), (-164687522317/12500000000)]
  have hA : (9950797679241/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((207/40)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (39943251599/40000000000)) (v := (999985944743/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(12459190740477971/1600000000000000), (12459190740477971/6400000000000000), 2, (12827843333/6250000000), (4104909867/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(19377361917424771/1600000000000000), (19377361917424771/12800000000000000), 3, (249410184379/100000000000), (24941018441/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(12465190656146429/1600000000000000), (12465190656146429/6400000000000000), 2, (205293638281/100000000000), (205293638303/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(19383361833093229/1600000000000000), (19383361833093229/12800000000000000), 3, (249441143119/100000000000), (4988822863/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell0_2_8 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (367/50) 16, profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(999991453669/1000000000000),(199999989579/200000000000),(999999978763/1000000000000),(999999997133/1000000000000)]
  bw_check w0 [(999991453669/1000000000000), (999991453669/500000000000), (-1), (-854641/100000000000), (-213657/25000000000)]
  bw_check v0 [(8546331/1000000000000), (273482592/244140625), (-17), (-1167000849061/100000000000), (-116700084889/10000000000)]
  bw_check w1 [(199999989579/200000000000), (199999989579/100000000000), (-1), (-1043/20000000000), (-2601/50000000000)]
  bw_check v1 [(10421/200000000000), (85368832/48828125), (-25), (-1677000492451/100000000000), (-8385002461/500000000)]
  bw_check w2 [(999999978763/1000000000000), (999999978763/500000000000), (-1), (-133/6250000000), (-423/20000000000)]
  bw_check v2 [(21237/1000000000000), (347947008/244140625), (-26), (-1766752089453/100000000000), (-220844011149/12500000000)]
  bw_check w3 [(999999997133/1000000000000), (999999997133/500000000000), (-1), (-291/100000000000), (-139/50000000000)]
  bw_check v3 [(2867/1000000000000), (375783424/244140625), (-29), (-1966999965121/100000000000), (-196699996483/10000000000)]
  have hA : (16444377155557/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((1167/100)+logData (2399/400) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (199999568873/200000000000)) (v := (999999978763/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial00
  · bw_check l0 [(19380018383194191/1600000000000000), (19380018383194191/12800000000000000), 3, (3117798657/1250000000), (249423892591/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(33235988514715631/1600000000000000), (33235988514715631/25600000000000000), 4, (151681482537/50000000000), (60672593023/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(19386018383066769/1600000000000000), (19386018383066769/12800000000000000), 3, (24945484749/10000000000), (249454847521/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(33241988514588209/1600000000000000), (33241988514588209/25600000000000000), 4, (60676203233/20000000000), (151690508103/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_0 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-16) (-3057/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(160897/1000000000000),(13194987/500000000000),(6572273/100000000000),(9587959/20000000000)]
  bw_check w0 [(160897/1000000000000), (329517056/244140625), (-23), (-1564250142917/100000000000), (-782125071343/50000000000)]
  bw_check v0 [(999999839103/1000000000000), (999999839103/500000000000), (-1), (-8047/50000000000), (-16081/100000000000)]
  bw_check w1 [(13194987/500000000000), (422239584/244140625), (-16), (-263563159833/25000000000), (-1054252639171/100000000000)]
  bw_check v1 [(499986805013/500000000000), (499986805013/250000000000), (-1), (-2639037/100000000000), (-2639023/100000000000)]
  bw_check w2 [(6572273/100000000000), (52578184/48828125), (-14), (-240751643159/25000000000), (-192601314499/20000000000)]
  bw_check v2 [(99993427727/100000000000), (99993427727/50000000000), (-1), (-3286247/50000000000), (-20539/312500000)]
  bw_check w3 [(9587959/20000000000), (19175918/9765625), (-12), (-23884310977/3125000000), (-764297951141/100000000000)]
  bw_check v3 [(19990412041/20000000000), (19990412041/10000000000), (-1), (-23975647/50000000000), (-47951281/100000000000)]
  have hA : (71473581/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-6257/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (571671551/4000000000000)) (v := (6572273/400000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(146769259217/1600000000000000), (146769259217/97656250000), (-14), (-46483262497/5000000000), (-929665249799/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(310267322803/1600000000000000), (310267322803/195312500000), (-13), (-854807993023/100000000000), (-213701998223/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(147163595597/1600000000000000), (147163595597/97656250000), (-14), (-929396932459/100000000000), (-464698466159/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(310661659183/1600000000000000), (310661659183/195312500000), (-13), (-213670244509/25000000000), (-170936195581/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_1 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-3057/200) (-1457/100), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(41113/125000000000),(53944547/1000000000000),(13434031/100000000000),(979488591/1000000000000)]
  bw_check w0 [(41113/125000000000), (336797696/244140625), (-22), (-186593749037/12500000000), (-59709999683/4000000000)]
  bw_check v0 [(124999958887/125000000000), (124999958887/62500000000), (-1), (-6579/20000000000), (-16441/50000000000)]
  bw_check w1 [(53944547/1000000000000), (431556376/244140625), (-15), (-61422212169/6250000000), (-982755394553/100000000000)]
  bw_check v1 [(999946055453/1000000000000), (999946055453/500000000000), (-1), (-1078921/20000000000), (-5394591/100000000000)]
  bw_check w2 [(13434031/100000000000), (53736124/48828125), (-13), (-222878358777/25000000000), (-891513434977/100000000000)]
  bw_check v2 [(99986565969/100000000000), (99986565969/50000000000), (-1), (-6717469/50000000000), (-537397/4000000000)]
  bw_check w3 [(979488591/1000000000000), (979488591/976562500), (-10), (-692847996883/100000000000), (-346423998391/50000000000)]
  bw_check v3 [(999020511409/1000000000000), (999020511409/500000000000), (-1), (-19599373/20000000000), (-24499213/25000000000)]
  have hA : (73037031/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-5971/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (73006397/250000000000)) (v := (13434031/400000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(149997670567/800000000000000), (149997670567/97656250000), (-13), (-34326988971/4000000000), (-53635920259/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(317036306903/800000000000000), (317036306903/195312500000), (-12), (-7833350707/1000000000), (-783335070579/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(150400691497/800000000000000), (150400691497/97656250000), (-13), (-171581279959/20000000000), (-53619149979/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(317439327833/800000000000000), (317439327833/195312500000), (-12), (-15664160601/2000000000), (-783208029929/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_2 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1457/100) (-2771/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(672341/1000000000000),(110266513/1000000000000),(68644539/250000000000),(1000105889/500000000000)]
  bw_check w0 [(672341/1000000000000), (344238592/244140625), (-21), (-28425000371/2000000000), (-1421250018339/100000000000)]
  bw_check v0 [(999999327659/1000000000000), (999999327659/500000000000), (-1), (-67239/100000000000), (-2689/4000000000)]
  bw_check w1 [(110266513/1000000000000), (441066052/244140625), (-14), (-227815256941/25000000000), (-911261027623/100000000000)]
  bw_check v1 [(999889733487/1000000000000), (999889733487/500000000000), (-1), (-172301/1562500000), (-11027251/100000000000)]
  bw_check w2 [(68644539/250000000000), (274578156/244140625), (-12), (-820027461671/100000000000), (-16400549231/2000000000)]
  bw_check v2 [(249931355461/250000000000), (249931355461/125000000000), (-1), (-27461591/100000000000), (-27461577/100000000000)]
  bw_check w3 [(1000105889/500000000000), (1000105889/976562500), (-9), (-621450221539/100000000000), (-77681277681/12500000000)]
  bw_check v3 [(498999894111/500000000000), (498999894111/250000000000), (-1), (-50055373/25000000000), (-200221479/100000000000)]
  have hA : (596943829/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-1137/80)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (596432197/1000000000000)) (v := (68644539/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(38320448453/100000000000000), (38320448453/24414062500), (-12), (-393347090479/50000000000), (-786694180837/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(161930701077/200000000000000), (161930701077/97656250000), (-11), (-711890417339/100000000000), (-177972604307/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(76846830523/200000000000000), (76846830523/48828125000), (-12), (-393212920963/50000000000), (-157285168361/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(81068317347/100000000000000), (81068317347/48828125000), (-11), (-711763324219/100000000000), (-177940831027/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_3 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-2771/200) (-657/50), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(1374389/1000000000000),(56344847/250000000000),(8767627/15625000000),(204014211/50000000000)]
  bw_check w0 [(1374389/1000000000000), (351843584/244140625), (-20), (-269950025801/20000000000), (-337437532201/25000000000)]
  bw_check v0 [(999998625611/1000000000000), (999998625611/500000000000), (-1), (-34361/25000000000), (-13743/10000000000)]
  bw_check w1 [(56344847/250000000000), (450758776/244140625), (-13), (-419886270369/50000000000), (-839772540607/100000000000)]
  bw_check v1 [(249943655153/250000000000), (249943655153/125000000000), (-1), (-5635121/25000000000), (-2254047/10000000000)]
  bw_check w2 [(8767627/15625000000), (280564064/244140625), (-11), (-748556128681/100000000000), (-74855612857/10000000000)]
  bw_check v2 [(15616232373/15625000000), (15616232373/7812500000), (-1), (-56128567/100000000000), (-56128553/100000000000)]
  bw_check w3 [(204014211/50000000000), (204014211/195312500), (-8), (-110031772631/20000000000), (-275079431537/50000000000)]
  bw_check v3 [(49795985789/50000000000), (49795985789/25000000000), (-1), (-204431567/50000000000), (-408863121/100000000000)]
  have hA : (609586967/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-5399/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (38945329/32000000000)) (v := (8767627/62500000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(1252847154141/1600000000000000), (1252847154141/781250000000), (-11), (-715234022413/100000000000), (-357617011151/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(2645142665891/1600000000000000), (2645142665891/1562500000000), (-10), (-320251695341/50000000000), (-640503390581/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(1256213922909/1600000000000000), (1256213922909/781250000000), (-11), (-357482826717/50000000000), (-714965653323/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2648509434659/1600000000000000), (2648509434659/1562500000000), (-10), (-640376190437/100000000000), (-5002938987/781250000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_4 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-657/50) (-497/40), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(2809503/1000000000000),(92121829/200000000000),(573189479/500000000000),(519092283/62500000000)]
  bw_check w0 [(2809503/1000000000000), (359616384/244140625), (-19), (-9986330437/781250000), (-255650059149/20000000000)]
  bw_check v0 [(999997190497/1000000000000), (999997190497/500000000000), (-1), (-56191/20000000000), (-140471/50000000000)]
  bw_check w1 [(92121829/200000000000), (92121829/48828125), (-12), (-96037008959/12500000000), (-768296071551/100000000000)]
  bw_check v1 [(199907878171/200000000000), (199907878171/100000000000), (-1), (-4607153/10000000000), (-46071517/100000000000)]
  bw_check w2 [(573189479/500000000000), (573189479/488281250), (-10), (-677114703687/100000000000), (-338557351793/50000000000)]
  bw_check v2 [(499426810521/500000000000), (499426810521/250000000000), (-1), (-5735183/5000000000), (-114703647/100000000000)]
  bw_check w3 [(519092283/62500000000), (519092283/488281250), (-7), (-23954200797/5000000000), (-479084015869/100000000000)]
  bw_check v3 [(61980907717/62500000000), (61980907717/31250000000), (-1), (-834015921/100000000000), (-834015909/100000000000)]
  have hA : (621920009/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-5113/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (4957637067/2000000000000)) (v := (573189479/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(639741179891/400000000000000), (639741179891/390625000000), (-10), (-160953903459/25000000000), (-128763122747/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(168585410059/50000000000000), (168585410059/97656250000), (-9), (-284616788939/50000000000), (-569233577787/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(80182593541/50000000000000), (80182593541/48828125000), (-10), (-160886795791/25000000000), (-643547183063/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(1350402848909/400000000000000), (1350402848909/781250000000), (-9), (-284553079647/50000000000), (-569106159203/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_5 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-497/40) (-1171/100), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(5743133/1000000000000),(941118439/1000000000000),(2340610809/1000000000000),(4207992447/250000000000)]
  bw_check w0 [(5743133/1000000000000), (367560512/244140625), (-18), (-241350113569/20000000000), (-75421910479/6250000000)]
  bw_check v0 [(999994256867/1000000000000), (999994256867/500000000000), (-1), (-7179/1250000000), (-287153/50000000000)]
  bw_check w1 [(941118439/1000000000000), (941118439/488281250), (-11), (-696844156171/100000000000), (-696844156059/100000000000)]
  bw_check v1 [(999058881561/1000000000000), (999058881561/500000000000), (-1), (-47078081/50000000000), (-23539037/25000000000)]
  bw_check w2 [(2340610809/1000000000000), (2340610809/1953125000), (-9), (-121146867091/20000000000), (-151433583841/25000000000)]
  bw_check v2 [(997659389191/1000000000000), (997659389191/500000000000), (-1), (-234335437/100000000000), (-234335423/100000000000)]
  bw_check w3 [(4207992447/250000000000), (4207992447/3906250000), (-6), (-408447523759/100000000000), (-204223761849/50000000000)]
  bw_check v3 [(245792007553/250000000000), (245792007553/125000000000), (-1), (-212190467/12500000000), (-424380931/25000000000)]
  have hA : (2533237/500000000) ≤ Lomax.avg (fun i ↦ p i*((-4827/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (20119442169/4000000000000)) (v := (2340610809/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(2611128168703/800000000000000), (2611128168703/1562500000000), (-9), (-114496587031/20000000000), (-71560366883/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(548820839887/80000000000000), (548820839887/312500000000), (-8), (-249100493237/50000000000), (-498200986393/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(261815000113/80000000000000), (261815000113/156250000000), (-9), (-572214376611/100000000000), (-14305359413/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(5495230231297/800000000000000), (5495230231297/3125000000000), (-8), (-498073124269/100000000000), (-124518281047/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_6 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1171/100) (-2199/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(2347993/200000000000),(1921933089/1000000000000),(954596023/200000000000),(33813393781/1000000000000)]
  bw_check w0 [(2347993/200000000000), (75135776/48828125), (-17), (-141906396569/12500000000), (-1135251172381/100000000000)]
  bw_check v0 [(199997652007/200000000000), (199997652007/100000000000), (-1), (-146751/12500000000), (-234799/20000000000)]
  bw_check w1 [(1921933089/1000000000000), (1921933089/976562500), (-10), (-312721189133/50000000000), (-156360594541/25000000000)]
  bw_check v1 [(998078066911/1000000000000), (998078066911/500000000000), (-1), (-96189121/50000000000), (-192378229/100000000000)]
  bw_check w2 [(954596023/200000000000), (954596023/781250000), (-8), (-66809805093/12500000000), (-534478440663/100000000000)]
  bw_check v2 [(199045403977/200000000000), (199045403977/100000000000), (-1), (-478440721/100000000000), (-119610177/25000000000)]
  bw_check w3 [(33813393781/1000000000000), (33813393781/31250000000), (-5), (-84672457237/25000000000), (-338689828897/100000000000)]
  bw_check v3 [(966186606219/1000000000000), (966186606219/500000000000), (-1), (-3439828933/100000000000), (-3439828921/100000000000)]
  have hA : (10279554629/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-4541/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (810400939/80000000000)) (v := (954596023/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(2127720350441/320000000000000), (2127720350441/1250000000000), (-8), (-250663492377/50000000000), (-501326984673/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(4445467035981/320000000000000), (4445467035981/2500000000000), (-7), (-427643606267/100000000000), (-106910901549/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2133447926579/320000000000000), (2133447926579/1250000000000), (-8), (-125264539507/25000000000), (-501058157947/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(4451194612119/320000000000000), (4451194612119/2500000000000), (-7), (-427514848377/100000000000), (-213757424153/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_7 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-2199/200) (-257/25), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(11999193/500000000000),(245057581/62500000000),(9708476481/1000000000000),(66763632593/1000000000000)]
  bw_check w0 [(11999193/500000000000), (383974176/244140625), (-16), (-265938099513/25000000000), (-1063752397891/100000000000)]
  bw_check v0 [(499988000807/500000000000), (499988000807/250000000000), (-1), (-18749/781250000), (-2399859/100000000000)]
  bw_check w1 [(245057581/62500000000), (245057581/244140625), (-8), (-554142862863/100000000000), (-277071431391/50000000000)]
  bw_check v1 [(62254942419/62500000000), (62254942419/31250000000), (-1), (-392862831/100000000000), (-392862817/100000000000)]
  bw_check w2 [(9708476481/1000000000000), (9708476481/7812500000), (-7), (-463475591133/100000000000), (-231737795531/50000000000)]
  bw_check v2 [(990291523519/1000000000000), (990291523519/500000000000), (-1), (-195118221/20000000000), (-243897773/25000000000)]
  bw_check w3 [(66763632593/1000000000000), (66763632593/62500000000), (-4), (-16916229807/6250000000), (-270659676871/100000000000)]
  bw_check v3 [(933236367407/1000000000000), (933236367407/500000000000), (-1), (-6909676899/100000000000), (-863709611/12500000000)]
  have hA : (4140265327/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-851/80)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (20104257189/1000000000000)) (v := (9708476481/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(21593362074449/1600000000000000), (21593362074449/12500000000000), (-7), (-215268647621/50000000000), (-430537295171/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(8918526459733/320000000000000), (8918526459733/5000000000000), (-6), (-358019025819/100000000000), (-179009512879/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4330322586667/320000000000000), (4330322586667/2500000000000), (-7), (-86053579129/20000000000), (-215133947787/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(44650883157551/1600000000000000), (44650883157551/25000000000000), (-6), (-178944241089/50000000000), (-357888482117/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_8 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-257/25) (-1913/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(49055951/1000000000000),(7982413707/1000000000000),(4911692487/250000000000),(63791521561/500000000000)]
  bw_check w0 [(49055951/1000000000000), (392447608/244140625), (-15), (-496127452737/50000000000), (-992254905323/100000000000)]
  bw_check v0 [(999950944049/1000000000000), (999950944049/500000000000), (-1), (-122643/2500000000), (-4905707/100000000000)]
  bw_check w1 [(7982413707/1000000000000), (7982413707/7812500000), (-7), (-483051444399/100000000000), (-60381430541/12500000000)]
  bw_check v1 [(992017586293/1000000000000), (992017586293/500000000000), (-1), (-400722189/50000000000), (-160288873/20000000000)]
  bw_check w2 [(4911692487/250000000000), (4911692487/3906250000), (-6), (-196492116683/50000000000), (-78596846661/20000000000)]
  bw_check v2 [(245088307513/250000000000), (245088307513/125000000000), (-1), (-496058337/25000000000), (-396846667/20000000000)]
  bw_check w3 [(63791521561/500000000000), (63791521561/62500000000), (-3), (-25737347599/12500000000), (-205898780761/100000000000)]
  bw_check v3 [(436208478439/500000000000), (436208478439/250000000000), (-1), (-853048799/6250000000), (-13648780773/100000000000)]
  have hA : (41098410443/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-3969/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (19407660341/500000000000)) (v := (4911692487/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(10874038242213/400000000000000), (10874038242213/6250000000000), (-6), (-360508641179/100000000000), (-180254320559/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(4395043991453/80000000000000), (4395043991453/2500000000000), (-5), (-72538727359/25000000000), (-58030981877/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2180701679427/80000000000000), (2180701679427/1250000000000), (-6), (-360237993861/100000000000), (-1801189969/500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(22004690112187/400000000000000), (22004690112187/12500000000000), (-5), (-18126305811/6250000000), (-11600835717/4000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_9 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1913/200) (-177/20), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(20054877/200000000000),(8091329611/500000000000),(39354315799/1000000000000),(115071848017/500000000000)]
  bw_check w0 [(20054877/200000000000), (80219508/48828125), (-14), (-920760028003/100000000000), (-460380013931/50000000000)]
  bw_check v0 [(199979945123/200000000000), (199979945123/100000000000), (-1), (-5013973/50000000000), (-10027933/100000000000)]
  bw_check w1 [(8091329611/500000000000), (8091329611/7812500000), (-6), (-412381502869/100000000000), (-51547687851/12500000000)]
  bw_check v1 [(491908670389/500000000000), (491908670389/250000000000), (-1), (-32630057/2000000000), (-1631502837/100000000000)]
  bw_check w2 [(39354315799/1000000000000), (39354315799/31250000000), (-5), (-323514963311/100000000000), (-16175748163/5000000000)]
  bw_check v2 [(960645684201/1000000000000), (960645684201/500000000000), (-1), (-2007481647/50000000000), (-4014963283/100000000000)]
  bw_check w3 [(115071848017/500000000000), (115071848017/62500000000), (-3), (-14690513999/10000000000), (-146905139959/100000000000)]
  bw_check v3 [(384928151983/500000000000), (384928151983/250000000000), (-1), (-13077569991/50000000000), (-26155139971/100000000000)]
  have hA : (79529085049/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-3683/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1786130909/25000000000)) (v := (39354315799/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(86261797933083/1600000000000000), (86261797933083/50000000000000), (-5), (-11681488297/4000000000), (-146018603687/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(167995148328923/1600000000000000), (167995148328923/100000000000000), (-4), (-5634559521/2500000000), (-225382380799/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(86497923827877/1600000000000000), (86497923827877/50000000000000), (-5), (-291763849677/100000000000), (-145881924813/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(168231274223717/1600000000000000), (168231274223717/100000000000000), (-4), (-11262096217/5000000000), (-225241924299/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_10 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-177/20) (-1627/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(102479051/500000000000),(6506136439/200000000000),(77272202137/1000000000000),(94826202159/250000000000)]
  bw_check w0 [(102479051/500000000000), (409916204/244140625), (-13), (-849270498073/100000000000), (-424635248971/50000000000)]
  bw_check v0 [(499897520949/500000000000), (499897520949/250000000000), (-1), (-4099583/20000000000), (-10248951/50000000000)]
  bw_check w1 [(6506136439/200000000000), (6506136439/6250000000), (-5), (-171278578383/50000000000), (-68511431343/20000000000)]
  bw_check v1 [(193493863561/200000000000), (193493863561/100000000000), (-1), (-3307156749/100000000000), (-3307156737/100000000000)]
  bw_check w2 [(77272202137/1000000000000), (77272202137/62500000000), (-4), (-64010524959/25000000000), (-51208419959/20000000000)]
  bw_check v2 [(922727797863/1000000000000), (922727797863/500000000000), (-1), (-502631239/6250000000), (-8042099813/100000000000)]
  bw_check w3 [(94826202159/250000000000), (94826202159/62500000000), (-2), (-96941515279/100000000000), (-48470757629/50000000000)]
  bw_check v3 [(155173797841/250000000000), (155173797841/125000000000), (-1), (-11922878819/25000000000), (-9538303053/20000000000)]
  have hA : (3691329357/25000000000) ≤ Lomax.avg (fun i ↦ p i*((-3397/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (48931265107/400000000000)) (v := (77272202137/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(166041553138579/1600000000000000), (166041553138579/100000000000000), (-4), (-362483333/160000000), (-56638020771/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(305984971344599/1600000000000000), (305984971344599/200000000000000), (-3), (-82711146043/50000000000), (-33084458411/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(166505186351401/1600000000000000), (166505186351401/100000000000000), (-4), (-11313662251/5000000000), (-226273244979/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(306448604557421/1600000000000000), (306448604557421/200000000000000), (-3), (-165270885201/100000000000), (-16527088517/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_11 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1627/200) (-371/50), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(13090093/31250000000),(12862831451/200000000000),(146165230397/1000000000000),(555396648321/1000000000000)]
  bw_check w0 [(13090093/31250000000), (418882976/244140625), (-12), (-777791897109/100000000000), (-194447974247/25000000000)]
  bw_check v0 [(31236909907/31250000000), (31236909907/15625000000), (-1), (-20948539/50000000000), (-5237133/12500000000)]
  bw_check w1 [(12862831451/200000000000), (12862831451/12500000000), (-4), (-27439754971/10000000000), (-274397549669/100000000000)]
  bw_check v1 [(187137168549/200000000000), (187137168549/100000000000), (-1), (-3323774849/50000000000), (-6647549687/100000000000)]
  bw_check w2 [(146165230397/1000000000000), (146165230397/125000000000), (-3), (-96150879113/50000000000), (-38460351639/20000000000)]
  bw_check v2 [(853834769603/1000000000000), (853834769603/500000000000), (-1), (-15801758217/100000000000), (-7900879103/50000000000)]
  bw_check w3 [(555396648321/1000000000000), (555396648321/500000000000), (-1), (-1837727309/3125000000), (-58807273877/100000000000)]
  bw_check v3 [(444603351679/1000000000000), (444603351679/250000000000), (-2), (-81057273893/100000000000), (-5066079617/6250000000)]
  have hA : (16179449817/62500000000) ≤ Lomax.avg (fun i ↦ p i*((-3111/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (766294918949/4000000000000)) (v := (146165230397/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(152087623107151/800000000000000), (152087623107151/100000000000000), (-3), (-166015490523/100000000000), (-41503872623/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(130833898258429/400000000000000), (130833898258429/100000000000000), (-2), (-4470143923/4000000000), (-55876799027/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(76263059399171/400000000000000), (76263059399171/50000000000000), (-3), (-4143189689/2500000000), (-165727587529/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(262106292208049/800000000000000), (262106292208049/200000000000000), (-2), (-111586161081/100000000000), (-5579308053/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_12 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-371/50) (-1341/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(855900637/1000000000000),(123196744811/1000000000000),(129612550409/500000000000),(718594392571/1000000000000)]
  bw_check w0 [(855900637/1000000000000), (855900637/488281250), (-11), (-88291953341/12500000000), (-706335626617/100000000000)]
  bw_check v0 [(999144099363/1000000000000), (999144099363/500000000000), (-1), (-42813359/50000000000), (-5351669/6250000000)]
  bw_check w1 [(123196744811/1000000000000), (123196744811/62500000000), (-4), (-209397265039/100000000000), (-52349316249/25000000000)]
  bw_check v1 [(876803255189/1000000000000), (876803255189/500000000000), (-1), (-6573632513/50000000000), (-2629453003/20000000000)]
  bw_check w2 [(129612550409/500000000000), (129612550409/125000000000), (-2), (-13500584797/10000000000), (-135005847949/100000000000)]
  bw_check v2 [(370387449591/500000000000), (370387449591/250000000000), (-1), (-15002923983/50000000000), (-6001169591/20000000000)]
  bw_check w3 [(718594392571/1000000000000), (718594392571/500000000000), (-1), (-6609164153/20000000000), (-16522910377/50000000000)]
  bw_check v3 [(281405607429/1000000000000), (281405607429/250000000000), (-2), (-126795820769/100000000000), (-31698955187/25000000000)]
  have hA : (85017280211/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-113/16)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1101872138837/4000000000000)) (v := (129612550409/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(104358570106371/320000000000000), (104358570106371/80000000000000), (-2), (-4481952949/4000000000), (-14006102963/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(836928282239237/1600000000000000), (836928282239237/800000000000000), (-1), (-2025064143/3125000000), (-12960410513/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(523348201136763/1600000000000000), (523348201136763/400000000000000), (-2), (-111751188923/100000000000), (-55875594451/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(167696726568829/320000000000000), (167696726568829/160000000000000), (-1), (-64616384677/100000000000), (-32308192333/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_13 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1341/200) (-599/100), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(218507301/125000000000),(223133200787/1000000000000),(417024545799/1000000000000),(839228646367/1000000000000)]
  bw_check w0 [(218507301/125000000000), (437014602/244140625), (-10), (-158731239713/25000000000), (-634924958751/100000000000)]
  bw_check v0 [(124781492699/125000000000), (124781492699/62500000000), (-1), (-174958809/100000000000), (-43739699/25000000000)]
  bw_check w1 [(223133200787/1000000000000), (223133200787/125000000000), (-3), (-74999318651/50000000000), (-149998637271/100000000000)]
  bw_check v1 [(776866799213/1000000000000), (776866799213/500000000000), (-1), (-12624318647/50000000000), (-25248637283/100000000000)]
  bw_check w2 [(417024545799/1000000000000), (417024545799/250000000000), (-2), (-87461019617/100000000000), (-21865254899/25000000000)]
  bw_check v2 [(582975454201/1000000000000), (582975454201/500000000000), (-1), (-53961019613/100000000000), (-26980509801/50000000000)]
  bw_check w3 [(839228646367/1000000000000), (839228646367/500000000000), (-1), (-219090109/1250000000), (-17527208709/100000000000)]
  bw_check v3 [(160771353633/1000000000000), (160771353633/125000000000), (-3), (-22847151091/12500000000), (-182777208697/100000000000)]
  have hA : (655404560957/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-2539/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1481134451361/4000000000000)) (v := (417024545799/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(41779699867459/80000000000000), (41779699867459/40000000000000), (-1), (-32480803113/50000000000), (-12992321243/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(629599225219213/800000000000000), (629599225219213/400000000000000), (-1), (-598820653/2500000000), (-23952826109/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(419048072311987/800000000000000), (419048072311987/400000000000000), (-1), (-16165652083/25000000000), (-64662608321/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(63085029885661/80000000000000), (63085029885661/40000000000000), (-1), (-148464461/625000000), (-23754313749/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_14 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-599/100) (-2253/400), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(1492375111/500000000000),(329322694741/1000000000000),(137535843429/250000000000),(899234698377/1000000000000)]
  bw_check w0 [(1492375111/500000000000), (1492375111/976562500), (-9), (-581423921373/100000000000), (-290711960641/50000000000)]
  bw_check v0 [(498507624889/500000000000), (498507624889/250000000000), (-1), (-37365169/12500000000), (-298921339/100000000000)]
  bw_check w1 [(329322694741/1000000000000), (329322694741/250000000000), (-2), (-111071717393/100000000000), (-27767929343/25000000000)]
  bw_check v1 [(670677305259/1000000000000), (670677305259/500000000000), (-1), (-39946717389/100000000000), (-19973358689/50000000000)]
  bw_check w2 [(137535843429/250000000000), (137535843429/125000000000), (-1), (-59757635529/100000000000), (-29878817759/50000000000)]
  bw_check v2 [(112464156571/250000000000), (112464156571/62500000000), (-2), (-79882635533/100000000000), (-9985329439/12500000000)]
  bw_check w3 [(899234698377/1000000000000), (899234698377/500000000000), (-1), (-5310560629/50000000000), (-10621121247/100000000000)]
  bw_check v3 [(100765301623/1000000000000), (100765301623/62500000000), (-4), (-22949612127/10000000000), (-229496121229/100000000000)]
  have hA : (54628811793/62500000000) ≤ Lomax.avg (fun i ↦ p i*((-4649/800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (6959709051/15625000000)) (v := (137535843429/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(317364159327537/400000000000000), (317364159327537/200000000000000), (-1), (-23141466501/100000000000), (-2314146649/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(381059416562289/400000000000000), (381059416562289/200000000000000), (-1), (-473723/9765625), (-4850923509/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(318189374388111/400000000000000), (318189374388111/200000000000000), (-1), (-5720445617/25000000000), (-22881782457/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(381884631622863/400000000000000), (381884631622863/200000000000000), (-1), (-2317299781/50000000000), (-92691991/2000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_15 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-2253/400) (-211/40), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(852396297/200000000000),(412473352197/1000000000000),(636163265099/1000000000000),(115915147751/125000000000)]
  bw_check w0 [(852396297/200000000000), (852396297/781250000), (-8), (-109160421797/20000000000), (-68225263613/12500000000)]
  bw_check v0 [(199147603703/200000000000), (199147603703/100000000000), (-1), (-213554483/50000000000), (-427108953/100000000000)]
  bw_check w1 [(412473352197/1000000000000), (412473352197/250000000000), (-2), (-88558367611/100000000000), (-8855836759/10000000000)]
  bw_check v1 [(587526647803/1000000000000), (587526647803/500000000000), (-1), (-53183367607/100000000000), (-13295841899/25000000000)]
  bw_check w2 [(636163265099/1000000000000), (636163265099/500000000000), (-1), (-180920017/400000000), (-45230004239/100000000000)]
  bw_check v2 [(363836734901/1000000000000), (363836734901/250000000000), (-2), (-50552502127/50000000000), (-101105004233/100000000000)]
  bw_check w3 [(115915147751/125000000000), (115915147751/62500000000), (-1), (-7545529881/100000000000), (-754552987/10000000000)]
  bw_check v3 [(9084852249/125000000000), (9084852249/7812500000), (-4), (-262170529893/100000000000), (-65542632463/25000000000)]
  have hA : (1042215026629/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-4363/800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1980219780789/4000000000000)) (v := (636163265099/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(3048099676969379/3200000000000000), (3048099676969379/1600000000000000), (-1), (-2431623507/50000000000), (-4863247003/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(3614442534275033/3200000000000000), (3614442534275033/3200000000000000), 0, (6089341243/50000000000), (12178682487/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3055733636150567/3200000000000000), (3055733636150567/1600000000000000), (-1), (-4613110329/100000000000), (-2306555159/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(3622076493456221/3200000000000000), (3622076493456221/3200000000000000), 0, (2477933371/20000000000), (1548708357/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_16 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-211/40) (-4077/800), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(5565291939/1000000000000),(119651704749/250000000000),(139138751969/200000000000),(943447696923/1000000000000)]
  bw_check w0 [(5565291939/1000000000000), (5565291939/3906250000), (-8), (-129780145903/25000000000), (-519120583531/100000000000)]
  bw_check v0 [(994434708061/1000000000000), (994434708061/500000000000), (-1), (-69760449/12500000000), (-558083579/100000000000)]
  bw_check w1 [(119651704749/250000000000), (119651704749/62500000000), (-2), (-7368758559/10000000000), (-2302737049/3125000000)]
  bw_check v1 [(130348295251/250000000000), (130348295251/125000000000), (-1), (-32562542793/50000000000), (-2605003423/4000000000)]
  bw_check w2 [(139138751969/200000000000), (139138751969/100000000000), (-1), (-18142285787/50000000000), (-36284571563/100000000000)]
  bw_check v2 [(60861248031/200000000000), (60861248031/50000000000), (-2), (-118972071579/100000000000), (-59486035779/50000000000)]
  bw_check w3 [(943447696923/1000000000000), (943447696923/500000000000), (-1), (-1455358773/25000000000), (-5821435081/100000000000)]
  bw_check v3 [(56552303077/1000000000000), (56552303077/31250000000), (-5), (-287258935107/100000000000), (-17953683441/6250000000)]
  have hA : (589892719739/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-8297/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2123313567703/4000000000000)) (v := (139138751969/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(7238644647359531/6400000000000000), (7238644647359531/6400000000000000), 0, (1231359951/10000000000), (12313599511/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(7845912327722589/6400000000000000), (7845912327722589/6400000000000000), 0, (10184734161/50000000000), (20369468323/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(7255341297595811/6400000000000000), (7255341297595811/6400000000000000), 0, (2508798759/20000000000), (3135998449/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(7862608977958869/6400000000000000), (7862608977958869/6400000000000000), 0, (20582049203/100000000000), (5145512301/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_17 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-4077/800) (-1967/400), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(6647300199/1000000000000),(13081610987/25000000000),(366081541157/500000000000),(952262569119/1000000000000)]
  bw_check w0 [(6647300199/1000000000000), (6647300199/3906250000), (-8), (-501354449219/100000000000), (-250677224569/50000000000)]
  bw_check v0 [(993352699801/1000000000000), (993352699801/500000000000), (-1), (-333474597/50000000000), (-666949181/100000000000)]
  bw_check w1 [(13081610987/25000000000), (13081610987/12500000000), (-1), (-8095854029/12500000000), (-64766832221/100000000000)]
  bw_check v1 [(11918389013/25000000000), (11918389013/6250000000), (-2), (-74079332237/100000000000), (-14815866443/20000000000)]
  bw_check w2 [(366081541157/500000000000), (366081541157/250000000000), (-1), (-31175199983/100000000000), (-7793799993/25000000000)]
  bw_check v2 [(133918458843/500000000000), (133918458843/125000000000), (-2), (-131737699987/100000000000), (-65868849983/50000000000)]
  bw_check w3 [(952262569119/1000000000000), (952262569119/500000000000), (-1), (-4891447437/100000000000), (-195657897/4000000000)]
  bw_check v3 [(47737430881/1000000000000), (47737430881/31250000000), (-5), (-304203947453/100000000000), (-152101973701/50000000000)]
  have hA : (638359910991/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-8011/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (276792173889/500000000000)) (v := (366081541157/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(490348166048001/400000000000000), (490348166048001/400000000000000), 0, (20365113463/100000000000), (2545639183/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(33120590432133/25000000000000), (33120590432133/25000000000000), 0, (14063966577/50000000000), (5625586631/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(30715400666967/25000000000000), (30715400666967/25000000000000), 0, (20588835433/100000000000), (10294417717/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(531027691537599/400000000000000), (531027691537599/400000000000000), 0, (1770935141/6250000000), (28334962257/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_18 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1967/400) (-309/64), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(379685431/50000000000),(278276917883/500000000000),(11837847797/15625000000),(191600075163/200000000000)]
  bw_check w0 [(379685431/50000000000), (379685431/195312500), (-8), (-1220108797/250000000), (-244021759359/50000000000)]
  bw_check v0 [(49620314569/50000000000), (49620314569/25000000000), (-1), (-762268767/100000000000), (-381134377/50000000000)]
  bw_check w1 [(278276917883/500000000000), (278276917883/250000000000), (-1), (-58599137307/100000000000), (-3662446081/6250000000)]
  bw_check v1 [(221723082117/500000000000), (221723082117/125000000000), (-2), (-81317887311/100000000000), (-8131788729/10000000000)]
  bw_check w2 [(11837847797/15625000000), (11837847797/7812500000), (-1), (-1734814729/6250000000), (-27757035653/100000000000)]
  bw_check v2 [(3787152203/15625000000), (3787152203/1953125000), (-3), (-17715723209/12500000000), (-3543144641/2500000000)]
  bw_check w3 [(191600075163/200000000000), (191600075163/100000000000), (-1), (-4290710877/100000000000), (-858142173/20000000000)]
  bw_check v3 [(8399924837/200000000000), (8399924837/6250000000), (-5), (-79252365223/25000000000), (-317009460841/100000000000)]
  have hA : (676019253201/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-15593/3200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2279770179209/4000000000000)) (v := (11837847797/62500000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(16961902812102521/12800000000000000), (16961902812102521/12800000000000000), 0, (1126098589/4000000000), (14076232363/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(3522783416671259/2560000000000000), (3522783416671259/2560000000000000), 0, (31924416201/100000000000), (15962208101/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3399653736106981/2560000000000000), (3399653736106981/2560000000000000), 0, (14183316281/50000000000), (28366632563/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(17650282951788679/12800000000000000), (17650282951788679/12800000000000000), 0, (16065332179/50000000000), (32130664359/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_19 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-309/64) (-3791/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(8297758371/1000000000000),(289243139693/500000000000),(773654447723/1000000000000),(961452818181/1000000000000)]
  bw_check w0 [(8297758371/1000000000000), (8297758371/7812500000), (-7), (-479176987673/100000000000), (-239588493801/50000000000)]
  bw_check v0 [(991702241629/1000000000000), (991702241629/500000000000), (-1), (-166647529/20000000000), (-6509669/781250000)]
  bw_check w1 [(289243139693/500000000000), (289243139693/250000000000), (-1), (-1710438907/3125000000), (-54734045013/100000000000)]
  bw_check v1 [(210756860307/500000000000), (210756860307/125000000000), (-2), (-21597573757/25000000000), (-86390295007/100000000000)]
  bw_check w2 [(773654447723/1000000000000), (773654447723/500000000000), (-1), (-2566299551/10000000000), (-25662995499/100000000000)]
  bw_check v2 [(226345552277/1000000000000), (226345552277/125000000000), (-3), (-74284622759/50000000000), (-148569245487/100000000000)]
  bw_check w3 [(961452818181/1000000000000), (961452818181/500000000000), (-1), (-1965489313/50000000000), (-1965489307/50000000000)]
  bw_check v3 [(38547181819/1000000000000), (38547181819/31250000000), (-5), (-162793614321/50000000000), (-325587228591/100000000000)]
  have hA : (1403450016879/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-15307/3200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2321891303661/4000000000000)) (v := (773654447723/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(704542482115293/512000000000000), (704542482115293/512000000000000), 0, (7980600139/25000000000), (31922400557/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(18277622965729371/12800000000000000), (18277622965729371/12800000000000000), 0, (17811617597/50000000000), (7124647039/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(17650697466373029/12800000000000000), (17650697466373029/12800000000000000), 0, (16066506409/50000000000), (32133012819/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(732590335168803/512000000000000), (732590335168803/512000000000000), 0, (35826203271/100000000000), (4478275409/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_20 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-3791/800) (-15021/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(8867931289/1000000000000),(148684894623/250000000000),(785176833549/1000000000000),(96386167127/100000000000)]
  bw_check w0 [(8867931289/1000000000000), (8867931289/7812500000), (-7), (-236265686787/50000000000), (-472531373503/100000000000)]
  bw_check v0 [(991132068711/1000000000000), (991132068711/500000000000), (-1), (-178149709/20000000000), (-890748533/100000000000)]
  bw_check w1 [(148684894623/250000000000), (148684894623/125000000000), (-1), (-207852661/400000000), (-51963165239/100000000000)]
  bw_check v1 [(101315105377/250000000000), (101315105377/62500000000), (-2), (-45161270127/50000000000), (-90322540233/100000000000)]
  bw_check w2 [(785176833549/1000000000000), (785176833549/500000000000), (-1), (-4836926419/20000000000), (-6046158021/25000000000)]
  bw_check v2 [(214823166451/1000000000000), (214823166451/125000000000), (-3), (-153794007103/100000000000), (-4806062721/3125000000)]
  bw_check w3 [(96386167127/100000000000), (96386167127/50000000000), (-1), (-147229957/4000000000), (-3680748913/100000000000)]
  bw_check v3 [(3613832873/100000000000), (3613832873/3125000000), (-5), (-166020061971/50000000000), (-332040123891/100000000000)]
  have hA : (1442618549407/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-6037/1280)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (11763230073/20000000000)) (v := (785176833549/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(4569614749590131/3200000000000000), (4569614749590131/3200000000000000), 0, (35627809167/100000000000), (2226738073/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(4653721844612081/3200000000000000), (4653721844612081/3200000000000000), 0, (37451648633/100000000000), (18725824317/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4579036871592719/3200000000000000), (4579036871592719/3200000000000000), 0, (1119805863/3125000000), (35833787617/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(4663143966614669/3200000000000000), (4663143966614669/3200000000000000), 0, (37653908179/100000000000), (1882695409/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_21 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-15021/3200) (-7439/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(9269448197/1000000000000),(121092634441/200000000000),(792618388359/1000000000000),(193077276543/200000000000)]
  bw_check w0 [(9269448197/1000000000000), (9269448197/7812500000), (-7), (-234051571357/50000000000), (-468103142643/100000000000)]
  bw_check v0 [(990730551803/1000000000000), (990730551803/500000000000), (-1), (-232816923/25000000000), (-931267679/100000000000)]
  bw_check w1 [(121092634441/200000000000), (121092634441/100000000000), (-1), (-50176154001/100000000000), (-5017615399/10000000000)]
  bw_check v1 [(78907365559/200000000000), (78907365559/50000000000), (-2), (-18600855801/20000000000), (-11625534873/12500000000)]
  bw_check w2 [(792618388359/1000000000000), (792618388359/500000000000), (-1), (-23241339849/100000000000), (-11620669919/50000000000)]
  bw_check v2 [(207381611641/1000000000000), (207381611641/125000000000), (-3), (-157319464857/100000000000), (-78659732413/50000000000)]
  bw_check w3 [(193077276543/200000000000), (193077276543/100000000000), (-1), (-3522686123/100000000000), (-3522686111/100000000000)]
  bw_check v3 [(6922723457/200000000000), (6922723457/6250000000), (-5), (-16817540557/5000000000), (-336350811089/100000000000)]
  have hA : (146901455653/100000000000) ≤ Lomax.avg (fun i ↦ p i*((-29899/6400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (593184347869/1000000000000)) (v := (792618388359/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(372294255175457/256000000000000), (372294255175457/256000000000000), 0, (9362677641/25000000000), (7490142113/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(9477007102876959/6400000000000000), (9477007102876959/6400000000000000), 0, (122678303/312500000), (39257056961/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9326379220707041/6400000000000000), (9326379220707041/6400000000000000), 0, (37654886993/100000000000), (18827443497/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(379841197767903/256000000000000), (379841197767903/256000000000000), 0, (9864395507/25000000000), (39457582029/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_22 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-7439/1600) (-29613/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(9582356959/1000000000000),(24537614327/40000000000),(798073491351/1000000000000),(966489022699/1000000000000)]
  bw_check w0 [(9582356959/1000000000000), (9582356959/7812500000), (-7), (-232391584421/50000000000), (-464783168771/100000000000)]
  bw_check v0 [(990417643041/1000000000000), (990417643041/500000000000), (-1), (-1504463/156250000), (-962856307/100000000000)]
  bw_check w1 [(24537614327/40000000000), (24537614327/20000000000), (-1), (-48867223529/100000000000), (-24433611759/50000000000)]
  bw_check v1 [(15462385673/40000000000), (15462385673/10000000000), (-2), (-95046911033/100000000000), (-23761727753/25000000000)]
  bw_check w2 [(798073491351/1000000000000), (798073491351/500000000000), (-1), (-22555459139/100000000000), (-2819432391/12500000000)]
  bw_check v2 [(201926508649/1000000000000), (201926508649/125000000000), (-3), (-159985146647/100000000000), (-19998143327/12500000000)]
  bw_check w3 [(966489022699/1000000000000), (966489022699/500000000000), (-1), (-3408533823/100000000000), (-3408533811/100000000000)]
  bw_check v3 [(33510977301/1000000000000), (33510977301/31250000000), (-5), (-339588221341/100000000000), (-33958822129/10000000000)]
  have hA : (297791567629/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-59369/12800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (18653009603/31250000000)) (v := (798073491351/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(2369268799065031/1600000000000000), (2369268799065031/1600000000000000), 0, (39257775469/100000000000), (3925777547/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(2390607842050863/1600000000000000), (2390607842050863/1600000000000000), 0, (40154403157/100000000000), (20077201579/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(2374057240013137/1600000000000000), (2374057240013137/1600000000000000), 0, (19729838893/50000000000), (39459677787/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(2395396282998969/1600000000000000), (2395396282998969/1600000000000000), 0, (8070901011/20000000000), (1261078283/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_23 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-29613/6400) (-2947/640), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(391870059/40000000000),(618725145203/1000000000000),(200412566319/250000000000),(967205197323/1000000000000)]
  bw_check w0 [(391870059/40000000000), (391870059/312500000), (-7), (-462570443069/100000000000), (-231285221499/50000000000)]
  bw_check v0 [(39608129941/40000000000), (39608129941/20000000000), (-1), (-984505543/100000000000), (-98450553/10000000000)]
  bw_check w1 [(618725145203/1000000000000), (618725145203/500000000000), (-1), (-12002353383/25000000000), (-48009413521/100000000000)]
  bw_check v1 [(381274854797/1000000000000), (381274854797/250000000000), (-2), (-24105869009/25000000000), (-19284695203/20000000000)]
  bw_check w2 [(200412566319/250000000000), (200412566319/125000000000), (-1), (-690883889/3125000000), (-22108284437/100000000000)]
  bw_check v2 [(49587433681/250000000000), (49587433681/31250000000), (-3), (-40443086739/25000000000), (-6470893877/4000000000)]
  bw_check w3 [(967205197323/1000000000000), (967205197323/500000000000), (-1), (-3334460617/100000000000), (-666892121/20000000000)]
  bw_check v3 [(32794802677/1000000000000), (32794802677/31250000000), (-5), (-85437130783/25000000000), (-341748523081/100000000000)]
  have hA : (187790266121/125000000000) ≤ Lomax.avg (fun i ↦ p i*((-59083/12800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2397377359277/4000000000000)) (v := (200412566319/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(76499109615318493/51200000000000000), (76499109615318493/51200000000000000), 0, (4015395697/10000000000), (40153956971/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(15436951908014343/10240000000000000), (15436951908014343/10240000000000000), 0, (41046249021/100000000000), (20523124511/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(15330605293250297/10240000000000000), (15330605293250297/10240000000000000), 0, (5044369459/12500000000), (40354955673/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(77338676391004707/51200000000000000), (77338676391004707/51200000000000000), 0, (20622731991/50000000000), (41245463983/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_24 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-2947/640) (-58797/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(4980328929/500000000000),(155667611027/250000000000),(402150706573/500000000000),(193546520379/200000000000)]
  bw_check w0 [(4980328929/500000000000), (4980328929/3906250000), (-7), (-92182243197/20000000000), (-230455607957/50000000000)]
  bw_check v0 [(495019671071/500000000000), (495019671071/250000000000), (-1), (-200211943/20000000000), (-500529851/50000000000)]
  bw_check w1 [(155667611027/250000000000), (155667611027/125000000000), (-1), (-47373788237/100000000000), (-23686894113/50000000000)]
  bw_check v1 [(94332388973/250000000000), (94332388973/62500000000), (-2), (-97463631991/100000000000), (-9746363197/10000000000)]
  bw_check w2 [(402150706573/500000000000), (402150706573/250000000000), (-1), (-21778118813/100000000000), (-10889059401/50000000000)]
  bw_check v2 [(97849293427/500000000000), (97849293427/62500000000), (-3), (-163117962571/100000000000), (-8155898127/5000000000)]
  bw_check w3 [(193546520379/200000000000), (193546520379/100000000000), (-1), (-1639973381/50000000000), (-3279946751/100000000000)]
  bw_check v3 [(6453479621/200000000000), (6453479621/6250000000), (-5), (-343369790529/100000000000), (-171684895239/50000000000)]
  have hA : (1512381111813/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-117737/25600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2404665117007/4000000000000)) (v := (402150706573/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(154369532866595167/102400000000000000), (154369532866595167/102400000000000000), 0, (1282695561/3125000000), (41046257953/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(155057267090059169/102400000000000000), (155057267090059169/102400000000000000), 0, (41490780117/100000000000), (20745390059/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(154678384609243231/102400000000000000), (154678384609243231/102400000000000000), 0, (5155766383/12500000000), (8249226213/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(155366118832707233/102400000000000000), (155366118832707233/102400000000000000), 0, (20844883801/50000000000), (41689767603/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_25 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-58797/12800) (-29327/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10071433977/1000000000000),(625291678503/1000000000000),(100756737191/125000000000),(242019910051/250000000000)]
  bw_check w0 [(10071433977/1000000000000), (10071433977/7812500000), (-7), (-229902609089/50000000000), (-459805218107/100000000000)]
  bw_check v0 [(989928566023/1000000000000), (989928566023/500000000000), (-1), (-1012249403/100000000000), (-1012249391/100000000000)]
  bw_check w1 [(625291678503/1000000000000), (625291678503/500000000000), (-1), (-9390741051/20000000000), (-11738426311/25000000000)]
  bw_check v1 [(374708321497/1000000000000), (374708321497/250000000000), (-2), (-98160736509/100000000000), (-12270092061/12500000000)]
  bw_check w2 [(100756737191/125000000000), (100756737191/62500000000), (-1), (-21560466837/100000000000), (-10780233413/50000000000)]
  bw_check v2 [(24243262809/125000000000), (24243262809/15625000000), (-3), (-32803499619/20000000000), (-10251093629/6250000000)]
  bw_check w3 [(242019910051/250000000000), (242019910051/125000000000), (-1), (-162204611/5000000000), (-202755763/6250000000)]
  bw_check v3 [(7980089949/250000000000), (7980089949/7812500000), (-5), (-172225561743/50000000000), (-68890224687/20000000000)]
  have hA : (1519104018533/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-117451/25600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (602374162553/1000000000000)) (v := (100756737191/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(38764232782118377/25600000000000000), (38764232782118377/25600000000000000), 0, (41490563447/100000000000), (5186320431/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(7787302358521707/5120000000000000), (7787302358521707/5120000000000000), 0, (41934006541/100000000000), (20967003271/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(7768322791256213/5120000000000000), (7768322791256213/5120000000000000), 0, (5211248063/12500000000), (8337996901/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(39013892966771223/25600000000000000), (39013892966771223/25600000000000000), 0, (658321033/1562500000), (42132546113/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_26 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-29327/6400) (-58511/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(5091714703/500000000000),(627905585123/1000000000000),(100974304837/125000000000),(484211533939/500000000000)]
  bw_check w0 [(5091714703/500000000000), (5091714703/3906250000), (-7), (-229349672403/50000000000), (-91739868947/20000000000)]
  bw_check v0 [(494908285297/500000000000), (494908285297/250000000000), (-1), (-1023563529/100000000000), (-1023563517/100000000000)]
  bw_check w1 [(627905585123/1000000000000), (627905585123/500000000000), (-1), (-23268273301/50000000000), (-46536546591/100000000000)]
  bw_check v1 [(372094414877/1000000000000), (372094414877/250000000000), (-2), (-24715191339/25000000000), (-19772153067/20000000000)]
  bw_check w2 [(100974304837/125000000000), (100974304837/62500000000), (-1), (-21344766043/100000000000), (-1334047877/6250000000)]
  bw_check v2 [(24025695163/125000000000), (24025695163/15625000000), (-3), (-164918984801/100000000000), (-16491898477/10000000000)]
  bw_check w3 [(484211533939/500000000000), (484211533939/250000000000), (-1), (-802155841/25000000000), (-401077919/12500000000)]
  bw_check v3 [(15788466061/500000000000), (15788466061/15625000000), (-5), (-345532842131/100000000000), (-2159580263/625000000)]
  have hA : (1525840389341/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-23433/5120)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2414306521103/4000000000000)) (v := (100974304837/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(155745713503771039/102400000000000000), (155745713503771039/102400000000000000), 0, (41933792303/100000000000), (2620862019/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(156436205168806497/102400000000000000), (156436205168806497/102400000000000000), 0, (10594039489/25000000000), (42376157957/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(156055906568230303/102400000000000000), (156055906568230303/102400000000000000), 0, (10533190147/25000000000), (42132760589/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(156746398233265761/102400000000000000), (156746398233265761/102400000000000000), 0, (21287124443/50000000000), (42574248887/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_27 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-58511/12800) (-116879/25600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(160441157/15625000000),(314930563459/500000000000),(809092015311/1000000000000),(484339145097/500000000000)]
  bw_check w0 [(160441157/15625000000), (320882314/244140625), (-7), (-22893501113/5000000000), (-457870022189/100000000000)]
  bw_check v0 [(15464558843/15625000000), (15464558843/7812500000), (-1), (-1032131609/100000000000), (-1032131597/100000000000)]
  bw_check w1 [(314930563459/500000000000), (314930563459/250000000000), (-1), (-2311279587/5000000000), (-46225591729/100000000000)]
  bw_check v1 [(185069436541/500000000000), (185069436541/125000000000), (-2), (-99387701119/100000000000), (-49693850549/50000000000)]
  bw_check w2 [(809092015311/1000000000000), (809092015311/500000000000), (-1), (-21184262887/100000000000), (-5296065719/25000000000)]
  bw_check v2 [(190907984689/1000000000000), (190907984689/125000000000), (-3), (-16559637227/10000000000), (-165596372239/100000000000)]
  bw_check w3 [(484339145097/500000000000), (484339145097/250000000000), (-1), (-3182272413/100000000000), (-3182272401/100000000000)]
  bw_check v3 [(15660854903/500000000000), (15660854903/15625000000), (-5), (-69268876361/20000000000), (-173172190877/50000000000)]
  have hA : (765450733403/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-233901/51200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2417899666471/4000000000000)) (v := (809092015311/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(312872169415684023/204800000000000000), (312872169415684023/204800000000000000), 0, (42376080953/100000000000), (21188040477/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(313563688720294729/204800000000000000), (313563688720294729/204800000000000000), 0, (5324607501/12500000000), (42596860009/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(313493552083442871/204800000000000000), (313493552083442871/204800000000000000), 0, (42574489917/100000000000), (21287244959/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(314185071388053577/204800000000000000), (314185071388053577/204800000000000000), 0, (10698707961/25000000000), (8558966369/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_28 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-116879/25600) (-46723/10240), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10310898083/1000000000000),(630837307113/1000000000000),(32389531573/40000000000),(968805151689/1000000000000)]
  bw_check w0 [(10310898083/1000000000000), (10310898083/7812500000), (-7), (-114363846927/25000000000), (-457455387637/100000000000)]
  bw_check v0 [(989689101917/1000000000000), (989689101917/500000000000), (-1), (-1036442369/100000000000), (-259110589/25000000000)]
  bw_check w1 [(630837307113/1000000000000), (630837307113/500000000000), (-1), (-9214145663/20000000000), (-2879420519/6250000000)]
  bw_check v1 [(369162692887/1000000000000), (369162692887/250000000000), (-2), (-49825891503/50000000000), (-19930356597/20000000000)]
  bw_check w2 [(32389531573/40000000000), (32389531573/20000000000), (-1), (-21104418317/100000000000), (-10552209153/50000000000)]
  bw_check v2 [(7610468427/40000000000), (7610468427/5000000000), (-3), (-41483868253/25000000000), (-165935472981/100000000000)]
  bw_check w3 [(968805151689/1000000000000), (968805151689/500000000000), (-1), (-79229423/2500000000), (-3169176909/100000000000)]
  bw_check v3 [(31194848311/1000000000000), (31194848311/15625000000), (-6), (-86687557907/25000000000), (-69350046313/20000000000)]
  have hA : (383358706207/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-467373/102400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (241969164621/400000000000)) (v := (32389531573/160000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(62712700933793917/40960000000000000), (62712700933793917/40960000000000000), 0, (1331150041/3125000000), (42596801313/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(62781904114875523/40960000000000000), (62781904114875523/40960000000000000), 0, (21353545009/50000000000), (42707090019/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(62837076735034237/40960000000000000), (62837076735034237/40960000000000000), 0, (42794931239/100000000000), (1069873281/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(62906279916115843/40960000000000000), (62906279916115843/40960000000000000), 0, (42905001767/100000000000), (5363125221/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_0_29 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-46723/10240) (-114/25), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10339438181/1000000000000),(631487500123/1000000000000),(50635513001/62500000000),(193777889921/200000000000)]
  bw_check w0 [(10339438181/1000000000000), (10339438181/7812500000), (-7), (-457178974619/100000000000), (-114294743637/25000000000)]
  bw_check v0 [(989660561819/1000000000000), (989660561819/500000000000), (-1), (-519663077/50000000000), (-1039326141/100000000000)]
  bw_check w1 [(631487500123/1000000000000), (631487500123/500000000000), (-1), (-22983856569/50000000000), (-45967713127/100000000000)]
  bw_check v1 [(368512499877/1000000000000), (368512499877/250000000000), (-2), (-1559813511/1562500000), (-99828064683/100000000000)]
  bw_check w2 [(50635513001/62500000000), (50635513001/31250000000), (-1), (-2105133887/10000000000), (-21051338859/100000000000)]
  bw_check v2 [(11864486999/62500000000), (11864486999/7812500000), (-3), (-166161690441/100000000000), (-16616169041/10000000000)]
  bw_check w3 [(193777889921/200000000000), (193777889921/100000000000), (-1), (-1580238037/50000000000), (-1580238031/50000000000)]
  bw_check v3 [(6222110079/200000000000), (6222110079/3125000000), (-6), (-173510413829/50000000000), (-173510413797/50000000000)]
  have hA : (95945298261/62500000000) ≤ Lomax.avg (fun i ↦ p i*((-467087/102400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (96835383837/160000000000)) (v := (50635513001/250000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(627818711002316037/409600000000000000), (627818711002316037/409600000000000000), 0, (42707037431/100000000000), (5338379679/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(628511083996750587/409600000000000000), (628511083996750587/409600000000000000), 0, (21408629489/50000000000), (42817258979/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(629063129369828613/409600000000000000), (629063129369828613/409600000000000000), 0, (42905054259/100000000000), (2145252713/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(629755502364263163/409600000000000000), (629755502364263163/409600000000000000), 0, (10753764471/25000000000), (8603011577/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_0 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-9/2) (-114889/25600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11053142923/1000000000000),(647044759049/1000000000000),(102541053887/125000000000),(970860105889/1000000000000)]
  bw_check w0 [(11053142923/1000000000000), (11053142923/7812500000), (-7), (-14078251451/3125000000), (-450504046361/100000000000)]
  bw_check v0 [(988946857077/1000000000000), (988946857077/500000000000), (-1), (-222293657/20000000000), (-69466767/6250000000)]
  bw_check w1 [(647044759049/1000000000000), (647044759049/500000000000), (-1), (-8706796151/20000000000), (-5441747593/12500000000)]
  bw_check v1 [(352955240951/1000000000000), (352955240951/250000000000), (-2), (-20828280527/20000000000), (-52070701307/50000000000)]
  bw_check w2 [(102541053887/125000000000), (102541053887/62500000000), (-1), (-19805049323/100000000000), (-618907791/3125000000)]
  bw_check v2 [(22458946113/125000000000), (22458946113/15625000000), (-3), (-85831235603/50000000000), (-6866498847/4000000000)]
  bw_check w3 [(970860105889/1000000000000), (970860105889/500000000000), (-1), (-739322333/25000000000), (-73932233/2500000000)]
  bw_check v3 [(29139894111/1000000000000), (29139894111/15625000000), (-6), (-353564711227/100000000000), (-176782355583/50000000000)]
  have hA : (1576200133169/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-230089/51200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2449286438957/4000000000000)) (v := (102541053887/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(321729053072954709/204800000000000000), (321729053072954709/204800000000000000), 0, (45167584807/100000000000), (5645948101/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(323252509237985963/204800000000000000), (323252509237985963/204800000000000000), 0, (22819994349/50000000000), (45639988699/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(322359065308036437/204800000000000000), (322359065308036437/204800000000000000), 0, (1814528563/4000000000), (11340803519/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(323882521473067691/204800000000000000), (323882521473067691/204800000000000000), 0, (22917348441/50000000000), (45834696883/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_1 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-114889/25600) (-57289/12800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11186728991/1000000000000),(649814211639/1000000000000),(205528005711/250000000000),(485600917729/500000000000)]
  bw_check w0 [(11186728991/1000000000000), (11186728991/7812500000), (-7), (-89860542301/20000000000), (-224651355717/50000000000)]
  bw_check v0 [(988813271009/1000000000000), (988813271009/500000000000), (-1), (-1124977109/100000000000), (-140622137/12500000000)]
  bw_check w1 [(649814211639/1000000000000), (649814211639/500000000000), (-1), (-10776719631/25000000000), (-43106878513/100000000000)]
  bw_check v1 [(350185788361/1000000000000), (350185788361/250000000000), (-2), (-104929144153/100000000000), (-26232286033/25000000000)]
  bw_check w2 [(205528005711/250000000000), (205528005711/125000000000), (-1), (-9793930621/50000000000), (-19587861231/100000000000)]
  bw_check v2 [(44471994289/250000000000), (44471994289/31250000000), (-3), (-276256203/160000000), (-43165031711/25000000000)]
  bw_check w3 [(485600917729/500000000000), (485600917729/250000000000), (-1), (-730524221/25000000000), (-365262109/12500000000)]
  bw_check v3 [(14399082271/500000000000), (14399082271/7812500000), (-6), (-35474436253/10000000000), (-354744362469/100000000000)]
  have hA : (1583646526453/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-229467/51200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (613578699733/1000000000000)) (v := (205528005711/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(80812956424583613/51200000000000000), (80812956424583613/51200000000000000), 0, (45639777241/100000000000), (22819888621/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(81194602375817539/51200000000000000), (81194602375817539/51200000000000000), 0, (4611092397/10000000000), (46110923971/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(80970801932969661/51200000000000000), (80970801932969661/51200000000000000), 0, (45834908767/100000000000), (1432340899/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(81352447884203587/51200000000000000), (81352447884203587/51200000000000000), 0, (46305139193/100000000000), (23152569597/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_2 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-57289/12800) (-28489/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11390106423/1000000000000),(130789895443/200000000000),(824761349991/1000000000000),(194341429791/200000000000)]
  bw_check w0 [(11390106423/1000000000000), (11390106423/7812500000), (-7), (-447501015831/100000000000), (-5593762697/1250000000)]
  bw_check v0 [(988609893577/1000000000000), (988609893577/500000000000), (-1), (-572773527/50000000000), (-1145547041/100000000000)]
  bw_check w1 [(130789895443/200000000000), (130789895443/100000000000), (-1), (-10618129563/25000000000), (-42472518241/100000000000)]
  bw_check v1 [(69210104557/200000000000), (69210104557/50000000000), (-2), (-53058524753/50000000000), (-21223409897/20000000000)]
  bw_check w2 [(824761349991/1000000000000), (824761349991/500000000000), (-1), (-2408265091/12500000000), (-19266120717/100000000000)]
  bw_check v2 [(175238650009/1000000000000), (175238650009/125000000000), (-3), (-87080325993/50000000000), (-34832130391/20000000000)]
  bw_check w3 [(194341429791/200000000000), (194341429791/100000000000), (-1), (-574016141/20000000000), (-2870080693/100000000000)]
  bw_check v3 [(5658570209/200000000000), (5658570209/3125000000), (-6), (-178257305987/50000000000), (-356514611913/100000000000)]
  have hA : (1594844651091/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-114267/25600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (307726010323/500000000000)) (v := (824761349991/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(20298514472354563/12800000000000000), (20298514472354563/12800000000000000), 0, (23055126687/50000000000), (368882027/800000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(20489920050775469/12800000000000000), (20489920050775469/12800000000000000), 0, (9409757789/20000000000), (23524394473/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(20338103017154131/12800000000000000), (20338103017154131/12800000000000000), 0, (90439639/195312500), (46305095169/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(20529508595575037/12800000000000000), (20529508595575037/12800000000000000), 0, (47241812389/100000000000), (4724181239/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_3 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-28489/6400) (-14089/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(11807887609/1000000000000),(33107505801/50000000000),(414983303833/500000000000),(972692075417/1000000000000)]
  bw_check w0 [(11807887609/1000000000000), (11807887609/7812500000), (-7), (-221949376483/50000000000), (-88779750579/20000000000)]
  bw_check v0 [(988192112391/1000000000000), (988192112391/500000000000), (-1), (-296953861/25000000000), (-148476929/12500000000)]
  bw_check w1 [(33107505801/50000000000), (33107505801/25000000000), (-1), (-5153287343/12500000000), (-41226298733/100000000000)]
  bw_check v1 [(16892494199/50000000000), (16892494199/12500000000), (-2), (-3391105039/3125000000), (-108515361227/100000000000)]
  bw_check w2 [(414983303833/500000000000), (414983303833/250000000000), (-1), (-18636981077/100000000000), (-9318490533/50000000000)]
  bw_check v2 [(85016696167/500000000000), (85016696167/62500000000), (-3), (-35435208717/20000000000), (-88588021777/50000000000)]
  bw_check w3 [(972692075417/1000000000000), (972692075417/500000000000), (-1), (-1384385809/50000000000), (-1384385803/50000000000)]
  bw_check v3 [(27307924583/1000000000000), (27307924583/15625000000), (-6), (-360057834139/100000000000), (-180028917039/50000000000)]
  have hA : (1617342635829/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-56667/12800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (309577085839/500000000000)) (v := (414983303833/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(10244754796317679/6400000000000000), (10244754796317679/6400000000000000), 0, (9409357141/20000000000), (23523392853/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(10437311743709537/6400000000000000), (10437311743709537/6400000000000000), 0, (48908906311/100000000000), (6113613289/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(10264673994901663/6400000000000000), (10264673994901663/6400000000000000), 0, (4724103007/10000000000), (47241030071/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(10457230942293521/6400000000000000), (10457230942293521/6400000000000000), 0, (9819914099/20000000000), (767180789/1562500000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_4 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-14089/3200) (-27867/6400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(6194281529/500000000000),(84116725347/125000000000),(836714727377/1000000000000),(19479072139/20000000000)]
  bw_check w0 [(6194281529/500000000000), (6194281529/3906250000), (-7), (-43909815663/10000000000), (-439098156559/100000000000)]
  bw_check v0 [(493805718471/500000000000), (493805718471/250000000000), (-1), (-311648527/25000000000), (-77912131/6250000000)]
  bw_check w1 [(84116725347/125000000000), (84116725347/62500000000), (-1), (-19805415781/50000000000), (-39610831551/100000000000)]
  bw_check v1 [(40883274653/125000000000), (40883274653/31250000000), (-2), (-55879634533/50000000000), (-22351853809/20000000000)]
  bw_check w2 [(836714727377/1000000000000), (836714727377/500000000000), (-1), (-8913604707/50000000000), (-17827209403/100000000000)]
  bw_check v2 [(163285272623/1000000000000), (163285272623/125000000000), (-3), (-90612823461/50000000000), (-181225646891/100000000000)]
  bw_check w3 [(19479072139/20000000000), (19479072139/10000000000), (-1), (-2639160799/100000000000), (-2639160787/100000000000)]
  bw_check v3 [(520927861/20000000000), (520927861/312500000), (-6), (-364787598319/100000000000), (-182393799129/50000000000)]
  have hA : (1647547770829/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-11209/2560)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2495990700161/4000000000000)) (v := (836714727377/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(83497868144866537/51200000000000000), (83497868144866537/51200000000000000), 0, (12227039207/25000000000), (48908156829/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(85050374360366679/51200000000000000), (85050374360366679/51200000000000000), 0, (50750418843/100000000000), (12687604711/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(83658517372522921/51200000000000000), (83658517372522921/51200000000000000), 0, (1964014847/4000000000), (6137546397/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(85211023588023063/51200000000000000), (85211023588023063/51200000000000000), 0, (2037565113/4000000000), (25469563913/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_5 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-27867/6400) (-6889/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(2599483749/200000000000),(1367075587/2000000000),(421622807817/500000000000),(121894793559/125000000000)]
  bw_check w0 [(2599483749/200000000000), (2599483749/1562500000), (-7), (-10857511249/2500000000), (-434300449889/100000000000)]
  bw_check v0 [(197400516251/200000000000), (197400516251/100000000000), (-1), (-654131217/50000000000), (-654131211/50000000000)]
  bw_check w1 [(1367075587/2000000000), (1367075587/1000000000), (-1), (-4755916629/12500000000), (-38047333021/100000000000)]
  bw_check v1 [(632924413/2000000000), (632924413/500000000), (-2), (-1797736649/1562500000), (-23011029103/20000000000)]
  bw_check w2 [(421622807817/500000000000), (421622807817/250000000000), (-1), (-17049700447/100000000000), (-4262425109/25000000000)]
  bw_check v2 [(78377192183/500000000000), (78377192183/62500000000), (-3), (-37061502591/20000000000), (-46326878231/25000000000)]
  bw_check w3 [(121894793559/125000000000), (121894793559/62500000000), (-1), (-2515541253/100000000000), (-2515541241/100000000000)]
  bw_check v3 [(3105206441/125000000000), (3105206441/1953125000), (-6), (-184761676887/50000000000), (-369523353713/100000000000)]
  have hA : (1677985686537/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-55423/12800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2514939176351/4000000000000)) (v := (421622807817/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(680398155901987/409600000000000), (680398155901987/409600000000000), 0, (50749707647/100000000000), (396482091/781250000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(86614061655438697/51200000000000000), (86614061655438697/51200000000000000), 0, (52572264511/100000000000), (821441633/1562500000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(85211672645950103/51200000000000000), (85211672645950103/51200000000000000), 0, (50939889529/100000000000), (5093988953/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(3471038592545617/2048000000000000), (3471038592545617/2048000000000000), 0, (2637950741/5000000000), (52759014821/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_6 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-6889/1600) (-13467/3200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(13966465223/1000000000000),(699090100429/1000000000000),(852641244379/1000000000000),(244216063029/250000000000)]
  bw_check w0 [(13966465223/1000000000000), (13966465223/7812500000), (-7), (-427109616429/100000000000), (-213554808179/50000000000)]
  bw_check v0 [(986033534777/1000000000000), (986033534777/500000000000), (-1), (-1406491407/100000000000), (-281298279/20000000000)]
  bw_check w1 [(699090100429/1000000000000), (699090100429/500000000000), (-1), (-17898782303/50000000000), (-7159512919/20000000000)]
  bw_check v1 [(300909899571/1000000000000), (300909899571/250000000000), (-2), (-12009443961/10000000000), (-120094439589/100000000000)]
  bw_check w2 [(852641244379/1000000000000), (852641244379/500000000000), (-1), (-1992705013/12500000000), (-15941640093/100000000000)]
  bw_check v2 [(147358755621/1000000000000), (147358755621/125000000000), (-3), (-23936064389/12500000000), (-191488515081/100000000000)]
  bw_check w3 [(244216063029/250000000000), (244216063029/125000000000), (-1), (-1170379011/50000000000), (-234075801/10000000000)]
  bw_check v3 [(5783936971/250000000000), (5783936971/3906250000), (-6), (-94159408261/25000000000), (-376637632983/100000000000)]
  have hA : (43101692443/25000000000) ≤ Lomax.avg (fun i ↦ p i*((-5449/1280)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2542562062147/4000000000000)) (v := (852641244379/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(43304469480574091/25600000000000000), (43304469480574091/25600000000000000), 0, (10513269989/20000000000), (26283174973/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(1795437723329181/1024000000000000), (1795437723329181/1024000000000000), 0, (2807661613/5000000000), (56153232261/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(1735452921601379/1024000000000000), (1735452921601379/1024000000000000), 0, (26377595131/50000000000), (52755190263/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(44967796642689909/25600000000000000), (44967796642689909/25600000000000000), 0, (56335425193/100000000000), (28167712597/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_7 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-13467/3200) (-3289/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(15370070047/1000000000000),(179782804527/250000000000),(432219337811/500000000000),(978961871271/1000000000000)]
  bw_check w0 [(15370070047/1000000000000), (15370070047/7812500000), (-7), (-208766658217/50000000000), (-208766658181/50000000000)]
  bw_check v0 [(984629929953/1000000000000), (984629929953/500000000000), (-1), (-48404419/3125000000), (-387235349/25000000000)]
  bw_check w1 [(179782804527/250000000000), (179782804527/125000000000), (-1), (-32971143711/100000000000), (-329711437/1000000000)]
  bw_check v1 [(70217195473/250000000000), (70217195473/62500000000), (-2), (-25397353743/20000000000), (-63493384347/50000000000)]
  bw_check w2 [(432219337811/500000000000), (432219337811/250000000000), (-1), (-7283745633/50000000000), (-2913498251/20000000000)]
  bw_check v2 [(67780662189/500000000000), (67780662189/62500000000), (-3), (-199833116273/100000000000), (-99916558121/50000000000)]
  bw_check w3 [(978961871271/1000000000000), (978961871271/500000000000), (-1), (-1063129193/50000000000), (-1063129187/50000000000)]
  bw_check v3 [(21038128729/1000000000000), (21038128729/15625000000), (-6), (-77228376681/20000000000), (-24133867709/6250000000)]
  have hA : (17862767743/10000000000) ≤ Lomax.avg (fun i ↦ p i*((-26623/6400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (322237729381/500000000000)) (v := (432219337811/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(5610683111868777/3200000000000000), (5610683111868777/3200000000000000), 0, (56152166913/100000000000), (28076083457/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(5811114979543759/3200000000000000), (5811114979543759/3200000000000000), 0, (29831082481/50000000000), (59662164963/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(5621056375976241/3200000000000000), (5621056375976241/3200000000000000), 0, (56336880369/100000000000), (5633688037/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(5821488243651223/3200000000000000), (5821488243651223/3200000000000000), 0, (59840513121/100000000000), (29920256561/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_8 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-3289/800) (-6267/1600), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(1773950447/100000000000),(186903988681/250000000000),(440316463933/500000000000),(6136023233/6250000000)]
  bw_check w0 [(1773950447/100000000000), (1773950447/1562500000), (-6), (-201598061783/50000000000), (-80639224701/20000000000)]
  bw_check v0 [(98226049553/100000000000), (98226049553/50000000000), (-1), (-357974709/20000000000), (-1789873533/100000000000)]
  bw_check w1 [(186903988681/250000000000), (186903988681/125000000000), (-1), (-14543293121/50000000000), (-29086586231/100000000000)]
  bw_check v1 [(63096011319/250000000000), (63096011319/62500000000), (-2), (-68840168123/50000000000), (-5507213449/4000000000)]
  bw_check w2 [(440316463933/500000000000), (440316463933/250000000000), (-1), (-12711439387/100000000000), (-794464961/6250000000)]
  bw_check v2 [(59683536067/500000000000), (59683536067/31250000000), (-4), (-212555189399/100000000000), (-106277594679/50000000000)]
  bw_check w3 [(6136023233/6250000000), (6136023233/3125000000), (-1), (-1840461339/100000000000), (-1840461327/100000000000)]
  bw_check v3 [(113976767/6250000000), (113976767/97656250), (-6), (-2502713821/625000000), (-400434211299/100000000000)]
  have hA : (376229805231/200000000000) ≤ Lomax.avg (fun i ↦ p i*((-2569/640)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (131387605217/200000000000)) (v := (440316463933/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(5810085360016369/3200000000000000), (5810085360016369/3200000000000000), 0, (29822222643/50000000000), (59644445287/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(6218700812241239/3200000000000000), (6218700812241239/3200000000000000), 0, (66441020249/100000000000), (66441020251/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(5820652955150761/3200000000000000), (5820652955150761/3200000000000000), 0, (2393046549/4000000000), (29913081863/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(6229268407375631/3200000000000000), (6229268407375631/3200000000000000), 0, (66610808549/100000000000), (8326351069/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_9 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-6267/1600) (-1489/400), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(10731926111/500000000000),(391251483071/500000000000),(112450276457/125000000000),(492468323641/500000000000)]
  bw_check w0 [(10731926111/500000000000), (10731926111/7812500000), (-6), (-76827701021/20000000000), (-96034626261/25000000000)]
  bw_check v0 [(489268073889/500000000000), (489268073889/250000000000), (-1), (-542438771/25000000000), (-33902423/1562500000)]
  bw_check w1 [(391251483071/500000000000), (391251483071/250000000000), (-1), (-12262878301/50000000000), (-24525756591/100000000000)]
  bw_check v1 [(108748516929/500000000000), (108748516929/62500000000), (-3), (-152557006611/100000000000), (-7627850329/5000000000)]
  bw_check w2 [(112450276457/125000000000), (112450276457/62500000000), (-1), (-5290130023/50000000000), (-2116052007/20000000000)]
  bw_check v2 [(12549723543/125000000000), (12549723543/7812500000), (-4), (-114930755029/50000000000), (-229861510017/100000000000)]
  bw_check w3 [(492468323641/500000000000), (492468323641/250000000000), (-1), (-75889787/5000000000), (-94862233/6250000000)]
  bw_check v3 [(7531676359/500000000000), (7531676359/3906250000), (-7), (-104887261441/25000000000), (-104887261423/25000000000)]
  have hA : (2010343293551/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-12223/3200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1344252838651/2000000000000)) (v := (112450276457/500000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(12437339219366067/6400000000000000), (12437339219366067/6400000000000000), 0, (33220259247/50000000000), (2076266203/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(13273464485006989/6400000000000000), (13273464485006989/12800000000000000), 1, (72946890033/100000000000), (18236722511/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(12458929672445811/6400000000000000), (12458929672445811/6400000000000000), 0, (66613961821/100000000000), (66613961823/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(13295054938086733/6400000000000000), (13295054938086733/12800000000000000), 1, (73109416649/100000000000), (3655470833/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_10 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1489/400) (-2667/800), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(28522496093/1000000000000),(207012685021/250000000000),(57689947769/62500000000),(98870320351/100000000000)]
  bw_check w0 [(28522496093/1000000000000), (28522496093/15625000000), (-6), (-11115819271/3125000000), (-355706216611/100000000000)]
  bw_check v0 [(971477503907/1000000000000), (971477503907/500000000000), (-1), (-723429163/25000000000), (-18085729/625000000)]
  bw_check w1 [(207012685021/250000000000), (207012685021/125000000000), (-1), (-9434042311/50000000000), (-18868084611/100000000000)]
  bw_check v1 [(42987314979/250000000000), (42987314979/31250000000), (-3), (-17605558463/10000000000), (-176055584599/100000000000)]
  bw_check w2 [(57689947769/62500000000), (57689947769/31250000000), (-1), (-8008361389/100000000000), (-4004180689/50000000000)]
  bw_check v2 [(4810052231/62500000000), (4810052231/3906250000), (-4), (-256445861401/100000000000), (-3205573267/1250000000)]
  bw_check w3 [(98870320351/100000000000), (98870320351/50000000000), (-1), (-1136109001/100000000000), (-284027247/25000000000)]
  bw_check v3 [(1129679649/100000000000), (1129679649/781250000), (-7), (-22416180451/5000000000), (-448323608949/100000000000)]
  have hA : (220929692903/100000000000) ≤ Lomax.avg (fun i ↦ p i*((-1129/320)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2768315603991/4000000000000)) (v := (57689947769/250000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(13267477722979151/6400000000000000), (13267477722979151/12800000000000000), 1, (36450888311/50000000000), (72901776633/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(14989370028661553/6400000000000000), (14989370028661553/12800000000000000), 1, (85104329469/100000000000), (2127608237/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(13289630662922447/6400000000000000), (13289630662922447/12800000000000000), 1, (73068609131/100000000000), (36534304571/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(15011522968604849/6400000000000000), (15011522968604849/12800000000000000), 1, (85252011367/100000000000), (42626005689/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_11 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-2667/800) (-589/200), profile r t < profile r (-453/100) := by
  let p : Fin 4 → ℝ := ![(41511980137/1000000000000),(876600575853/1000000000000),(946501806891/1000000000000),(1550490457/1562500000)]
  bw_check w0 [(41511980137/1000000000000), (41511980137/31250000000), (-5), (-318177321561/100000000000), (-31817732151/10000000000)]
  bw_check v0 [(958488019863/1000000000000), (958488019863/500000000000), (-1), (-2119910773/50000000000), (-2119910767/50000000000)]
  bw_check w1 [(876600575853/1000000000000), (876600575853/500000000000), (-1), (-13170383413/100000000000), (-6585191701/50000000000)]
  bw_check v1 [(123399424147/1000000000000), (123399424147/62500000000), (-4), (-6538527607/3125000000), (-104616441691/50000000000)]
  bw_check w2 [(946501806891/1000000000000), (946501806891/500000000000), (-1), (-85909999/1562500000), (-1374559981/25000000000)]
  bw_check v2 [(53498193109/1000000000000), (53498193109/31250000000), (-5), (-18300671247/6250000000), (-292810739901/100000000000)]
  bw_check w3 [(1550490457/1562500000), (1550490457/781250000), (-1), (-48223737/6250000000), (-771579779/100000000000)]
  bw_check v3 [(12009543/1562500000), (96076344/48828125), (-8), (-486834079819/100000000000), (-486834079737/100000000000)]
  have hA : (19396826653/7812500000) ≤ Lomax.avg (fun i ↦ p i*((-5023/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (2856928255361/4000000000000)) (v := (946501806891/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial10
  · bw_check l0 [(14990017685037637/6400000000000000), (14990017685037637/12800000000000000), 1, (85108650147/100000000000), (42554325079/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(16767027059872179/6400000000000000), (16767027059872179/12800000000000000), 1, (2407790731/2500000000), (96311629251/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(15012733728403021/6400000000000000), (15012733728403021/12800000000000000), 1, (85260076577/100000000000), (21315019147/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(16789743103237563/6400000000000000), (16789743103237563/12800000000000000), 1, (24111754499/25000000000), (96447018007/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_12 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-589/200) (-409/160), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(2402054489/40000000000),(91288453641/100000000000),(481548743721/500000000000),(198955325551/200000000000)]
  bw_check w0 [(2402054489/40000000000), (2402054489/1250000000), (-5), (-281255504607/100000000000), (-70313876139/25000000000)]
  bw_check v0 [(37597945511/40000000000), (37597945511/20000000000), (-1), (-387062787/6250000000), (-6193004581/100000000000)]
  bw_check w1 [(91288453641/100000000000), (91288453641/50000000000), (-1), (-9114587257/100000000000), (-4557293623/50000000000)]
  bw_check v1 [(8711546359/100000000000), (8711546359/6250000000), (-4), (-24405208727/10000000000), (-244052087229/100000000000)]
  bw_check w2 [(481548743721/500000000000), (481548743721/250000000000), (-1), (-3760063929/100000000000), (-3760063917/100000000000)]
  bw_check v2 [(18451256279/500000000000), (18451256279/15625000000), (-5), (-164973781973/50000000000), (-65989512779/20000000000)]
  bw_check w3 [(198955325551/200000000000), (198955325551/100000000000), (-1), (-523706179/100000000000), (-261853083/50000000000)]
  bw_check v3 [(1044674449/200000000000), (1044674449/781250000), (-8), (-105092241241/20000000000), (-131365301531/25000000000)]
  have hA : (691033663691/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-4401/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (366351251729/500000000000)) (v := (481548743721/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(1047963919146159/400000000000000), (1047963919146159/800000000000000), 1, (48156994441/50000000000), (96313988893/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(580949579216939/200000000000000), (580949579216939/400000000000000), 1, (106634660371/100000000000), (53317330191/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(524704282688661/200000000000000), (524704282688661/400000000000000), 1, (96451746621/100000000000), (12056468329/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(1163343804665041/400000000000000), (1163343804665041/800000000000000), 1, (53379459023/50000000000), (106758918057/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_13 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-409/160) (-867/400), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(10765812633/125000000000),(469619590251/500000000000),(243670681011/250000000000),(498226544537/500000000000)]
  bw_check w0 [(10765812633/125000000000), (10765812633/7812500000), (-4), (-245193812107/100000000000), (-122596906033/50000000000)]
  bw_check v0 [(114234187367/125000000000), (114234187367/62500000000), (-1), (-4503156047/50000000000), (-9006312083/100000000000)]
  bw_check w1 [(469619590251/500000000000), (469619590251/250000000000), (-1), (-6268511393/100000000000), (-3134255691/50000000000)]
  bw_check v1 [(30380409749/500000000000), (30380409749/15625000000), (-5), (-280081011409/100000000000), (-280081011357/100000000000)]
  bw_check w2 [(243670681011/250000000000), (243670681011/125000000000), (-1), (-1282163611/50000000000), (-256432721/10000000000)]
  bw_check v2 [(6329318989/250000000000), (6329318989/3906250000), (-6), (-183813413621/50000000000), (-367626827181/100000000000)]
  bw_check w3 [(498226544537/500000000000), (498226544537/250000000000), (-1), (-355321617/100000000000), (-88830401/25000000000)]
  bw_check v3 [(1773455463/500000000000), (1773455463/976562500), (-9), (-141041955409/25000000000), (-112833564309/20000000000)]
  have hA : (3052204930687/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-3779/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (749125373671/1000000000000)) (v := (243670681011/1000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(4647625849715387/1600000000000000), (4647625849715387/3200000000000000), 1, (21327057799/20000000000), (53317644503/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(5113581832138749/1600000000000000), (5113581832138749/3200000000000000), 1, (58094823749/50000000000), (116189647509/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(4653473946059651/1600000000000000), (4653473946059651/3200000000000000), 1, (106761039653/100000000000), (6672564979/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(5119429928483013/1600000000000000), (5119429928483013/3200000000000000), 1, (23260789229/20000000000), (29075986539/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_14 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-867/400) (-1423/800), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(61026813471/500000000000),(957987800373/1000000000000),(982696218911/1000000000000),(498796392879/500000000000)]
  bw_check w0 [(61026813471/500000000000), (61026813471/31250000000), (-4), (-21032947659/10000000000), (-52582369137/25000000000)]
  bw_check v0 [(438973186529/500000000000), (438973186529/250000000000), (-1), (-6508488289/50000000000), (-13016976567/100000000000)]
  bw_check w1 [(957987800373/1000000000000), (957987800373/500000000000), (-1), (-4292023561/100000000000), (-85840471/2000000000)]
  bw_check v1 [(42012199627/1000000000000), (42012199627/31250000000), (-5), (-316979523577/100000000000), (-158489761763/50000000000)]
  bw_check w2 [(982696218911/1000000000000), (982696218911/500000000000), (-1), (-436381033/25000000000), (-43638103/2500000000)]
  bw_check v2 [(17303781089/1000000000000), (17303781089/15625000000), (-6), (-81136604831/20000000000), (-202841512047/50000000000)]
  bw_check w3 [(498796392879/500000000000), (498796392879/250000000000), (-1), (-241011629/100000000000), (-48202323/20000000000)]
  bw_check v3 [(1203607121/500000000000), (1203607121/976562500), (-9), (-602928511661/100000000000), (-60292851157/10000000000)]
  have hA : (167326004481/50000000000) ≤ Lomax.avg (fun i ↦ p i*((-3157/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (191270651999/250000000000)) (v := (982696218911/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(5113543363648511/1600000000000000), (5113543363648511/3200000000000000), 1, (23237779043/20000000000), (58094447613/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(5589424745822023/1600000000000000), (5589424745822023/3200000000000000), 1, (31271818621/25000000000), (25017454899/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(5119439540961977/1600000000000000), (5119439540961977/3200000000000000), 1, (116304133909/100000000000), (726900837/625000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(5595320923135489/1600000000000000), (5595320923135489/3200000000000000), 1, (31298176743/25000000000), (125192706983/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_15 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1423/800) (-507/320), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(156888678969/1000000000000),(484137905107/500000000000),(30844237617/31250000000),(249550121493/250000000000)]
  bw_check w0 [(156888678969/1000000000000), (156888678969/125000000000), (-3), (-185221877641/100000000000), (-18522187761/10000000000)]
  bw_check v0 [(843111321031/1000000000000), (843111321031/500000000000), (-1), (-17065627633/100000000000), (-8532813811/50000000000)]
  bw_check w1 [(484137905107/500000000000), (484137905107/250000000000), (-1), (-3223830443/100000000000), (-3223830431/100000000000)]
  bw_check v1 [(15862094893/500000000000), (15862094893/15625000000), (-5), (-345067580457/100000000000), (-172533790203/50000000000)]
  bw_check w2 [(30844237617/31250000000), (30844237617/15625000000), (-1), (-261388609/20000000000), (-1306943033/100000000000)]
  bw_check v2 [(405762383/31250000000), (405762383/244140625), (-7), (-434400693073/100000000000), (-217200346501/50000000000)]
  bw_check w3 [(249550121493/250000000000), (249550121493/125000000000), (-1), (-90056757/50000000000), (-180113501/100000000000)]
  bw_check v3 [(449878507/250000000000), (449878507/244140625), (-10), (-316011931769/50000000000), (-632023863437/100000000000)]
  have hA : (3571394411459/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-5381/3200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3110380578899/4000000000000)) (v := (30844237617/125000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(8944566346429551/2560000000000000), (8944566346429551/5120000000000000), 1, (125103897723/100000000000), (62551948867/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(46657488452222933/12800000000000000), (46657488452222933/25600000000000000), 1, (64669413379/50000000000), (129338826769/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(44770208481127467/12800000000000000), (44770208481127467/25600000000000000), 1, (125209775797/100000000000), (1956402747/1562500000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(9340973040240529/2560000000000000), (9340973040240529/5120000000000000), 1, (8090019801/6250000000), (129440316827/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_16 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-507/320) (-4759/3200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(44287348501/250000000000),(486230392341/500000000000),(988757176353/1000000000000),(998444216101/1000000000000)]
  bw_check w0 [(44287348501/250000000000), (44287348501/31250000000), (-3), (-173076186861/100000000000), (-17307618683/10000000000)]
  bw_check v0 [(205712651499/250000000000), (205712651499/125000000000), (-1), (-19498061853/100000000000), (-9749030921/50000000000)]
  bw_check w1 [(486230392341/500000000000), (486230392341/250000000000), (-1), (-1396276429/50000000000), (-1396276423/50000000000)]
  bw_check v1 [(13769607659/500000000000), (13769607659/7812500000), (-6), (-179607213939/50000000000), (-359214427817/100000000000)]
  bw_check w2 [(988757176353/1000000000000), (988757176353/500000000000), (-1), (-1130650197/100000000000), (-141331273/12500000000)]
  bw_check v2 [(11242823647/1000000000000), (11242823647/7812500000), (-7), (-448802525221/100000000000), (-8976050503/2000000000)]
  bw_check w3 [(998444216101/1000000000000), (998444216101/500000000000), (-1), (-155699543/100000000000), (-15569953/10000000000)]
  bw_check v3 [(1555783899/1000000000000), (1555783899/976562500), (-10), (-646577574567/100000000000), (-323288787233/50000000000)]
  have hA : (460653934187/125000000000) ≤ Lomax.avg (fun i ↦ p i*((-9829/6400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (156840578557/200000000000)) (v := (988757176353/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(23329729244602029/6400000000000000), (23329729244602029/12800000000000000), 1, (129343049007/100000000000), (129343049019/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(23817503443914299/6400000000000000), (23817503443914299/12800000000000000), 1, (32853068969/25000000000), (8213267243/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(23353459416834501/6400000000000000), (23353459416834501/12800000000000000), 1, (129444713761/100000000000), (32361178443/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(23841233616146771/6400000000000000), (23841233616146771/12800000000000000), 1, (131511859607/100000000000), (65755929809/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_17 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-4759/3200) (-9207/6400), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(9401280487/50000000000),(974347059883/1000000000000),(61846203191/62500000000),(199710685119/200000000000)]
  bw_check w0 [(9401280487/50000000000), (9401280487/6250000000), (-3), (-167117710353/100000000000), (-83558855161/50000000000)]
  bw_check v0 [(40598719513/50000000000), (40598719513/25000000000), (-1), (-4165729569/20000000000), (-10414323917/50000000000)]
  bw_check w1 [(974347059883/1000000000000), (974347059883/500000000000), (-1), (-1299385727/50000000000), (-1299385721/50000000000)]
  bw_check v1 [(25652940117/1000000000000), (25652940117/15625000000), (-6), (-183154854487/50000000000), (-366309708913/100000000000)]
  bw_check w2 [(61846203191/62500000000), (61846203191/31250000000), (-1), (-1051584721/100000000000), (-262896177/25000000000)]
  bw_check v2 [(653796809/62500000000), (653796809/488281250), (-7), (-456012522243/100000000000), (-114003130543/25000000000)]
  bw_check w3 [(199710685119/200000000000), (199710685119/100000000000), (-1), (-5790487/4000000000), (-72381081/50000000000)]
  bw_check v3 [(289314881/200000000000), (289314881/195312500), (-10), (-163463924933/25000000000), (-653855699631/100000000000)]
  have hA : (1871258223303/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-749/512)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1575232673137/2000000000000)) (v := (61846203191/250000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(19054205157543461/5120000000000000), (19054205157543461/10240000000000000), 1, (131413338127/100000000000), (131413338139/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(96250820510408519/25600000000000000), (96250820510408519/51200000000000000), 1, (33109128659/25000000000), (16554564331/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(95366021555818681/25600000000000000), (95366021555818681/51200000000000000), 1, (16439124941/12500000000), (6575649977/5000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(19269163255701979/5120000000000000), (19269163255701979/10240000000000000), 1, (16566895253/12500000000), (33133790509/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_18 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-9207/6400) (-18103/12800), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(96826575011/500000000000),(243810606909/250000000000),(98990985509/100000000000),(998605125087/1000000000000)]
  bw_check w0 [(96826575011/500000000000), (96826575011/62500000000), (-3), (-164168660671/100000000000), (-1026054129/625000000)]
  bw_check v0 [(403173424989/500000000000), (403173424989/250000000000), (-1), (-21524129413/100000000000), (-10762064701/50000000000)]
  bw_check w1 [(243810606909/250000000000), (243810606909/125000000000), (-1), (-2506919521/100000000000), (-2506919509/100000000000)]
  bw_check v1 [(6189393091/250000000000), (6189393091/3906250000), (-6), (-369862388291/100000000000), (-36986238823/10000000000)]
  bw_check w2 [(98990985509/100000000000), (98990985509/50000000000), (-1), (-1014139551/100000000000), (-507069769/50000000000)]
  bw_check v2 [(1009014491/100000000000), (1009014491/781250000), (-7), (-229809804163/50000000000), (-91923921651/20000000000)]
  bw_check w3 [(998605125087/1000000000000), (998605125087/500000000000), (-1), (-13958487/10000000000), (-139584857/100000000000)]
  bw_check v3 [(1394874913/1000000000000), (1394874913/976562500), (-10), (-82186881703/12500000000), (-657495053523/100000000000)]
  have hA : (3771252948881/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-36517/25600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (631482111567/800000000000)) (v := (98990985509/400000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(77000856917950087/20480000000000000), (77000856917950087/40960000000000000), 1, (33109193759/25000000000), (132436775047/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(77393638791344761/20480000000000000), (77393638791344761/40960000000000000), 1, (66472789541/50000000000), (66472789547/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(77076881994820999/20480000000000000), (77076881994820999/40960000000000000), 1, (26507091819/20000000000), (66267729553/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(77469663868215673/20480000000000000), (77469663868215673/40960000000000000), 1, (133043762553/100000000000), (26608752513/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_1_19 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-18103/12800) (-139/100), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(9873770409/50000000000),(243955585517/250000000000),(990149673961/1000000000000),(199727712439/200000000000)]
  bw_check w0 [(9873770409/50000000000), (9873770409/6250000000), (-3), (-81107060903/50000000000), (-6488564871/4000000000)]
  bw_check v0 [(40126229591/50000000000), (40126229591/25000000000), (-1), (-687477439/3125000000), (-21999278037/100000000000)]
  bw_check w1 [(243955585517/250000000000), (243955585517/125000000000), (-1), (-97898943/4000000000), (-2447473563/100000000000)]
  bw_check v1 [(6044414483/250000000000), (6044414483/3906250000), (-6), (-74446525969/20000000000), (-46529078723/12500000000)]
  bw_check w2 [(990149673961/1000000000000), (990149673961/500000000000), (-1), (-989916151/100000000000), (-494958069/50000000000)]
  bw_check v2 [(9850326039/1000000000000), (9850326039/7812500000), (-7), (-462025072423/100000000000), (-14438283511/3125000000)]
  bw_check w3 [(199727712439/200000000000), (199727712439/100000000000), (-1), (-27247309/20000000000), (-34059133/25000000000)]
  bw_check v3 [(272287561/200000000000), (272287561/195312500), (-10), (-659921392853/100000000000), (-41245087047/6250000000)]
  have hA : (3790445932541/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-7179/5120)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (790521496601/1000000000000)) (v := (990149673961/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(96742036503256561/25600000000000000), (96742036503256561/51200000000000000), 1, (132945566693/100000000000), (8309097919/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(97233740874142383/25600000000000000), (97233740874142383/51200000000000000), 1, (66726271401/50000000000), (133452542813/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(96837090871956817/25600000000000000), (96837090871956817/51200000000000000), 1, (133043773951/100000000000), (66521886981/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(97328795242842639/25600000000000000), (97328795242842639/51200000000000000), 1, (5342010147/4000000000), (66775126843/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_0 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-33/25) (-33359/25600), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(82901861/390625000),(488935156333/500000000000),(990995245591/1000000000000),(998756346001/1000000000000)]
  bw_check w0 [(82901861/390625000), (82901861/48828125), (-3), (-155009050999/100000000000), (-19376131371/12500000000)]
  bw_check v0 [(307723139/390625000), (307723139/195312500), (-1), (-23854754117/100000000000), (-11927377053/50000000000)]
  bw_check w1 [(488935156333/500000000000), (488935156333/250000000000), (-1), (-1118911121/50000000000), (-223782223/10000000000)]
  bw_check v1 [(11064843667/500000000000), (11064843667/7812500000), (-6), (-381083525387/100000000000), (-190541762663/50000000000)]
  bw_check w2 [(990995245591/1000000000000), (990995245591/500000000000), (-1), (-90455423/10000000000), (-904554217/100000000000)]
  bw_check v2 [(9004754409/1000000000000), (9004754409/7812500000), (-7), (-3768002059/800000000), (-58875032163/12500000000)]
  bw_check w3 [(998756346001/1000000000000), (998756346001/500000000000), (-1), (-62221401/50000000000), (-124442789/100000000000)]
  bw_check v3 [(1243653999/1000000000000), (1243653999/976562500), (-10), (-668970145961/100000000000), (-33448507293/5000000000)]
  have hA : (1931135853391/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-67151/51200)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1589925334209/2000000000000)) (v := (990995245591/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(394617914017610831/102400000000000000), (394617914017610831/204800000000000000), 1, (6745156389/5000000000), (8431445487/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(15839791574281433/4096000000000000), (15839791574281433/8192000000000000), 1, (135251434031/100000000000), (135251434043/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(15799938247676711/4096000000000000), (15799938247676711/8192000000000000), 1, (26999902877/20000000000), (134999514397/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(396375331531342769/102400000000000000), (396375331531342769/204800000000000000), 1, (6767374283/5000000000), (135347485671/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_1 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-33359/25600) (-16463/12800), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(8602814039/40000000000),(97823338907/100000000000),(99114493439/100000000000),(24969429471/25000000000)]
  bw_check w0 [(8602814039/40000000000), (8602814039/5000000000), (-3), (-153679009067/100000000000), (-38419752259/25000000000)]
  bw_check v0 [(31397185961/40000000000), (31397185961/20000000000), (-1), (-12108059217/50000000000), (-24216118423/100000000000)]
  bw_check w1 [(97823338907/100000000000), (97823338907/50000000000), (-1), (-2200699833/100000000000), (-2200699821/100000000000)]
  bw_check v1 [(2176661093/100000000000), (2176661093/1562500000), (-6), (-191368904613/50000000000), (-76547561833/20000000000)]
  bw_check w2 [(99114493439/100000000000), (99114493439/50000000000), (-1), (-35578019/4000000000), (-444725231/50000000000)]
  bw_check v2 [(885506561/100000000000), (885506561/781250000), (-7), (-472676559869/100000000000), (-236338279899/50000000000)]
  bw_check w3 [(24969429471/25000000000), (24969429471/12500000000), (-1), (-61178473/50000000000), (-122356933/100000000000)]
  bw_check v3 [(30570529/25000000000), (61141058/48828125), (-10), (-167664866599/25000000000), (-134131893259/20000000000)]
  have hA : (9689312211/2500000000) ≤ Lomax.avg (fun i ↦ p i*((-13257/10240)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (127329034131/160000000000)) (v := (99114493439/400000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(158397903975169233/40960000000000000), (158397903975169233/81920000000000000), 1, (67625713301/50000000000), (135251426613/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(158949238692956463/40960000000000000), (158949238692956463/81920000000000000), 1, (27119778339/20000000000), (135598891707/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(158550143837091537/40960000000000000), (158550143837091537/81920000000000000), 1, (135347492739/100000000000), (135347492751/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(159101478554878767/40960000000000000), (159101478554878767/81920000000000000), 1, (5427784991/4000000000), (135694624787/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_2 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-16463/12800) (-1603/1280), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(219384328821/1000000000000),(489383553477/500000000000),(991364855479/1000000000000),(499403888187/500000000000)]
  bw_check w0 [(219384328821/1000000000000), (219384328821/125000000000), (-3), (-1213544129/800000000), (-75846508047/50000000000)]
  bw_check v0 [(780615671179/1000000000000), (780615671179/500000000000), (-1), (-24767234867/100000000000), (-3095904357/12500000000)]
  bw_check w1 [(489383553477/500000000000), (489383553477/250000000000), (-1), (-2146155351/100000000000), (-1073077669/50000000000)]
  bw_check v1 [(10616446523/500000000000), (10616446523/7812500000), (-6), (-9630509353/2500000000), (-385220374059/100000000000)]
  bw_check w2 [(991364855479/1000000000000), (991364855479/500000000000), (-1), (-433632173/50000000000), (-867264333/100000000000)]
  bw_check v2 [(8635144521/1000000000000), (8635144521/7812500000), (-7), (-118797870779/25000000000), (-95038296609/20000000000)]
  bw_check w3 [(499403888187/500000000000), (499403888187/250000000000), (-1), (-59646747/50000000000), (-2982337/2500000000)]
  bw_check v3 [(596111813/500000000000), (596111813/488281250), (-10), (-84149189033/12500000000), (-673193512163/100000000000)]
  have hA : (3895931510633/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-32493/25600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (797081016907/1000000000000)) (v := (991364855479/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(99343125078821077/25600000000000000), (99343125078821077/51200000000000000), 1, (27119748321/20000000000), (135598741617/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(100033397239462539/25600000000000000), (100033397239462539/51200000000000000), 1, (34072793777/25000000000), (1703639689/1250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(99438296104947061/25600000000000000), (99438296104947061/51200000000000000), 1, (6784724803/5000000000), (16961812009/12500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(100128568265588523/25600000000000000), (100128568265588523/51200000000000000), 1, (136386269131/100000000000), (136386269143/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_3 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1603/1280) (-3791/3200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(228197778489/1000000000000),(30618637739/31250000000),(991788582311/1000000000000),(998866696343/1000000000000)]
  bw_check w0 [(228197778489/1000000000000), (228197778489/125000000000), (-3), (-73877128833/50000000000), (-29550851527/20000000000)]
  bw_check v0 [(771802221511/1000000000000), (771802221511/500000000000), (-1), (-12951347579/50000000000), (-25902695147/100000000000)]
  bw_check w1 [(30618637739/31250000000), (30618637739/15625000000), (-1), (-255130953/12500000000), (-510261903/25000000000)]
  bw_check v1 [(631362261/31250000000), (631362261/488281250), (-6), (-195094742571/50000000000), (-390189485081/100000000000)]
  bw_check w2 [(991788582311/1000000000000), (991788582311/500000000000), (-1), (-824531713/100000000000), (-8245317/1000000000)]
  bw_check v2 [(8211417689/1000000000000), (8211417689/7812500000), (-7), (-480222969239/100000000000), (-30013935573/6250000000)]
  bw_check w3 [(998866696343/1000000000000), (998866696343/500000000000), (-1), (-56697319/50000000000), (-1771791/1562500000)]
  bw_check v3 [(1133303657/1000000000000), (1133303657/976562500), (-10), (-339130916089/50000000000), (-678261832077/100000000000)]
  have hA : (984110613487/250000000000) ≤ Lomax.avg (fun i ↦ p i*((-15597/12800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3198649464791/4000000000000)) (v := (991788582311/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(200065626719981241/51200000000000000), (200065626719981241/102400000000000000), 1, (136290591421/100000000000), (136290591433/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(202835657156490247/51200000000000000), (202835657156490247/102400000000000000), 1, (137665654839/100000000000), (34416413713/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(200256050127784953/51200000000000000), (200256050127784953/102400000000000000), 1, (1091085813/800000000), (68192863319/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(203026080564293959/51200000000000000), (203026080564293959/102400000000000000), 1, (34439872859/25000000000), (137759491449/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_4 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-3791/3200) (-1679/1600), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(61640592831/250000000000),(12271381119/12500000000),(992575138981/1000000000000),(998975953477/1000000000000)]
  bw_check w0 [(61640592831/250000000000), (61640592831/31250000000), (-3), (-28002805799/20000000000), (-70007014481/50000000000)]
  bw_check v0 [(188359407169/250000000000), (188359407169/125000000000), (-1), (-28310903987/100000000000), (-3538862997/12500000000)]
  bw_check w1 [(12271381119/12500000000), (12271381119/6250000000), (-1), (-1845883133/100000000000), (-1845883121/100000000000)]
  bw_check v1 [(228618881/12500000000), (228618881/195312500), (-6), (-400142758153/100000000000), (-100035689523/25000000000)]
  bw_check w2 [(992575138981/1000000000000), (992575138981/500000000000), (-1), (-149051251/20000000000), (-372628121/50000000000)]
  bw_check v2 [(7424861019/1000000000000), (7424861019/3906250000), (-8), (-490292131277/100000000000), (-122573032799/25000000000)]
  bw_check w3 [(998975953477/1000000000000), (998975953477/500000000000), (-1), (-51228563/50000000000), (-102457113/100000000000)]
  bw_check v3 [(1024046523/1000000000000), (1024046523/976562500), (-10), (-688399332119/100000000000), (-344199666009/50000000000)]
  have hA : (2008931406809/500000000000) ≤ Lomax.avg (fun i ↦ p i*((-7149/6400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (1609911976651/2000000000000)) (v := (992575138981/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(50707730325084973/12800000000000000), (50707730325084973/25600000000000000), 1, (34415829997/25000000000), (137663320001/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(52101914096864739/12800000000000000), (52101914096864739/51200000000000000), 2, (70187825797/50000000000), (28075130323/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(50755373931756061/12800000000000000), (50755373931756061/25600000000000000), 1, (137757233161/100000000000), (137757233173/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(52149557703535827/12800000000000000), (52149557703535827/51200000000000000), 2, (8779190807/6250000000), (140467052933/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_5 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-1679/1600) (-623/800), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(143084621979/500000000000),(985019875057/1000000000000),(496965390089/500000000000),(999163909703/1000000000000)]
  bw_check w0 [(143084621979/500000000000), (143084621979/125000000000), (-2), (-62558594059/50000000000), (-125117188097/100000000000)]
  bw_check v0 [(356915378021/500000000000), (356915378021/250000000000), (-1), (-16855469057/50000000000), (-33710938103/100000000000)]
  bw_check w1 [(985019875057/1000000000000), (985019875057/500000000000), (-1), (-754673017/50000000000), (-1509346021/100000000000)]
  bw_check v1 [(14980124943/1000000000000), (14980124943/7812500000), (-7), (-52512887007/12500000000), (-26256443499/6250000000)]
  bw_check w2 [(496965390089/500000000000), (496965390089/250000000000), (-1), (-152192811/25000000000), (-608771231/100000000000)]
  bw_check v2 [(3034609911/500000000000), (3034609911/1953125000), (-8), (-102090504253/20000000000), (-15951641287/3125000000)]
  bw_check w3 [(999163909703/1000000000000), (999163909703/500000000000), (-1), (-41822003/50000000000), (-83643993/100000000000)]
  bw_check v3 [(836090297/1000000000000), (836090297/488281250), (-11), (-708677394039/100000000000), (-88584674241/12500000000)]
  have hA : (4182359873363/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-117/128)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (25502217257/31250000000)) (v := (496965390089/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(651211464388377/160000000000000), (651211464388377/640000000000000), 2, (140366060419/100000000000), (3509151511/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(3432736683098381/800000000000000), (3432736683098381/3200000000000000), 2, (145650136103/100000000000), (36412534031/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3259039114282419/800000000000000), (3259039114282419/3200000000000000), 2, (14045759529/10000000000), (140457595311/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(687143695087783/160000000000000), (687143695087783/640000000000000), 2, (29147392363/20000000000), (36434240459/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_6 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-623/800) (-19/80), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(75126634411/200000000000),(494983912427/500000000000),(995947558237/1000000000000),(499721357127/500000000000)]
  bw_check w0 [(75126634411/200000000000), (75126634411/50000000000), (-2), (-97914221813/100000000000), (-3059819431/3125000000)]
  bw_check v0 [(124873365589/200000000000), (124873365589/100000000000), (-1), (-47101721809/100000000000), (-23550860899/50000000000)]
  bw_check w1 [(494983912427/500000000000), (494983912427/250000000000), (-1), (-1008283657/100000000000), (-201656729/20000000000)]
  bw_check v1 [(5016087573/500000000000), (5016087573/3906250000), (-7), (-89881989/19531250), (-460195783609/100000000000)]
  bw_check w2 [(995947558237/1000000000000), (995947558237/500000000000), (-1), (-1268961/312500000), (-406067507/100000000000)]
  bw_check v2 [(4052441763/1000000000000), (4052441763/3906250000), (-8), (-275421783771/50000000000), (-550843567461/100000000000)]
  bw_check w3 [(499721357127/500000000000), (499721357127/250000000000), (-1), (-55744113/100000000000), (-557441/1000000000)]
  bw_check v3 [(278642873/500000000000), (278642873/244140625), (-11), (-149848648821/20000000000), (-374621621997/50000000000)]
  have hA : (4518460792617/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((-813/1600)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (16804956347/20000000000)) (v := (995947558237/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(6862722120599939/1600000000000000), (6862722120599939/6400000000000000), 2, (18201256803/12500000000), (29122010889/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(7590376730425039/1600000000000000), (7590376730425039/6400000000000000), 2, (155687759591/100000000000), (38921939903/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(6868697805949361/1600000000000000), (6868697805949361/6400000000000000), 2, (1456970911/1000000000), (145697091121/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(7596352415774461/1600000000000000), (7596352415774461/6400000000000000), 2, (77883227871/50000000000), (155766455763/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_7 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-19/80) (169/200), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(71919872321/125000000000),(995520480901/1000000000000),(499098276167/500000000000),(19995049493/20000000000)]
  bw_check w0 [(71919872321/125000000000), (71919872321/62500000000), (-1), (-6909514031/12500000000), (-55276112237/100000000000)]
  bw_check v0 [(53080127679/125000000000), (53080127679/31250000000), (-2), (-21412778063/25000000000), (-85651112231/100000000000)]
  bw_check w1 [(995520480901/1000000000000), (995520480901/500000000000), (-1), (-17958329/4000000000), (-112239553/25000000000)]
  bw_check v1 [(4479519099/1000000000000), (4479519099/3906250000), (-8), (-270411979131/50000000000), (-540823958181/100000000000)]
  bw_check w2 [(499098276167/500000000000), (499098276167/250000000000), (-1), (-45126897/25000000000), (-7220303/4000000000)]
  bw_check v2 [(901723833/500000000000), (901723833/488281250), (-10), (-631805507647/100000000000), (-315902753773/50000000000)]
  bw_check w3 [(19995049493/20000000000), (19995049493/10000000000), (-1), (-6188901/25000000000), (-2475559/10000000000)]
  bw_check v3 [(4950507/20000000000), (9901014/9765625), (-12), (-25949992367/3125000000), (-830399755623/100000000000)]
  have hA : (1305425208507/250000000000) ≤ Lomax.avg (fun i ↦ p i*((243/800)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3568828486453/4000000000000)) (v := (499098276167/2000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(15158150754941447/3200000000000000), (15158150754941447/12800000000000000), 2, (77769379049/50000000000), (155538758119/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(3649751244841949/640000000000000), (3649751244841949/2560000000000000), 2, (10880913223/6250000000), (174094611589/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3034025822713891/640000000000000), (3034025822713891/2560000000000000), 2, (155617749451/100000000000), (4863054671/3125000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(18260734582837753/3200000000000000), (18260734582837753/12800000000000000), 2, (3483204587/2000000000), (174160229371/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_8 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (169/200) (301/100), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(436486224699/500000000000),(499556819727/500000000000),(24991098009/25000000000),(199990237741/200000000000)]
  bw_check w0 [(436486224699/500000000000), (436486224699/250000000000), (-1), (-6792564111/50000000000), (-13585128211/100000000000)]
  bw_check v0 [(63513775301/500000000000), (63513775301/62500000000), (-3), (-20633512823/10000000000), (-206335128199/100000000000)]
  bw_check w1 [(499556819727/500000000000), (499556819727/250000000000), (-1), (-22168841/25000000000), (-88675351/100000000000)]
  bw_check v1 [(443180273/500000000000), (443180273/244140625), (-11), (-702838675379/100000000000), (-175709668817/25000000000)]
  bw_check w2 [(24991098009/25000000000), (24991098009/12500000000), (-1), (-3561431/10000000000), (-4451787/12500000000)]
  bw_check v2 [(8901991/25000000000), (71215928/48828125), (-12), (-31761424579/4000000000), (-397017807177/50000000000)]
  bw_check w3 [(199990237741/200000000000), (199990237741/100000000000), (-1), (-4881253/100000000000), (-122031/2500000000)]
  bw_check v3 [(9762259/200000000000), (78098072/48828125), (-15), (-992754881757/100000000000), (-496377440803/50000000000)]
  have hA : (6739910747741/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((771/400)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (3871681197917/4000000000000)) (v := (24991098009/100000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(9104420305926459/1600000000000000), (9104420305926459/6400000000000000), 2, (43468910353/25000000000), (173875641433/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(12457296223322581/1600000000000000), (12457296223322581/6400000000000000), 2, (25653785799/12500000000), (102615143207/50000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(9110418169448619/1600000000000000), (9110418169448619/6400000000000000), 2, (173941498309/100000000000), (17394149833/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(12463294086844741/1600000000000000), (12463294086844741/6400000000000000), 2, (205278422199/100000000000), (205278422221/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_9 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (301/100) (367/50), profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(198875119187/200000000000),(249991379167/250000000000),(199997230799/200000000000),(499999051277/500000000000)]
  bw_check w0 [(198875119187/200000000000), (198875119187/100000000000), (-1), (-564028063/100000000000), (-11280561/2000000000)]
  bw_check v0 [(1124880813/200000000000), (1124880813/781250000), (-8), (-518064028083/100000000000), (-259032014001/50000000000)]
  bw_check w1 [(249991379167/250000000000), (249991379167/125000000000), (-1), (-3448397/100000000000), (-53881/1562500000)]
  bw_check v1 [(8620833/250000000000), (275866656/244140625), (-15), (-1027503448171/100000000000), (-51375172401/5000000000)]
  bw_check w2 [(199997230799/200000000000), (199997230799/100000000000), (-1), (-276923/20000000000), (-1384601/100000000000)]
  bw_check v2 [(2769201/200000000000), (88614432/48828125), (-17), (-139843922691/12500000000), (-1118751381357/100000000000)]
  bw_check w3 [(499999051277/500000000000), (499999051277/250000000000), (-1), (-189749/100000000000), (-23717/12500000000)]
  bw_check v3 [(948723/500000000000), (485746176/244140625), (-20), (-1317500178739/100000000000), (-164687522317/12500000000)]
  have hA : (4977273813463/500000000000) ≤ Lomax.avg (fun i ↦ p i*((207/40)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (62411333893/62500000000)) (v := (199997230799/800000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(12465190474933983/1600000000000000), (12465190474933983/6400000000000000), 2, (205293636827/100000000000), (205293636849/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(19383362014305247/1600000000000000), (19383362014305247/12800000000000000), 3, (124720572027/50000000000), (49888228817/20000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(12471190391857953/1600000000000000), (12471190391857953/6400000000000000), 2, (102670879311/50000000000), (51335439661/25000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(19389361931229217/1600000000000000), (19389361931229217/12800000000000000), 3, (124736046609/50000000000), (249472093249/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]

set_option maxHeartbeats 1500000 in
-- Eight entropy logs and four corner logs.
private theorem cell1_2_10 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (367/50) 16, profile r t < profile r (-271/200) := by
  let p : Fin 4 → ℝ := ![(999991453669/1000000000000),(199999989579/200000000000),(999999979079/1000000000000),(999999997133/1000000000000)]
  bw_check w0 [(999991453669/1000000000000), (999991453669/500000000000), (-1), (-854641/100000000000), (-213657/25000000000)]
  bw_check v0 [(8546331/1000000000000), (273482592/244140625), (-17), (-1167000849061/100000000000), (-116700084889/10000000000)]
  bw_check w1 [(199999989579/200000000000), (199999989579/100000000000), (-1), (-1043/20000000000), (-2601/50000000000)]
  bw_check v1 [(10421/200000000000), (85368832/48828125), (-25), (-1677000492451/100000000000), (-8385002461/500000000)]
  bw_check w2 [(999999979079/1000000000000), (999999979079/500000000000), (-1), (-2097/100000000000), (-2083/100000000000)]
  bw_check v2 [(20921/1000000000000), (342769664/244140625), (-26), (-1768251239879/100000000000), (-884125619809/50000000000)]
  bw_check w3 [(999999997133/1000000000000), (999999997133/500000000000), (-1), (-291/100000000000), (-139/50000000000)]
  bw_check v3 [(2867/1000000000000), (375783424/244140625), (-29), (-1966999965121/100000000000), (-196699996483/10000000000)]
  have hA : (16448127155477/1000000000000) ≤ Lomax.avg (fun i ↦ p i*((1167/100)+logData (481/80) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p,Lomax.avg,logData,Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := affine_support (s := (249999461111/250000000000)) (v := (999999979079/4000000000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) (by norm_num [p]) hA
  apply rectangle_loses (by norm_num) (by norm_num) hG trial11
  · bw_check l0 [(19386018382517931/1600000000000000), (19386018382517931/12800000000000000), 3, (487216499/195312500), (249454847519/100000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l0.1]
  · bw_check l1 [(6648397703026799/320000000000000), (6648397703026799/5120000000000000), 4, (303381016167/100000000000), (18961313513/6250000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l1.1]
  · bw_check l2 [(3878403676478481/320000000000000), (3878403676478481/2560000000000000), 3, (249485792839/100000000000), (24948579287/10000000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l2.1]
  · bw_check l3 [(33247988515008469/1600000000000000), (33247988515008469/25600000000000000), 4, (303399063999/100000000000), (7584976601/2500000000)]
    dsimp only
    constructor
    · norm_num
    · norm_num
      linarith only [l3.1]


private def Loses (r t : ℝ) : Prop :=
  profile r t < profile r (-453/100) ∨ profile r t < profile r (-271/200)

private theorem stitch {a b c : ℝ} {P : ℝ → Prop}
    (h₁ : ∀ t ∈ Icc a b, P t) (h₂ : ∀ t ∈ Icc b c, P t) :
    ∀ t ∈ Icc a c, P t := by
  intro t ht
  by_cases hs : t ≤ b
  · exact h₁ t ⟨ht.1,hs⟩
  · exact h₂ t ⟨le_of_not_ge hs,ht.2⟩

private theorem group00 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-16) (-114/25), Loses r t := by
  intro r hr
  refine stitch (b := (-3057/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_0 r hr t ht)) ?_
  refine stitch (b := (-1457/100)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_1 r hr t ht)) ?_
  refine stitch (b := (-2771/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_2 r hr t ht)) ?_
  refine stitch (b := (-657/50)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_3 r hr t ht)) ?_
  refine stitch (b := (-497/40)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_4 r hr t ht)) ?_
  refine stitch (b := (-1171/100)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_5 r hr t ht)) ?_
  refine stitch (b := (-2199/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_6 r hr t ht)) ?_
  refine stitch (b := (-257/25)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_7 r hr t ht)) ?_
  refine stitch (b := (-1913/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_8 r hr t ht)) ?_
  refine stitch (b := (-177/20)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_9 r hr t ht)) ?_
  refine stitch (b := (-1627/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_10 r hr t ht)) ?_
  refine stitch (b := (-371/50)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_11 r hr t ht)) ?_
  refine stitch (b := (-1341/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_12 r hr t ht)) ?_
  refine stitch (b := (-599/100)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_13 r hr t ht)) ?_
  refine stitch (b := (-2253/400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_14 r hr t ht)) ?_
  refine stitch (b := (-211/40)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_15 r hr t ht)) ?_
  refine stitch (b := (-4077/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_16 r hr t ht)) ?_
  refine stitch (b := (-1967/400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_17 r hr t ht)) ?_
  refine stitch (b := (-309/64)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_18 r hr t ht)) ?_
  refine stitch (b := (-3791/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_19 r hr t ht)) ?_
  refine stitch (b := (-15021/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_20 r hr t ht)) ?_
  refine stitch (b := (-7439/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_21 r hr t ht)) ?_
  refine stitch (b := (-29613/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_22 r hr t ht)) ?_
  refine stitch (b := (-2947/640)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_23 r hr t ht)) ?_
  refine stitch (b := (-29327/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_24 r hr t ht)) ?_
  refine stitch (b := (-58511/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_0_25 r hr t ht)) ?_
  exact fun t ht ↦ Or.inl (cell0_0_26 r hr t ht)

private theorem group01 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-9/2) (-139/100), Loses r t := by
  intro r hr
  refine stitch (b := (-230089/51200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_0 r hr t ht)) ?_
  refine stitch (b := (-114889/25600)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_1 r hr t ht)) ?_
  refine stitch (b := (-57289/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_2 r hr t ht)) ?_
  refine stitch (b := (-28489/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_3 r hr t ht)) ?_
  refine stitch (b := (-56667/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_4 r hr t ht)) ?_
  refine stitch (b := (-14089/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_5 r hr t ht)) ?_
  refine stitch (b := (-27867/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_6 r hr t ht)) ?_
  refine stitch (b := (-6889/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_7 r hr t ht)) ?_
  refine stitch (b := (-13467/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_8 r hr t ht)) ?_
  refine stitch (b := (-3289/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_9 r hr t ht)) ?_
  refine stitch (b := (-6267/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_10 r hr t ht)) ?_
  refine stitch (b := (-1489/400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_11 r hr t ht)) ?_
  refine stitch (b := (-2667/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_12 r hr t ht)) ?_
  refine stitch (b := (-589/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_13 r hr t ht)) ?_
  refine stitch (b := (-409/160)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_14 r hr t ht)) ?_
  refine stitch (b := (-867/400)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_15 r hr t ht)) ?_
  refine stitch (b := (-1423/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_16 r hr t ht)) ?_
  refine stitch (b := (-507/320)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_17 r hr t ht)) ?_
  refine stitch (b := (-4759/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_1_18 r hr t ht)) ?_
  exact fun t ht ↦ Or.inl (cell0_1_19 r hr t ht)

private theorem group02 : ∀ r ∈ Icc (599/100) (1201/200),
    ∀ t ∈ Icc (-33/25) 16, Loses r t := by
  intro r hr
  refine stitch (b := (-1603/1280)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_0 r hr t ht)) ?_
  refine stitch (b := (-3791/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_1 r hr t ht)) ?_
  refine stitch (b := (-1679/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_2 r hr t ht)) ?_
  refine stitch (b := (-623/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_3 r hr t ht)) ?_
  refine stitch (b := (-19/80)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_4 r hr t ht)) ?_
  refine stitch (b := (169/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_5 r hr t ht)) ?_
  refine stitch (b := (301/100)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_6 r hr t ht)) ?_
  refine stitch (b := (367/50)) (P := Loses r) (fun t ht ↦ Or.inl (cell0_2_7 r hr t ht)) ?_
  exact fun t ht ↦ Or.inl (cell0_2_8 r hr t ht)

private theorem group10 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-16) (-114/25), Loses r t := by
  intro r hr
  refine stitch (b := (-3057/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_0 r hr t ht)) ?_
  refine stitch (b := (-1457/100)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_1 r hr t ht)) ?_
  refine stitch (b := (-2771/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_2 r hr t ht)) ?_
  refine stitch (b := (-657/50)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_3 r hr t ht)) ?_
  refine stitch (b := (-497/40)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_4 r hr t ht)) ?_
  refine stitch (b := (-1171/100)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_5 r hr t ht)) ?_
  refine stitch (b := (-2199/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_6 r hr t ht)) ?_
  refine stitch (b := (-257/25)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_7 r hr t ht)) ?_
  refine stitch (b := (-1913/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_8 r hr t ht)) ?_
  refine stitch (b := (-177/20)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_9 r hr t ht)) ?_
  refine stitch (b := (-1627/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_10 r hr t ht)) ?_
  refine stitch (b := (-371/50)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_11 r hr t ht)) ?_
  refine stitch (b := (-1341/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_12 r hr t ht)) ?_
  refine stitch (b := (-599/100)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_13 r hr t ht)) ?_
  refine stitch (b := (-2253/400)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_14 r hr t ht)) ?_
  refine stitch (b := (-211/40)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_15 r hr t ht)) ?_
  refine stitch (b := (-4077/800)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_16 r hr t ht)) ?_
  refine stitch (b := (-1967/400)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_17 r hr t ht)) ?_
  refine stitch (b := (-309/64)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_0_18 r hr t ht)) ?_
  refine stitch (b := (-3791/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_19 r hr t ht)) ?_
  refine stitch (b := (-15021/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_20 r hr t ht)) ?_
  refine stitch (b := (-7439/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_21 r hr t ht)) ?_
  refine stitch (b := (-29613/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_22 r hr t ht)) ?_
  refine stitch (b := (-2947/640)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_23 r hr t ht)) ?_
  refine stitch (b := (-58797/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_24 r hr t ht)) ?_
  refine stitch (b := (-29327/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_25 r hr t ht)) ?_
  refine stitch (b := (-58511/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_26 r hr t ht)) ?_
  refine stitch (b := (-116879/25600)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_27 r hr t ht)) ?_
  refine stitch (b := (-46723/10240)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_0_28 r hr t ht)) ?_
  exact fun t ht ↦ Or.inl (cell1_0_29 r hr t ht)

private theorem group11 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-9/2) (-139/100), Loses r t := by
  intro r hr
  refine stitch (b := (-114889/25600)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_0 r hr t ht)) ?_
  refine stitch (b := (-57289/12800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_1 r hr t ht)) ?_
  refine stitch (b := (-28489/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_2 r hr t ht)) ?_
  refine stitch (b := (-14089/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_3 r hr t ht)) ?_
  refine stitch (b := (-27867/6400)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_4 r hr t ht)) ?_
  refine stitch (b := (-6889/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_5 r hr t ht)) ?_
  refine stitch (b := (-13467/3200)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_6 r hr t ht)) ?_
  refine stitch (b := (-3289/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_7 r hr t ht)) ?_
  refine stitch (b := (-6267/1600)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_8 r hr t ht)) ?_
  refine stitch (b := (-1489/400)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_9 r hr t ht)) ?_
  refine stitch (b := (-2667/800)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_10 r hr t ht)) ?_
  refine stitch (b := (-589/200)) (P := Loses r) (fun t ht ↦ Or.inl (cell1_1_11 r hr t ht)) ?_
  refine stitch (b := (-409/160)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_12 r hr t ht)) ?_
  refine stitch (b := (-867/400)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_13 r hr t ht)) ?_
  refine stitch (b := (-1423/800)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_14 r hr t ht)) ?_
  refine stitch (b := (-507/320)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_15 r hr t ht)) ?_
  refine stitch (b := (-4759/3200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_16 r hr t ht)) ?_
  refine stitch (b := (-9207/6400)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_17 r hr t ht)) ?_
  refine stitch (b := (-18103/12800)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_1_18 r hr t ht)) ?_
  exact fun t ht ↦ Or.inr (cell1_1_19 r hr t ht)

private theorem group12 : ∀ r ∈ Icc (1201/200) (301/50),
    ∀ t ∈ Icc (-33/25) 16, Loses r t := by
  intro r hr
  refine stitch (b := (-33359/25600)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_0 r hr t ht)) ?_
  refine stitch (b := (-16463/12800)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_1 r hr t ht)) ?_
  refine stitch (b := (-1603/1280)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_2 r hr t ht)) ?_
  refine stitch (b := (-3791/3200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_3 r hr t ht)) ?_
  refine stitch (b := (-1679/1600)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_4 r hr t ht)) ?_
  refine stitch (b := (-623/800)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_5 r hr t ht)) ?_
  refine stitch (b := (-19/80)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_6 r hr t ht)) ?_
  refine stitch (b := (169/200)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_7 r hr t ht)) ?_
  refine stitch (b := (301/100)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_8 r hr t ht)) ?_
  refine stitch (b := (367/50)) (P := Loses r) (fun t ht ↦ Or.inr (cell1_2_9 r hr t ht)) ?_
  exact fun t ht ↦ Or.inr (cell1_2_10 r hr t ht)


/-- Every point in the compact complement of the two reported bands
strictly loses to one of the two fixed feasible trial rates. -/
theorem compact_loses {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100))
    (ht : t ∈ Icc (-16 : ℝ) 16) (hout : t ∉ leftBand ∪ rightBand) :
    ∃ w ∈ leftBand ∪ rightBand, profile r t < profile r w := by
  have hl : t ∉ Icc (-114/25 : ℝ) (-9/2) := by
    intro h
    apply hout
    exact Or.inl ((show leftBand = Icc (-114/25 : ℝ) (-9/2) by norm_num [leftBand]).symm ▸ h)
  have hu : t ∉ Icc (-139/100 : ℝ) (-33/25) := by
    intro h
    apply hout
    exact Or.inr ((show rightBand = Icc (-139/100 : ℝ) (-33/25) by norm_num [rightBand]).symm ▸ h)
  have hrhi : r ≤ 301/50 := by norm_num at hr ⊢; exact hr.2
  have H : Loses r t := by
    by_cases hm : r ≤ 1201/200
    · have hslab : r ∈ Icc (599/100 : ℝ) (1201/200) := ⟨hr.1,hm⟩
      by_cases h₀ : t ≤ -114/25
      · exact group00 r hslab t ⟨ht.1,h₀⟩
      have h₁ : -9/2 ≤ t := by
        by_contra! hn
        exact hl ⟨le_of_not_ge h₀,hn.le⟩
      by_cases h₂ : t ≤ -139/100
      · exact group01 r hslab t ⟨h₁,h₂⟩
      have h₃ : -33/25 ≤ t := by
        by_contra! hn
        exact hu ⟨le_of_not_ge h₂,hn.le⟩
      exact group02 r hslab t ⟨h₃,ht.2⟩
    · have hslab : r ∈ Icc (1201/200 : ℝ) (301/50) := ⟨le_of_not_ge hm,hrhi⟩
      by_cases h₀ : t ≤ -114/25
      · exact group10 r hslab t ⟨ht.1,h₀⟩
      have h₁ : -9/2 ≤ t := by
        by_contra! hn
        exact hl ⟨le_of_not_ge h₀,hn.le⟩
      by_cases h₂ : t ≤ -139/100
      · exact group11 r hslab t ⟨h₁,h₂⟩
      have h₃ : -33/25 ≤ t := by
        by_contra! hn
        exact hu ⟨le_of_not_ge h₂,hn.le⟩
      exact group12 r hslab t ⟨h₃,ht.2⟩
  rcases H with H | H
  · exact ⟨-453/100,Or.inl (by norm_num [leftBand]),H⟩
  · exact ⟨-271/200,Or.inr (by norm_num [rightBand]),H⟩


end UnivariateML.BW1HeldCover

end
