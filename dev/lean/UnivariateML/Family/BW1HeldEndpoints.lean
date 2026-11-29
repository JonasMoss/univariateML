module

public import UnivariateML.Family.BW1HeldPower
public import UnivariateML.Generic.BW1Bounds

import Mathlib.Tactic

set_option linter.style.header false
set_option linter.style.whitespace false
set_option linter.style.longLine false

@[expose] public section

open Real Set
open UnivariateML.BW1HeldPower

namespace UnivariateML.BW1HeldEndpoints

private theorem avg_mono {f g : Fin 4 → ℝ} (h : ∀ i, f i ≤ g i) :
    Lomax.avg f ≤ Lomax.avg g :=
  div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ h i) (by norm_num)

private theorem G_pos (r t : ℝ) : 0 < G r t := by
  unfold G Lomax.avg
  exact div_pos (Finset.sum_pos (fun _ _ ↦ log_pos (lt_add_of_pos_right 1 (exp_pos _)))
    Finset.univ_nonempty) (by norm_num)

private theorem linear_lower {r t₀ a s : ℝ} (p : Fin 4 → ℝ)
    (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1) (hs : Lomax.avg p = s)
    (ha : a ≤ Lomax.avg (fun i ↦ p i*(t₀+logData r i)+binEntropy (p i))) :
    ∀ t : ℝ, a+s*(t-t₀) ≤ G r t := by
  intro t
  have h := avg_mono (fun i ↦ BW1Bounds.softplus_entropy (hp i) (t+logData r i))
  have he (i : Fin 4) : p i*(t+logData r i)+binEntropy (p i) =
      p i*(t₀+logData r i)+binEntropy (p i)+(t-t₀)*p i := by ring
  simp_rw [he] at h
  have hf : Lomax.avg
      (fun i ↦ p i*(t₀+logData r i)+binEntropy (p i)+(t-t₀)*p i) =
        Lomax.avg (fun i ↦ p i*(t₀+logData r i)+binEntropy (p i))+(t-t₀)*s := by
    rw [← hs]
    simp only [Lomax.avg, Finset.sum_add_distrib, ← Finset.mul_sum]
    ring
  rw [hf] at h
  change Lomax.avg (fun i ↦ p i*(t₀+logData r i)+binEntropy (p i))+
    (t-t₀)*s ≤ G r t at h
  linarith only [h,ha]

private theorem affine_chord {r l u t₀ a s U : ℝ} (hlu : l < u)
    (hG : ∀ t, a+s*(t-t₀) ≤ G r t)
    (hA₀ : 0 < a+s*(l-t₀)) (hA₁ : 0 < a+s*(u-t₀))
    (h₀ : l-log (a+s*(l-t₀))-(a+s*(l-t₀)) ≤ U)
    (h₁ : u-log (a+s*(u-t₀))-(a+s*(u-t₀)) ≤ U)
    {t : ℝ} (ht : t ∈ Icc l u) : t-log (G r t)-G r t ≤ U := by
  let A (v : ℝ) := a+s*(v-t₀)
  let q := (t-l)/(u-l)
  have hq₀ : 0 ≤ q := div_nonneg (sub_nonneg.mpr ht.1) (sub_pos.mpr hlu).le
  have hq₁ : q ≤ 1 := (div_le_one (sub_pos.mpr hlu)).mpr (by linarith [ht.2])
  have hmix : (1-q)*l+q*u = t := by
    dsimp [q]
    field_simp [(sub_pos.mpr hlu).ne']
    ring
  have hmixA : (1-q)*A l+q*A u = A t := by
    dsimp [A]
    linear_combination s*hmix
  have hpos : 0 < A t := by
    rw [← hmixA]
    by_cases hq : q = 0
    · simpa [hq] using hA₀
    · exact add_pos_of_nonneg_of_pos (mul_nonneg (sub_nonneg.mpr hq₁) hA₀.le)
        (mul_pos (lt_of_le_of_ne hq₀ (Ne.symm hq)) hA₁)
  have hlog := strictConcaveOn_log_Ioi.concaveOn.2
    (show A l ∈ Ioi 0 from hA₀) (show A u ∈ Ioi 0 from hA₁)
    (sub_nonneg.mpr hq₁) hq₀ (by ring : 1-q+q=1)
  simp only [smul_eq_mul, hmixA] at hlog
  have hga : A t ≤ G r t := hG t
  have hgl := log_le_log hpos hga
  have hle : t-log (G r t)-G r t ≤ t-log (A t)-A t := by linarith only [hga,hgl]
  apply hle.trans
  change l-log (A l)-A l ≤ U at h₀
  change u-log (A u)-A u ≤ U at h₁
  have H₀ := mul_le_mul_of_nonneg_left h₀ (sub_nonneg.mpr hq₁)
  have H₁ := mul_le_mul_of_nonneg_left h₁ hq₀
  linarith only [hmix,hmixA,hlog,H₀,H₁]

private theorem compare_bands {r U l u v g : ℝ} {B : Set ℝ}
    (hlu : l ≤ u) (hB : IsCompact B) (hv : v ∈ B)
    (hU : ∀ t ∈ Icc l u, t-log (G r t)-G r t ≤ U)
    (hg : G r v ≤ g) (hwin : U < v-log g-g) :
    bandHeight (Icc l u) r < bandHeight B r := by
  let C := log (Lomax.avg (poweredData r))
  have hL : bandHeight (Icc l u) r ≤ U+C := by
    unfold bandHeight
    apply csSup_le ((nonempty_Icc.mpr hlu).image _)
    rintro _ ⟨t,ht,rfl⟩
    have H := hU t ht
    unfold profile
    linarith only [H]
  have hlog := log_le_log (G_pos r v) hg
  have hw : U+C < profile r v := by unfold profile; linarith only [hwin,hg,hlog]
  have hcont : Continuous (profile r) :=
    continuous_iff_continuousAt.mpr (fun t ↦ (profile_score r t).continuousAt)
  exact hL.trans_lt (hw.trans_le (le_csSup (hB.bddAbove_image hcont.continuousOn)
    (mem_image_of_mem _ hv)))

local notation "logSum" => BW1Bounds.logSum
local notation "logError" => BW1Bounds.logError

local macro "bw_num" : tactic =>
  `(tactic| norm_num [mem_Icc, BW1Bounds.logSum, BW1Bounds.logError])
local macro "exp_num" : tactic => `(tactic| norm_num [Finset.sum_range_succ])

private theorem log_cell (x y : ℝ) (e : ℤ) (l h : ℝ)
    (hy : y ∈ Icc (1 : ℝ) 2) (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) - |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) + |(e : ℝ)| / 20000000000 +
      logSum y + logError y ≤ h) : log x ∈ Icc l h :=
  BW1Bounds.log_enclosure hy he hl hh
set_option maxHeartbeats 2000000 in
-- Exact log and exp enclosures for a single deformation endpoint.
/-- At the left endpoint, a feasible rate in the lower band beats the
whole opposite band. The upper bound uses one affine softplus
support and a chord of the logarithm. -/
theorem left_order : bandHeight rightBand (599/100) < bandHeight leftBand (599/100) := by
  let p : Fin 4 → ℝ := ![(102527/500000),(97691/100000),(990387/1000000),(998701/1000000)]
  have w0 := log_cell (102527/500000) (102527/62500) (-3) (-79224097/50000000) (-158448189/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v0 := log_cell (397473/500000) (397473/250000) (-1) (-1434257/6250000) (-22948107/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w1 := log_cell (97691/100000) (97691/50000) (-1) (-2336077/100000000) (-292009/12500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v1 := log_cell (2309/100000) (4618/3125) (-6) (-23552223/6250000) (-376835563/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w2 := log_cell (990387/1000000) (990387/500000) (-1) (-965953/100000000) (-241487/25000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v2 := log_cell (9613/1000000) (19226/15625) (-7) (-92892779/20000000) (-46446389/10000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w3 := log_cell (998701/1000000) (998701/500000) (-1) (-129987/100000000) (-64991/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v3 := log_cell (1299/1000000) (20784/15625) (-10) (-664616057/100000000) (-166154013/25000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hA : (3822199/1000000) ≤ Lomax.avg (fun i ↦ p i*((-271/200)+logData (599/100) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p, Lomax.avg, logData, Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := linear_lower (r := (599/100)) (s := (792763/1000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) hA
  have loLog := log_cell (758890459/200000000) (758890459/400000000) (1) (26670801/20000000) (13335401/10000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hiLog := log_cell (769989141/200000000) (769989141/400000000) (1) (67402951/50000000) (134805907/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have ew0 : exp (-453/100) ≤ (10783/1000000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw0 := log_cell (1010783/1000000) (1010783/1000000) (0) (42901/4000000) (107253/10000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw0 := log_le_log (show 0 < 1+exp (-453/100) by positivity) (add_le_add_right ew0 1)
  rw [show (1 : ℝ)+(10783/1000000) = (1010783/1000000) by norm_num] at dw0
  have sw0 := dw0.trans lw0.2
  have ew1 : exp (57/100) ≤ (176827/100000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw1 := log_cell (276827/100000) (276827/200000) (1) (20364451/20000000) (5091113/5000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw1 := log_le_log (show 0 < 1+exp (57/100) by positivity) (add_le_add_right ew1 1)
  rw [show (1 : ℝ)+(176827/100000) = (276827/100000) by norm_num] at dw1
  have sw1 := dw1.trans lw1.2
  have ew2 : exp (73/50) ≤ (2152981/500000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw2 := log_cell (2652981/500000) (2652981/2000000) (2) (166883107/100000000) (20860389/12500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw2 := log_le_log (show 0 < 1+exp (73/50) by positivity) (add_le_add_right ew2 1)
  rw [show (1 : ℝ)+(2152981/500000) = (2652981/500000) by norm_num] at dw2
  have sw2 := dw2.trans lw2.2
  have ew3 : exp (347/100) ≤ (6427349/200000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw3 := log_cell (6627349/200000) (6627349/6400000) (5) (87516069/25000000) (350064281/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw3 := log_le_log (show 0 < 1+exp (347/100) by positivity) (add_le_add_right ew3 1)
  rw [show (1 : ℝ)+(6427349/200000) = (6627349/200000) by norm_num] at dw3
  have sw3 := dw3.trans lw3.2
  have winLog := log_cell (1549607/1000000) (1549607/1000000) (0) (43800133/100000000) (21900069/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  rw [show rightBand = Icc (-139/100 : ℝ) (-33/25) by norm_num [rightBand]]
  apply compare_bands (l := (-139/100)) (u := (-33/25)) (r := (599/100))
    (U := (-16294501/2500000)) (v := (-453/100)) (g := (1549607/1000000))
    (by norm_num) isCompact_Icc (B := leftBand) (by norm_num [leftBand])
  · intro t ht
    apply affine_chord (l := (-139/100)) (u := (-33/25)) (U := (-16294501/2500000))
      (by norm_num) hG (by norm_num) (by norm_num) _ _ ht
    · norm_num
      linarith only [loLog.1]
    · norm_num
      linarith only [hiLog.1]
  · norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at sw0 sw1 sw2 sw3 ⊢
    linarith only [sw0,sw1,sw2,sw3]
  · linarith only [winLog.2]

set_option maxHeartbeats 2000000 in
-- Exact log and exp enclosures for a single deformation endpoint.
/-- At the right endpoint, a feasible rate in the upper band beats the
whole opposite band. The upper bound uses one affine softplus
support and a chord of the logarithm. -/
theorem right_order : bandHeight leftBand (301/50) < bandHeight rightBand (301/50) := by
  let p : Fin 4 → ℝ := ![(5333/500000),(638763/1000000),(408039/500000),(484911/500000)]
  have w0 := log_cell (5333/500000) (21332/15625) (-7) (-454069419/100000000) (-227034707/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v0 := log_cell (494667/500000) (494667/250000) (-1) (-1072331/100000000) (-536163/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w1 := log_cell (638763/1000000) (638763/500000) (-1) (-44822181/100000000) (-1400693/3125000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v1 := log_cell (361237/1000000) (361237/250000) (-2) (-20364421/20000000) (-1018221/1000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w2 := log_cell (408039/500000) (408039/250000) (-1) (-20324537/100000000) (-5081133/25000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v2 := log_cell (91961/500000) (91961/62500) (-3) (-33864871/20000000) (-3386487/2000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have w3 := log_cell (484911/500000) (484911/250000) (-1) (-122571/4000000) (-306427/10000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have v3 := log_cell (15089/500000) (30178/15625) (-6) (-87516053/25000000) (-350064207/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hA : (1555707/1000000) ≤ Lomax.avg (fun i ↦ p i*((-453/100)+logData (301/50) i)+binEntropy (p i)) := by
    simp only [binEntropy_eq_negMulLog_add_negMulLog_one_sub, negMulLog]
    norm_num [p, Lomax.avg, logData, Fin.sum_univ_succ]
    linarith only [w0.2,v0.2,w1.2,v1.2,w2.2,v2.2,w3.2,v3.2]
  have hG := linear_lower (r := (301/50)) (s := (2435329/4000000)) p
    (by intro i; fin_cases i <;> norm_num [p, mem_Icc])
    (by norm_num [p,Lomax.avg,Fin.sum_univ_succ]) hA
  have loLog := log_cell (614976813/400000000) (614976813/400000000) (0) (43011999/100000000) (10753001/25000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have hiLog := log_cell (629588787/400000000) (629588787/400000000) (0) (5670029/12500000) (45360237/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have ew0 : exp (-271/200) ≤ (5159/20000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw0 := log_cell (25159/20000) (25159/20000) (0) (22948339/100000000) (2868543/12500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw0 := log_le_log (show 0 < 1+exp (-271/200) by positivity) (add_le_add_right ew0 1)
  rw [show (1 : ℝ)+(5159/20000) = (25159/20000) by norm_num] at dw0
  have sw0 := dw0.trans lw0.2
  have ew1 : exp (749/200) ≤ (4230901/100000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw1 := log_cell (4330901/100000) (4330901/3200000) (5) (376836067/100000000) (47104509/12500000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw1 := log_le_log (show 0 < 1+exp (749/200) by positivity) (add_le_add_right ew1 1)
  rw [show (1 : ℝ)+(4230901/100000) = (4330901/100000) by norm_num] at dw1
  have sw1 := dw1.trans lw1.2
  have ew2 : exp (933/200) ≤ (26541397/250000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw2 := log_cell (26791397/250000) (26791397/16000000) (6) (116859379/25000000) (467437521/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw2 := log_le_log (show 0 < 1+exp (933/200) by positivity) (add_le_add_right ew2 1)
  rw [show (1 : ℝ)+(26541397/250000) = (26791397/250000) by norm_num] at dw2
  have sw2 := dw2.trans lw2.2
  have ew3 : exp (1329/200) ≤ (15378601/20000) := BW1Bounds.exp_upper (by norm_num) (by exp_num)
  have lw3 := log_cell (15398601/20000) (15398601/10240000) (9) (166157491/25000000) (664629969/100000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  have dw3 := log_le_log (show 0 < 1+exp (1329/200) by positivity) (add_le_add_right ew3 1)
  rw [show (1 : ℝ)+(15378601/20000) = (15398601/20000) by norm_num] at dw3
  have sw3 := dw3.trans lw3.2
  have winLog := log_cell (59838/15625) (29919/15625) (1) (134276869/100000000) (67138437/50000000)
    (by bw_num) (by bw_num) (by bw_num) (by bw_num)
  rw [show leftBand = Icc (-114/25 : ℝ) (-9/2) by norm_num [leftBand]]
  apply compare_bands (l := (-114/25)) (u := (-9/2)) (r := (301/50))
    (U := (-32637407/5000000)) (v := (-271/200)) (g := (59838/15625))
    (by norm_num) isCompact_Icc (B := rightBand) (by norm_num [rightBand])
  · intro t ht
    apply affine_chord (l := (-114/25)) (u := (-9/2)) (U := (-32637407/5000000))
      (by norm_num) hG (by norm_num) (by norm_num) _ _ ht
    · norm_num
      linarith only [loLog.1]
    · norm_num
      linarith only [hiLog.1]
  · norm_num [G,Lomax.avg,logData,BurrHeld.softplus,Fin.sum_univ_succ] at sw0 sw1 sw2 sw3 ⊢
    linarith only [sw0,sw1,sw2,sw3]
  · linarith only [winLog.2]


end UnivariateML.BW1HeldEndpoints

end
