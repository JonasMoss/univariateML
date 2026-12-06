module
public import Asymptotics.Families.LeftLayerGlobal
public import Asymptotics.Families.LeftEWLayerGlobal
public import Asymptotics.Families.Disc2BurrParetoWidth

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftInvBurrPoisson
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.Burr
open LeftEWLayerProcess LeftLayerRace LeftEWLayerLaw
open Twopiece4GedPathLaw Twopiece4UniformSoftmin Twopiece4GedRaceConvergence
local notation "sp" => UnivariateML.BurrHeld.softplus

theorem upper_linear {β : ℝ} (hβ : 1<β) {w : ℕ→ℝ}
    (hw : Tendsto (fun i : ℕ ↦ offset w i/(i:ℝ)) atTop (𝓝 1)) :
    ∃ D≥0,∀ i,offset w i≤D+β*i := by
  obtain ⟨N,hN⟩ := eventually_atTop.1 (hw.eventually (Iio_mem_nhds hβ))
  let D := ∑ j∈Finset.range (max 1 N),offset w j
  refine ⟨D,Finset.sum_nonneg fun i _ ↦ offset_nonneg w i,fun i ↦ ?_⟩
  by_cases hi : max 1 N ≤ i
  · have hi0 : 0<(i:ℝ) := Nat.cast_pos.mpr (by omega)
    have h := (div_lt_iff₀ hi0).mp (hN i ((le_max_right _ _).trans hi))
    linarith [show 0≤D from Finset.sum_nonneg fun j _ ↦ offset_nonneg w j]
  · have hh : offset w i≤D := Finset.single_le_sum (fun j _ ↦ offset_nonneg w j)
      (Finset.mem_range.mpr (lt_of_not_ge hi))
    linarith [show 0≤β*i by exact mul_nonneg (by linarith) (Nat.cast_nonneg i)]

/-- A geometrically summed lower bound for the limiting shot noise.
The rate-one arrival process eventually gives at least 3τ/4 mass
at large temperatures. -/
theorem shot_lower {ρ β : ℝ} (hρ : 0<ρ) (hβ : 1<β) (hprod : ρ*β<1) {z : Z} (hw : z.1∈goodTail) (hz : 0<z.2.2)
    (haverage : Tendsto (fun i : ℕ ↦ offset z.1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ τ : ℝ in atTop, ρ*τ≤1+tail (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ := by
  obtain ⟨D,hD,hD'⟩ := upper_linear hβ haverage
  let C := z.2.2+D
  have hC : 0<C := by dsimp [C]; linarith
  have hlim : Tendsto (fun τ : ℝ ↦ exp (-C/τ)) atTop (𝓝 1) := by
    have h := (tendsto_inv_atTop_zero.const_mul (-C))
    have hh := continuous_exp.continuousAt.tendsto.comp h
    simpa only [Function.comp_def,div_eq_mul_inv,neg_mul,mul_zero,neg_zero,exp_zero] using hh
  filter_upwards [eventually_gt_atTop (0:ℝ),hlim.eventually (Ioi_mem_nhds hprod)] with τ ht hC'
  let q := exp (-β/τ)
  have hq : 0<q := exp_pos _
  have hq' : q<1 := exp_lt_one_iff.mpr (by exact div_neg_of_neg_of_pos (by linarith) ht)
  have hs : Summable (fun i ↦ exp ((z.2.1-(z.2.1+z.2.2+offset z.1 i))/τ)) := by
    convert (offset_summable hw ht).mul_left (exp (-z.2.2/τ)) using 1
    ext i
    rw [← exp_add]
    congr 1
    ring
  have hgeom : Summable (fun i : ℕ ↦ exp (-C/τ)*q^i) :=
    (summable_geometric_of_lt_one hq.le hq').mul_left _
  have hbound : exp (-C/τ)/(1-q)≤tail (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ := by
    rw [tail]
    simp only [ite_eq_right ht.ne']
    have h := hgeom.tsum_le_tsum (fun i ↦ by
      dsimp [q]
      rw [← exp_nat_mul,← exp_add]
      apply exp_le_exp.mpr
      have hd := div_le_div_of_nonneg_right (hD' i) ht.le
      dsimp [C]
      field_simp [ht.ne'] at hd ⊢
      linarith) hs
    rw [tsum_mul_left,tsum_geometric_of_lt_one hq.le hq',← div_eq_mul_inv] at h
    exact h
  have hd : 0<1-q := sub_pos.mpr hq'
  have hqbound : 1-q≤β/τ := by
    have h := add_one_le_exp (-β/τ)
    dsimp [q]
    rw [neg_div] at h ⊢
    norm_num at h ⊢
    linarith
  have hl : ρ*τ≤exp (-C/τ)/(1-q) := by
    apply (le_div_iff₀ hd).2
    have hh := mul_le_mul_of_nonneg_left hqbound (by positivity : 0≤ρ*τ)
    rw [show ρ*τ*(β/τ)=ρ*β by field_simp [ht.ne']] at hh
    exact hh.trans (le_of_lt hC')
  linarith [hl.trans hbound,tail_nonneg (fun i ↦ z.2.1+z.2.2+offset z.1 i) z.2.1 τ]


theorem loss_exp (z : ℝ) : loss (exp z)=sp z := by
  change Burr.L (exp z)=_
  rw [Burr.L,max_eq_left (exp_pos _).le]
  rfl

theorem tail_summable {x : ℕ→ℝ} (hx : x∈good) {ell : ℝ} (he : 0<ell) (z : ℝ) :
    Summable (fun i ↦ loss (exp z*heat (gap x i) ell)) := by
  apply Summable.of_norm_bounded (g:=fun i ↦ exp z*exp (-gap x i/ell))
    ((gap_summable x hx.1 hx.2 he).mul_left _)
  intro i
  exact (loss_norm _ (mul_nonneg (exp_pos _).le (heat_nonneg _ _))).trans_eq
    (by simp [heat,he.ne',exp_pos])

theorem mark_eq {ell : ℝ} (he : 0<ell) (z g : ℝ) :
    loss (exp z*heat g ell)=sp (z-g/ell) := by
  rw [heat,ite_eq_right he.ne',← exp_add,loss_exp]
  congr 1
  ring

theorem width_positive {x : ℕ→ℝ} {ell z : ℝ} (he : 0<ell) (hg : 0≤limitGain x (ell,z)) :
    1<ell ∧ 0<z := by
  have ht : 0≤transformedLimit loss x (ell,z) := tsum_nonneg fun i ↦
    loss_nonneg (mul_nonneg (exp_pos _).le (heat_nonneg _ _))
  have hs := PowerLayerContactClearance.softplus_contact z
  change max z 0<sp z at hs
  unfold limitGain at hg
  simp only [Prod.fst,Prod.snd,loss_exp] at hg
  have h : 0<ell*z := by linarith [le_max_right z 0]
  have hz := pos_of_mul_pos_right h he.le
  refine ⟨?_,hz⟩
  by_contra! hbad
  linarith [mul_le_mul_of_nonneg_right hbad hz.le,le_max_left z 0]



theorem shot_raw {x : ℕ→ℝ} (hx : x∈good)
    (havg : Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1))
    {ρ : ℝ} (hρ : 0<ρ) (hρ1 : ρ<1) :
    ∀ᶠ ell : ℝ in atTop,ρ*ell≤1+limitTail x ell := by
  let β := (1+ρ⁻¹)/2
  have hI : 1<ρ⁻¹ := (one_lt_inv₀ hρ).2 hρ1
  have hb : 1<β := by dsimp [β]; linarith
  have hp : ρ*β<1 := by
    dsimp [β]
    rw [← mul_div_assoc,mul_add,mul_one,mul_inv_cancel₀ hρ.ne']
    linarith
  have h := shot_lower hρ hb hp hx.2 (show 0<(headTail x).2.2 from hx.1 1) havg
  filter_upwards [h,eventually_gt_atTop (0:ℝ)] with ell h1 hell
  have he : tail (fun i ↦ (headTail x).2.1+(headTail x).2.2+offset (headTail x).1 i)
      (headTail x).2.1 ell=limitTail x ell := by
    unfold tail limitTail
    simp only [heat,ite_eq_right hell.ne']
    apply tsum_congr
    intro i
    rw [gap_eq x hx.1]
    congr 1
    dsimp [headTail]
    ring
  rwa [← he]

theorem tail_lower {x : ℕ→ℝ} (hx : x∈good) {ell : ℝ} (he : 0<ell) (z : ℝ) :
    sp z*(1+limitTail x ell)≤loss (exp z)+transformedLimit loss x (ell,z) := by
  have hs : Summable (fun i ↦ sp z*heat (gap x i) ell) := by
    simpa only [heat,ite_eq_right he.ne'] using (gap_summable x hx.1 hx.2 he).mul_left (sp z)
  have H := hs.tsum_le_tsum (fun i ↦ by
    rw [mark_eq he,heat,ite_eq_right he.ne',mul_comm,neg_div]
    exact Disc2BurrParetoWidth.softplus_mark_lower z (gap x i/ell) (div_nonneg (by rw [gap_eq x hx.1]; exact add_nonneg (hx.1 1).le (offset_nonneg _ _)) he.le))
    (tail_summable hx he z)
  rw [tsum_mul_left] at H
  unfold limitTail transformedLimit
  rw [loss_exp]
  linarith

theorem count_lower {x : ℕ→ℝ} (hx : x∈good)
    (havg : Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ ell : ℝ in atTop,∀ i < ⌈(3/2:ℝ)*ell⌉₊,gap x i≤2*ell := by
  obtain ⟨D,hD,hD'⟩ := upper_linear (by norm_num : (1:ℝ)<5/4) havg
  filter_upwards [eventually_ge_atTop (8*(x 1+D))] with ell hE i hi
  have hi' : (i:ℝ)<(3/2:ℝ)*ell := (Nat.lt_ceil).mp hi
  rw [gap_eq x hx.1]
  have h := hD' i
  dsimp [headTail] at h ⊢
  linarith

theorem large_width_loses {x : ℕ→ℝ} (hx : x∈good)
    (havg : Tendsto (fun i : ℕ ↦ offset (headTail x).1 i/(i:ℝ)) atTop (𝓝 1)) :
    ∀ᶠ ell : ℝ in atTop,∀ z : ℝ,limitGain x (ell,z)<0 := by
  let c := sp (-6)
  have hc : 0<c := Disc2BurrParetoWidth.extra_pos
  let ρ := (6+c/2)/(6+c)
  have hρ : 0<ρ := div_pos (by linarith) (by linarith)
  have hρ1 : ρ<1 := (div_lt_one (by linarith : 0<6+c)).2 (by linarith)
  have hρgap : 6<ρ*(6+c) := by dsimp [ρ]; rw [div_mul_cancel₀ _ (by linarith : 6+c≠0)]; linarith
  filter_upwards [shot_raw hx havg hρ hρ1,count_lower hx havg,eventually_gt_atTop (0:ℝ)] with ell hshot hcount he z
  by_contra! hb
  have hz := (width_positive he hb).2
  by_cases hZ : z≤6
  · have h := tail_lower hx he z
    have hsp := Disc2BurrParetoWidth.softplus_extra hZ
    have hs : 0≤sp z := BurrParetoEdge.softplus_nonneg _
    have H := mul_le_mul_of_nonneg_left hshot hs
    have H' := mul_le_mul_of_nonneg_left hsp (mul_nonneg hρ.le he.le)
    have H'' := mul_nonneg (sub_nonneg.mpr hρ1.le) (sub_nonneg.mpr hZ)
    have hz' : z<ρ*(z+c) := by nlinarith only [H'',hρgap]
    have hz'' := mul_lt_mul_of_pos_left hz' he
    change 0≤ell*z-loss (exp z)-transformedLimit loss x (ell,z) at hb
    nlinarith only [h,H,H',hz'',hb]
  · let N := ⌈(3/2:ℝ)*ell⌉₊
    have hsum : (N:ℝ)*(z-2)≤transformedLimit loss x (ell,z) := by
      calc
        _ = ∑ i∈Finset.range N,(z-2) := by simp; ring
        _ ≤ ∑ i∈Finset.range N,loss (exp z*heat (gap x i) ell) := by
          apply Finset.sum_le_sum
          intro i hi
          rw [mark_eq he]
          have H := (div_le_iff₀ he).2 (hcount i (Finset.mem_range.mp hi))
          have h := PowerLayerContactClearance.softplus_contact (z-gap x i/ell)
          change max (z-gap x i/ell) 0<sp (z-gap x i/ell) at h
          linarith [le_max_left (z-gap x i/ell) 0]
        _ ≤ _ := (tail_summable hx he z).sum_le_tsum _ (fun _ _ ↦ loss_nonneg (mul_nonneg (exp_pos _).le (heat_nonneg _ _)))
    have hNat : (3/2:ℝ)*ell≤N := Nat.le_ceil _
    have hmul := mul_le_mul_of_nonneg_right hNat (by linarith : 0≤z-2)
    have hh := mul_pos he (show 0<z-6 by linarith)
    have hl := loss_nonneg (exp_pos z).le
    change 0≤ell*z-loss (exp z)-transformedLimit loss x (ell,z) at hb
    nlinarith only [hsum,hmul,hh,hl,hb]

theorem localized_ae : ∀ᵐ x ∂stdExpSpace,LeftLayerGlobal.localized x := by
  filter_upwards [good_ae,LeftEWLayerGlobal.average_ae] with x hx havg
  obtain ⟨B,hB⟩ := eventually_atTop.mp (large_width_loses hx havg)
  obtain ⟨N,hN⟩ := exists_nat_gt (2*max B 1)
  refine ⟨max (max B 1) (2*gap x N),by positivity,?_⟩
  intro p hp hg
  rcases mem_insert_iff.mp hp with rfl|hp
  · exact Or.inl rfl
  have he : 0<p.1 := hp.1
  have hne : p≠(0,0) := fun h ↦ he.ne' (congrArg Prod.fst h)
  rw [LeftLayerGlobal.criterion,ite_eq_right hne] at hg
  obtain ⟨hw,hz⟩ := width_positive he hg
  have hwidth : p.1<B := by by_contra! h; exact (hB p.1 h p.2).not_ge hg
  have hzB : p.2≤2*gap x N := by
    by_contra! hbad
    have hsum : (N:ℝ)*(p.2/2)≤transformedLimit loss x p := by
      calc
        _ = ∑ i∈Finset.range N,p.2/2 := by simp
        _ ≤ ∑ i∈Finset.range N,loss (exp p.2*heat (gap x i) p.1) := by
          apply Finset.sum_le_sum
          intro i hi
          rw [mark_eq he]
          have H := LeftGammaJointRace.gap_mono hx.1 (Finset.mem_range.mp hi).le
          have H' : gap x i/p.1≤gap x N := by
            apply (div_le_iff₀ he).2
            exact H.trans (le_mul_of_one_le_right (by rw [gap_eq x hx.1]; exact add_nonneg (hx.1 1).le (offset_nonneg _ _)) hw.le)
          have h := PowerLayerContactClearance.softplus_contact (p.2-gap x i/p.1)
          change max (p.2-gap x i/p.1) 0<sp (p.2-gap x i/p.1) at h
          linarith [le_max_left (p.2-gap x i/p.1) 0]
        _ ≤ _ := (tail_summable hx he p.2).sum_le_tsum _ (fun _ _ ↦ loss_nonneg (mul_nonneg (exp_pos _).le (heat_nonneg _ _)))
    have hN' : 2*p.1<(N:ℝ) := (mul_lt_mul_of_pos_left (hwidth.trans_le (le_max_left _ _)) (by norm_num)).trans hN
    have H := mul_lt_mul_of_pos_right hN' hz
    have hL := loss_nonneg (exp_pos p.2).le
    unfold limitGain at hg
    linarith only [hsum,H,hL,hg]
  exact Or.inr ⟨⟨by linarith, hwidth.le.trans ((le_max_left _ _).trans (le_max_left _ _))⟩,
    ⟨hz.le,hzB.trans (le_max_right _ _)⟩⟩

#print axioms localized_ae
end Asymptotics.LeftInvBurrPoisson
