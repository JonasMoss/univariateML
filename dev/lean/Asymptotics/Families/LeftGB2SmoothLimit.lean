module
public import Asymptotics.Families.LeftGB2KinkLimit
public import Asymptotics.Families.LeftLayerRace
public import Asymptotics.Families.LeftEWLayerSample

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2SmoothLimit
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4GedProfilePath Twopiece4ExponentialRace LeftLayerRace
open GB2LayerCommon LeftEWLayerSample LeftLayerKernel
open scoped LeftLayerKernel.Burr

noncomputable def psiGap (q : ℝ) := deriv Gamma q/Gamma q-deriv Gamma 1

theorem correction_limit {q ell : ℝ} (hq : 0<q) (hell : 0<ell) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*oneSidedCorrection (ell/(n:ℝ)) q) atTop (𝓝 (ell*psiGap q)) := by
  have h := oneSided_correction_deriv hq
  have hQ := h.tendsto_slope
  have h0 : Tendsto (fun n : ℕ ↦ ell/(n:ℝ)) atTop (𝓝[≠] 0) := by
    rw [tendsto_nhdsWithin_iff]
    refine ⟨?_,?_⟩
    · simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul ell
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact (div_pos hell (Nat.cast_pos.mpr hn)).ne'
  have H := (hQ.comp h0).const_mul ell
  change Tendsto _ _ (𝓝 (ell*psiGap q)) at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  have hz : oneSidedCorrection 0 q=0 := by simp [oneSidedCorrection,Gamma_one]
  simp only [Function.comp_apply,slope,vsub_eq_sub,sub_zero,hz,smul_eq_mul]
  field_simp [hnR,hell.ne']

noncomputable def raceSmooth (n : ℕ) (x : ℕ→ℝ) (ell z q : ℝ) :=
  ell*z+(n:ℝ)*oneSidedCorrection (ell/(n:ℝ)) q-
    (ell/(n:ℝ)+q)*(Burr.L (exp z)+transformedTail Burr.L n x (ell,z))

noncomputable def smooth (x : ℕ→ℝ) (ell z q : ℝ) :=
  ell*z+ell*psiGap q-q*(Burr.L (exp z)+transformedLimit Burr.L x (ell,z))

theorem smooth_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail) {ell q : ℝ} (hell : 0<ell) (hq : 0<q) (z : ℝ) (hz : 0≤z) :
    Tendsto (fun n ↦ raceSmooth n x ell z q) atTop (𝓝 (smooth x ell z q)) := by
  have h := transformed_uniform Burr.L_cont zero_le_one
    (fun u hu ↦ by rw [one_mul]; exact Burr.L_norm u hu) hx hell (S:=z) (gap_summable x hx hg hell)
  have hT := h.tendsto_at (show (ell,z)∈Icc 0 ell ×ˢ Icc 0 z from ⟨⟨hell.le,le_rfl⟩,⟨hz,le_rfl⟩⟩)
  have hR : Tendsto (fun n : ℕ ↦ ell/(n:ℝ)+q) atTop (𝓝 q) := by
    simpa [div_eq_mul_inv] using ((tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul ell).add_const q
  unfold raceSmooth smooth
  exact ((correction_limit hq hell).const_add (ell*z)).sub (hR.mul (hT.const_add _))

theorem sample_split {n : ℕ} (hn : 0<n) {a ell q : ℝ} (ha : 0<a) (hell : 0<ell) (hq : 0<q)
    (x : Fin n→ℝ) (z : ℝ) :
    let y (i : Fin n) := -x i/((n:ℝ)*a)
    let M := -first hn x/((n:ℝ)*a)
    let b := (n:ℝ)*a/ell
    let v := M-z/b
    (∑ i,GB2LogLaw.logDensity v b (ell/(n:ℝ)) q (y i))-
      LeftGB2PowerCompetingFace.sharp y a M =
      ell*z+(n:ℝ)*oneSidedCorrection (ell/(n:ℝ)) q-
        (ell/(n:ℝ)+q)*markSum Burr.L hn x (ell,z) := by
  dsimp only
  let y (i : Fin n) := -x i/((n:ℝ)*a)
  let M := -first hn x/((n:ℝ)*a)
  let b := (n:ℝ)*a/ell
  let v := M-z/b
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hb : 0<b := by unfold b; positivity
  have hp : 0<ell/(n:ℝ) := div_pos hell hnR
  have hA : b*(ell/(n:ℝ))=a := by unfold b; field_simp [hnR.ne',hell.ne']
  have he (i : Fin n) :
      GB2LogLaw.logDensity v b (ell/(n:ℝ)) q (y i)-(log a+a*(y i-M))=
        ell*z/(n:ℝ)+oneSidedCorrection (ell/(n:ℝ)) q-
          (ell/(n:ℝ)+q)*Burr.L (exp (z+(first hn x-x i)/ell)) := by
    rw [gb2_power_chart hb hp hq,hA]
    have hZ : b*(y i-v)=z+(first hn x-x i)/ell := by
      dsimp [b,y,v,M]
      field_simp [hnR.ne',ha.ne',hell.ne']
      ring
    rw [hZ]
    unfold Burr.L softplus
    rw [max_eq_left (exp_pos _).le]
    have hC : a*(M-v)=ell*z/(n:ℝ) := by dsimp [M,v,b]; field_simp [ha.ne',hnR.ne',hell.ne']; ring
    linarith only [hC]
  unfold LeftGB2PowerCompetingFace.sharp
  change (∑ i,GB2LogLaw.logDensity v b (ell/(n:ℝ)) q (y i))-(∑ i,(log a+a*(y i-M)))=_
  rw [← Finset.sum_sub_distrib]
  simp_rw [he]
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  unfold markSum
  field_simp [hnR.ne']

#print axioms smooth_limit
#print axioms sample_split
end Asymptotics.LeftGB2SmoothLimit
