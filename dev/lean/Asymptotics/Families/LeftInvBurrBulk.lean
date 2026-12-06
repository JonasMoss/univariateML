module
public import Asymptotics.Families.LeftInvBurrSelect

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrBulk
open LeftInvBurrLocal LeftInvBurrSelect LeftInvBurrOffset LeftInvBurrWidth LeftInvBurrRate
open Burr (Chart domain logDensity)
open Twopiece4GedProfilePath
local notation "sp" => UnivariateML.BurrHeld.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def rate (q : Chart) := if q.2.1=0 then q.1 else q.1*q.2.1
theorem rate_meas : Measurable rate :=
  measurable_fst.ite (measurableSet_eq_fun measurable_snd.fst measurable_const) (measurable_fst.mul measurable_snd.fst)

theorem finite_global {n : ℕ} {y : Fin n→ℝ} {q : Chart}
    (hq : q∈domain) (hf : IsLUB (F y '' domain) (value y q)) :
    IsMaxOn (F y) domain q := by
  intro p hp
  have H := hf.1 ⟨p,hp,rfl⟩
  change F y p≤F y q
  simpa [value,hq.2.1.ne'] using H

theorem sharp_eq {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : Chart}
    (hq : q.2.1=0 ∧ q.2.2=first hn y ∧ 0<q.1)
    (hf : IsLUB (F y '' domain) (value y q)) :
    q.1⁻¹ = (∑ i,(y i-first hn y))/(n:ℝ) := by
  let f := fun A : ℝ ↦ sharp y A (first hn y)
  have hm : IsMaxOn f (Ioi 0) q.1 := by
    intro A hA
    have H := sharp_dominated hn y hf.1 hA (first_le hn y)
    change sharp y A (first hn y)≤sharp y q.1 (first hn y)
    simpa [value,hq.1,hq.2.1] using H
  have hd (i : Fin n) : HasDerivAt (fun A ↦ log A-A*(y i-first hn y))
      (q.1⁻¹-(y i-first hn y)) q.1 := by
    convert (hasDerivAt_log hq.2.2.ne').sub ((hasDerivAt_id q.1).mul_const (y i-first hn y)) using 1 <;> first | rfl | simp
  have H := (hm.isLocalMax (Ioi_mem_nhds hq.2.2)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at H
  apply (eq_div_iff (Nat.cast_ne_zero.mpr hn.ne')).mpr
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  linarith

theorem finite_inverse_diff {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : Chart}
    (hq : q∈domain) (hm : IsMaxOn (F y) domain q) :
    |(q.1*q.2.1)⁻¹-(∑ i,(y i-first hn y))/(n:ℝ)|≤q.2.2-first hn y := by
  let A := q.1*q.2.1
  let b := q.2.1
  let v := q.2.2
  let M := first hn y
  let S := ∑ i,sp (b*(v-y i))
  have hA : 0<A := mul_pos hq.1 hq.2.1
  have hb : 0<b := hq.2.1
  let g (r : ℝ) := (r/b,b,v)
  have hfit : IsMaxOn (fun r ↦ F y (g r)) (Ioi 0) A := by
    intro r hr
    have H := hm (show g r∈domain from ⟨div_pos hr hb,hb,mem_univ _⟩)
    have he : g A=q := by
      unfold g A b v
      exact Prod.ext (mul_div_cancel_right₀ _ (show q.2.1≠0 from hb.ne')) rfl
    change F y (g r)≤F y (g A)
    rwa [he]
  let l (r : ℝ) := ∑ i,(log r-r*(y i-v)-(1+r/b)*sp (b*(v-y i)))
  have he (r : ℝ) (hr : 0<r) : F y (g r)=l r := by
    have hg : g r∈domain := ⟨div_pos hr hb,hb,mem_univ _⟩
    unfold F l
    apply Finset.sum_congr rfl
    intro i _
    rw [split hg]
    change log (r/b*b)-(r/b*b)*(y i-v)-(1+r/b)*sp (b*(v-y i))=_
    rw [div_mul_cancel₀ _ hb.ne']
  have hl : IsMaxOn l (Ioi 0) A := by
    intro r hr
    change l r≤l A
    rw [← he r hr,← he A hA]
    exact hfit hr
  have hd (i : Fin n) : HasDerivAt (fun r : ℝ ↦ log r-r*(y i-v)-(1+r/b)*sp (b*(v-y i)))
      (A⁻¹-(y i-v)-sp (b*(v-y i))/b) A := by
    have h := ((hasDerivAt_log hA.ne').sub ((hasDerivAt_id A).mul_const (y i-v))).sub
      ((((hasDerivAt_id A).div_const b).const_add 1).mul_const (sp (b*(v-y i))))
    convert h using 1
    · rfl
    · simp [id]; ring
  have H := (hl.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.sum_div] at H
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hEq : A⁻¹-(∑ i,(y i-M))/(n:ℝ)=-(v-M)+S/(b*n) := by
    have heq : (∑ i,(y i-v))-(∑ i,(y i-M))= -(n:ℝ)*(v-M) := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      ring
    have hS' : (∑ i,(y i-v))=(∑ i,y i)-(n:ℝ)*v := by
      simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    rw [← hS'] at H
    change (n:ℝ)*A⁻¹-(∑ i,(y i-v))-S/b=0 at H
    have hh : A⁻¹=((∑ i,(y i-v))+S/b)/(n:ℝ) := by
      apply (eq_div_iff hnR.ne').mpr
      linarith
    rw [hh]
    rw [show (∑ i,(y i-v))=(∑ i,(y i-M))-(n:ℝ)*(v-M) by linarith only [heq]]
    field_simp [hnR.ne',hb.ne']
    ring
  have hc := finite_competitive hn y hq hm
  obtain ⟨hz,_⟩ := contact_offset hn y hc
  have hpos : 0<v-M := (mul_pos_iff_of_pos_left hb).mp hz
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ BurrParetoEdge.softplus_nonneg _)
  have hbound : (1+q.1)*S≤(n:ℝ)*A*(v-M) := by
    have H := exact_increment hn y hq
    dsimp only at H
    have he (i : Fin n) : ((q.2.2-first hn y)-(y i-first hn y))/q.2.1⁻¹=b*(v-y i) := by
      unfold b v; rw [div_inv_eq_mul]; ring
    rw [show q.1*q.2.1*q.2.1⁻¹=q.1 by rw [mul_assoc,mul_inv_cancel₀ hb.ne',mul_one]] at H
    simp_rw [he] at H
    change F y q-sharp y A M=(n:ℝ)*A*(v-M)-(1+q.1)*S at H
    linarith only [H,hc.2 A hA]
  have hSle : S/(b*n)≤v-M := by
    apply (div_le_iff₀ (mul_pos hb hnR)).mpr
    have hAeq : A=q.1*b := rfl
    have hT := mul_nonneg (mul_nonneg hb.le hnR.le) hpos.le
    by_contra! h
    have H := mul_lt_mul_of_pos_left h (add_pos_of_pos_of_nonneg one_pos (show 0≤q.1 from hq.1.le))
    nlinarith only [H,hbound,hAeq,hT]
  change |A⁻¹-(∑ i,(y i-M))/(n:ℝ)|≤v-M
  rw [hEq]
  exact abs_le.mpr ⟨by linarith [div_nonneg hS (mul_pos hb hnR).le],by linarith⟩

theorem rate_diff_tight (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ (n:ℝ)*(rate (m.estimate n w)-Threshold.exponentialShape s n w)) := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨L,hL,S,hS,hwidth⟩ := uniform_coords ha s (η/2) hη2
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s a 1 ha one_pos
  obtain ⟨H,hH,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let K (n : ℕ) := {w | |Threshold.exponentialShape s n w-a|<a/2}
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
    simpa only [K,Set.compl_setOf,not_lt,Real.dist_eq] using h
  let J (n : ℕ) := ((G n∩H n)∩K n)∩{w | fitEvent s m n w}
  have hF : Tendsto (fun n ↦ P ({w | fitEvent s m n w}:Set Ω)ᶜ) atTop (𝓝 0) := hm
  have hJ := GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hK) hF
  refine ⟨4*a^2*L*S,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hwidth,hJ.eventually (Iio_mem_nhds hη2)] with n hn hw hJn
  let Bad := {w | ∃ q : Chart,∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q ∧
    ((n:ℝ)*q.2.1⁻¹>L ∨ q.2.1*(q.2.2-first hn (fun i : Fin n ↦ s.obs i w))>S)}
  have hsub : {w | 4*a^2*L*S<‖(n:ℝ)*(rate (m.estimate n w)-Threshold.exponentialShape s n w)‖}⊆(J n)ᶜ∪Bad := by
    intro w hbad
    by_contra! H'
    have hwJ : w∈J n := by by_contra h; exact H' (Or.inl h)
    obtain ⟨hn',hq,hf⟩ := hwJ.2
    let q := m.estimate n w
    let y : Fin n→ℝ := fun i ↦ s.obs i w
    let B := Threshold.exponentialShape s n w
    have hB : 0<B ∧ B≤2*a := by
      have h := abs_lt.mp (show |B-a|<a/2 from hwJ.1.2)
      constructor <;> linarith [h.1,h.2]
    have he : B⁻¹=(∑ i,(y i-first hn y))/(n:ℝ) := by
      unfold B
      rw [← sharpRate_sample ha s hn w]
      simp [sharpRate,y]
    rcases hq with hq|hq
    · have hmax := finite_global hq hf
      have hc := finite_competitive hn y hq hmax
      have hobs (i : Fin n) : 0≤y i := ((hmean n w hwJ.1.1.2).1 i).le
      have hA := (hcol n w hn hwJ.1.1.1 q hq (competitive_truth hn ha y hobs hc)).2.2
      let A := q.1*q.2.1
      have hA0 : 0<A := mul_pos hq.1 hq.2.1
      have hA2 : A≤2*a := by unfold A; linarith [(abs_lt.mp hA).2]
      have hW : (n:ℝ)*q.2.1⁻¹≤L := le_of_not_gt fun h ↦ H' (Or.inr ⟨q,hn,hc,Or.inl h⟩)
      have hZ : q.2.1*(q.2.2-first hn y)≤S := le_of_not_gt fun h ↦ H' (Or.inr ⟨q,hn,hc,Or.inr h⟩)
      have hz := (contact_offset hn y hc).1
      have hD := finite_inverse_diff hn y hq hmax
      rw [← he] at hD
      have hprod := mul_le_mul hW hZ hz.le hL.le
      have heq : (n:ℝ)*q.2.1⁻¹*(q.2.1*(q.2.2-first hn y))=(n:ℝ)*(q.2.2-first hn y) := by field_simp [show q.2.1≠0 from hq.2.1.ne']
      rw [heq] at hprod
      have hInv := mul_le_mul_of_nonneg_left hD (Nat.cast_nonneg (α:=ℝ) n)
      have hInv' := hInv.trans hprod
      have hAbs : |A-B|=A*B*|A⁻¹-B⁻¹| := by
        rw [← abs_of_nonneg (mul_nonneg hA0.le hB.1.le),← abs_mul]
        have hE : A*B*(A⁻¹-B⁻¹)= -(A-B) := by field_simp [hA0.ne',hB.1.ne']; ring
        rw [hE,abs_neg]
      change 4*a^2*L*S<‖(n:ℝ)*(rate q-B)‖ at hbad
      rw [rate,ite_eq_right hq.2.1.ne',Real.norm_eq_abs,abs_mul,abs_of_nonneg (Nat.cast_nonneg n)] at hbad
      change 4*a^2*L*S<(n:ℝ)*|A-B| at hbad
      rw [hAbs] at hbad
      have H := mul_le_mul (mul_le_mul hA2 hB.2 hB.1.le (by positivity : 0≤2*a)) hInv'
        (mul_nonneg (Nat.cast_nonneg n) (abs_nonneg _)) (by positivity : 0≤2*a*(2*a))
      nlinarith only [H,hbad]
    · have hqA : q.1⁻¹=B⁻¹ := (sharp_eq hn y hq hf).trans he.symm
      have hqB := inv_injective hqA
      change 4*a^2*L*S<‖(n:ℝ)*(rate q-B)‖ at hbad
      rw [rate,ite_eq_left hq.1,hqB,sub_self,mul_zero,norm_zero] at hbad
      linarith [show 0≤4*a^2*L*S by positivity]
  apply (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ?_)
  change P (J n)ᶜ+P Bad<η
  by_cases ht : η=⊤
  · rw [ht] at hw hJn ⊢
    exact ENNReal.add_lt_top.mpr ⟨by simpa using hJn,by simpa using hw⟩
  · have H := ENNReal.add_lt_add hJn hw
    rwa [ENNReal.add_halves] at H

theorem bulk_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop id
      (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.exponential_shape_limit ha s)
  · intro n
    exact (((rate_meas.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  apply (LeftEWLayerReported.sqrt_negligible (rate_diff_tight ha s m hm)).congr
  · intro n
    exact ae_of_all _ fun w ↦ by unfold rootNError; simp only [smul_eq_mul]; ring
  · exact ae_of_all _ fun _ ↦ rfl

theorem exists_closed_bulk_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω Chart,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
    TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop id (fun _ ↦ P)
      (gaussianReal 0 (a^2).toNNReal) := by
  obtain ⟨m,hm⟩ := exists_closed_fit ha s
  exact ⟨m,hm,bulk_limit ha s m hm⟩

#print axioms exists_closed_bulk_limit
#print axioms rate_diff_tight
#print axioms finite_inverse_diff
end Asymptotics.LeftInvBurrBulk
