module

public import Asymptotics.Families.NSBetaMixedScores
public import Asymptotics.Families.ParetoClanFractionalClearance
import all Asymptotics.Edge.General

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaFractionalClearance

open NSBetaEdge
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def rate (a b : ℝ) := Edge.scale (coefficient a b/a) a
noncomputable def score {n : ℕ} (a b r : ℝ) (d : Fin n→ℝ) (v : ℝ) :=
  (a-1)*(∑ i,(r*d i+v)⁻¹)-(a+b-1)*(n:ℝ)/(r+v)

theorem widthFit_root {n : ℕ} (hn : 0<n) {a b r : ℝ} (ha : 1<a) (hb : 0<b) (hr : 0<r)
    (d : Fin n→ℝ) (hd : ∀ i,d i<1) :
    let o := r*(widthFit a b d-1)
    (∀ i,0<r*d i+o) ∧ 0<r+o ∧ score a b r d o=0 := by
  let f := widthFit a b d
  have H := Endpoint.fit_root hn (show 1<1+(a-1)/b by linarith [div_pos (sub_pos.mpr ha) hb])
    (fun i ↦ 1-d i) (fun i ↦ sub_pos.mpr (hd i))
  change (∀ i,1-d i<f) ∧ Endpoint.endpointScore (1+(a-1)/b) (fun i ↦ 1-d i) f=0 at H
  have hf : 0<f := (sub_pos.mpr (hd ⟨0,hn⟩)).trans (H.1 ⟨0,hn⟩)
  let o := r*(f-1)
  have hgap (i : Fin n) : 0<r*d i+o := by dsimp [o]; nlinarith [mul_pos hr (sub_pos.mpr (H.1 i))]
  have hW : 0<r+o := by dsimp [o]; nlinarith [mul_pos hr hf]
  refine ⟨hgap,hW,?_⟩
  change score a b r d o=0
  have he (i : Fin n) : (1-d i)/(f-(1-d i))=(r+o)*(r*d i+o)⁻¹-1 := by
    have h := H.1 i
    have h1 : f-(1-d i)=(r*d i+o)/r := by dsimp [o]; field_simp [hr.ne']; ring
    rw [h1,div_div_eq_mul_div,← div_eq_mul_inv]
    rw [show (1-d i)*r=(r+o)-(r*d i+o) by ring,sub_div,div_self (hgap i).ne']
  have hS := H.2
  unfold Endpoint.endpointScore at hS
  simp_rw [he,Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,mul_one] at hS
  have hE : 1+(a-1)/b-1=(a-1)/b := by ring
  rw [hE] at hS
  have hS' : (a-1)*((r+o)*(∑ i,(r*d i+o)⁻¹)-(n:ℝ))=(n:ℝ)*b := by
    have heq := congrArg (fun x : ℝ ↦ b*x) hS
    field_simp [hb.ne'] at heq
    simp only [← inv_eq_one_div] at heq
    nlinarith
  unfold score
  apply sub_eq_zero.mpr
  apply (eq_div_iff hW.ne').mpr
  nlinarith

theorem score_lower_tight {a b : ℝ} (ha : 1<a) (ha2 : a<2) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (v η : ℝ) (hv : 0<v) (hη : 0<η) :
    ∃ K>0,∀ᶠ n : ℕ in atTop,P.real {w | score a b (rate a b n) (fun i : Fin n ↦ s.obs i w) v≤ -K}<η := by
  have ha0 : 0<a := zero_lt_one.trans ha
  let := isProbabilityMeasureBeta ha0 hb
  have he := edge ha0 hb
  let r := rate a b
  let D (n : ℕ) := (a+b-1)*(n:ℝ)/(r n+v)-(a+b-1)*(n:ℝ)/r n
  have hD : Tendsto D atTop (𝓝 0) := by
    simpa [D,r,rate,neg_sub] using (drift_negligible (Edge.scale_tendsto he.1) (rate_negligible he.1 ha2) (a+b-1) v).neg
  obtain ⟨C,hC,hprob⟩ := ParetoClanFractionalClearance.poisson_crossing_lower_tight (a:=a) v (η/2) (by positivity)
  let K := C+1
  have hK : 0<K := by dsimp [K]; linarith
  let E (n : ℕ) := {w | ¬Edge.feasible (r n) n (fun i ↦ s.obs i w) v ∨
    -C<Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v}
  have hE := Edge.fractional_crossing he.1 he.2 ha ha2 s v (-C)
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0<x))).mpr he.1.distance_pos
  refine ⟨K,hK,?_⟩
  filter_upwards [hE.eventually (Ioi_mem_nhds hprob),
    hD.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),eventually_gt_atTop (0:ℕ)] with n hE hD hn
  have hr : 0<r n := Edge.scale_pos he.1 hn
  have hsub : {w | score a b (r n) (fun i : Fin n ↦ s.obs i w) v≤ -K} ≤ᵐ[P] (E n)ᶜ := by
    filter_upwards [hpos] with w hw hscore
    intro hh
    have hfeas : Edge.feasible (r n) n (fun i ↦ s.obs i w) v :=
      fun i _ ↦ add_pos (mul_pos hr (hw i)) hv
    have hraw : -C<Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v :=
      hh.resolve_left (not_not_intro hfeas)
    have hEq : score a b (r n) (fun i : Fin n ↦ s.obs i w) v =
      Edge.score (betaMeasure a b) a (r n) n (fun i ↦ s.obs i w) v-D n := by
      unfold score Edge.score D
      rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (r n*s.obs i w+v)⁻¹)]
      rw [show (a-1)*(n:ℝ)/r n*(∫ x,x⁻¹ ∂betaMeasure a b)=
        ((a-1)*(∫ x,x⁻¹ ∂betaMeasure a b))*(n:ℝ)/r n by ring,inverse_mean ha hb]
      ring
    rw [hEq] at hscore
    dsimp [K] at hscore
    linarith
  have hm : NullMeasurableSet (E n) P := SupportMixed.crossing_nullMeasurable s _ n v
    (SupportMixed.raw_score_aemeasurable s _ _ n v) _
  have H := ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hsub)
  change P.real {w | score a b (r n) (fun i : Fin n ↦ s.obs i w) v≤ -K}≤P.real ((E n)ᶜ) at H
  rw [measureReal_compl₀ hm] at H
  simp only [measureReal_def,measure_univ,ENNReal.toReal_one] at H
  change 1-η/2<(P (E n)).toReal at hE
  change (P {w | score a b (r n) (fun i : Fin n ↦ s.obs i w) v≤ -K}).toReal<η
  linarith

/-- Isolate the smallest gap in the score difference. Every other
inverse-gap term decreases when the width grows; only the smooth
width normalizer has a positive remainder. -/
theorem score_drop {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {a b r v u : ℝ}
    (ha : 1<a) (hv : v≤u) (hd : ∀ i,0<r*d i+v) :
    score a b r d u-score a b r d v≤
      (a-1)*((r*d j+u)⁻¹-(r*d j+v)⁻¹)+(a+b-1)*(n:ℝ)*((r+v)⁻¹-(r+u)⁻¹) := by
  have H (i : Fin n) : (r*d i+u)⁻¹-(r*d i+v)⁻¹≤0 :=
    sub_nonpos.mpr (inv_anti₀ (hd i) (by linarith))
  have hs : (∑ i,((r*d i+u)⁻¹-(r*d i+v)⁻¹))≤(r*d j+u)⁻¹-(r*d j+v)⁻¹ := by
    rw [← Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ (r*d i+u)⁻¹-(r*d i+v)⁻¹) (Finset.mem_univ j)]
    have hS : ∑ i ∈ Finset.univ.erase j, ((r*d i+u)⁻¹-(r*d i+v)⁻¹)≤0 :=
      Finset.sum_nonpos fun i _ ↦ H i
    linarith
  rw [Finset.sum_sub_distrib] at hs
  have hh := mul_le_mul_of_nonneg_left hs (sub_nonneg.mpr ha.le)
  unfold score
  simp only [div_eq_mul_inv]
  linarith


/-- Width fit remains a positive scaled distance from the first sample
contact in probability. -/
theorem fit_clearance {a b : ℝ} (ha : 1<a) (ha2 : a<2) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (η : ℝ) (hη : 0<η) :
    ∃ δ>0,∀ᶠ n : ℕ in atTop,
      P.real {w | ∃ i : Fin n,rate a b n*s.obs i w+widthStatistic s (rate a b) n w≤δ}<η := by
  let := isProbabilityMeasureBeta (zero_lt_one.trans ha) hb
  let := Endpoint.poissonLaw_probability a
  let he := edge (zero_lt_one.trans ha) hb
  let r := rate a b
  let o := widthStatistic s r
  have H := fractional_width_limit ha ha2 hb s
  obtain ⟨R,hR,hRT⟩ := boundedInProbability_of_limit H (ENNReal.ofReal (η/3)) (by positivity)
  have hRlim : ∀ᶠ n in atTop,P.real {w | R < |o n w| }<η/3 := by
    filter_upwards [hRT] with n hn
    have hh := (ENNReal.toReal_lt_toReal (measure_ne_top P _) ENNReal.ofReal_ne_top).mpr hn
    simpa [o,r,rate,Real.norm_eq_abs,measureReal_def,ENNReal.toReal_ofReal (by positivity : 0≤η/3)] using hh
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  obtain ⟨K,hK,hKlim⟩ := score_lower_tight ha ha2 hb s M (η/3) hM (by positivity)
  let δ := (a-1)/(K+(a-1)/M+2)
  have hδ : 0<δ := div_pos (sub_pos.mpr ha) (by positivity [sub_pos.mpr ha])
  have hsmall := (rate_negligible he.1 ha2).const_mul (2*(a+b-1)*(M+R))
  rw [mul_zero] at hsmall
  have hpos : ∀ᵐ w ∂P,∀ i,0<s.obs i w :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0<x))).mpr he.1.distance_pos
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hRlim,hKlim,hsmall.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),
    (Edge.scale_tendsto he.1).eventually (eventually_gt_atTop (2*(R+M))),eventually_gt_atTop (0:ℕ)] with n hRbad hKbad hsmall hrn hn
  have hr : 0<r n := Edge.scale_pos he.1 hn
  let A := {w | R < |o n w| }
  let B := {w | score a b (r n) (fun i : Fin n ↦ s.obs i w) M≤ -K}
  have hsub : {w | ∃ i : Fin n,r n*s.obs i w+o n w≤δ} ≤ᵐ[P] A∪B := by
    filter_upwards [hpos,sample_lt_one s] with w hw hlt
    rintro ⟨j,hj⟩
    by_contra hbad
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let z := o n w
    have hz : |z|≤R := le_of_not_gt fun h ↦ hbad (Or.inl h)
    have hS : -K<score a b (r n) d M := lt_of_not_ge fun h ↦ hbad (Or.inr h)
    have hroot : (∀ i,0<r n*d i+z) ∧ 0<r n+z ∧ score a b (r n) d z=0 :=
      widthFit_root hn ha hb hr d (fun i ↦ hlt i)
    have hzM : z≤M := (le_abs_self z).trans (hz.trans (by dsimp [M]; linarith))
    have hh := score_drop (b:=b) d j ha hzM hroot.1
    rw [hroot.2.2,sub_zero] at hh
    have h1 : (r n*d j+M)⁻¹≤1/M := by
      rw [one_div]
      exact inv_anti₀ hM (by have h := mul_pos hr (hw j); dsimp [d]; linarith)
    have h2 : 1/δ≤(r n*d j+z)⁻¹ := by rw [one_div]; exact inv_anti₀ (hroot.1 j) hj
    have hW : (a+b-1)*(n:ℝ)*((r n+z)⁻¹-(r n+M)⁻¹)≤1 := by
      have hrz : r n/2≤r n+z := by linarith [(abs_le.mp hz).1,show 2*(R+M)<r n from hrn]
      have hrM : 0<r n+M := add_pos hr hM
      have hden : r n^2/2≤(r n+z)*(r n+M) := by
        have H := mul_le_mul hrz (show r n≤r n+M by linarith) hr.le (by linarith [hroot.2.1])
        linarith
      have hdiff : (r n+z)⁻¹-(r n+M)⁻¹=(M-z)/((r n+z)*(r n+M)) := by
        field_simp [hroot.2.1.ne',hrM.ne']; ring
      have hle : (M-z)/((r n+z)*(r n+M))≤(M+R)/(r n^2/2) := by
        exact (div_le_div_of_nonneg_right (by linarith [(abs_le.mp hz).1] : M-z≤M+R) (mul_pos hroot.2.1 hrM).le).trans
          (div_le_div_of_nonneg_left (by linarith : 0≤M+R) (by positivity) hden)
      rw [hdiff]
      have H := mul_le_mul_of_nonneg_left hle (mul_nonneg (by linarith : 0≤a+b-1) (Nat.cast_nonneg n))
      have hE : (a+b-1)*(n:ℝ)*((M+R)/(r n^2/2))=2*(a+b-1)*(M+R)*((n:ℝ)/(r n)^2) := by ring
      rw [hE] at H
      exact H.trans hsmall.le
    have hδeq : (a-1)*(1/δ)=K+(a-1)/M+2 := by
      unfold δ
      field_simp [(sub_pos.mpr ha).ne',show K+(a-1)/M+2≠0 by positivity [sub_pos.mpr ha]]
    have hZ := mul_le_mul_of_nonneg_left (sub_le_sub h1 h2) (sub_nonneg.mpr ha.le)
    simp only [mul_sub] at hZ hh
    rw [hδeq,show (a-1)*(1/M)=(a-1)/M by ring] at hZ
    linarith
  have H := (ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hsub)).trans (measureReal_union_le _ _)
  change P.real {w | ∃ i : Fin n,r n*s.obs i w+o n w≤δ}≤P.real A+P.real B at H
  change P.real A<η/3 at hRbad
  change P.real B<η/3 at hKbad
  linarith

end Asymptotics.NSBetaFractionalClearance
