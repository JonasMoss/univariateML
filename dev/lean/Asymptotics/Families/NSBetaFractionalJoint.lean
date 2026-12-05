module

public import Asymptotics.Families.NSBetaCriticalFit
public import Asymptotics.Families.NSBetaFractionalClearance
public import Asymptotics.Families.ParetoClanFractionalJoint
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.NSBetaFractionalJoint

open NSBetaMixedScores NSBetaMixedContrast NSBetaFractionalClearance
open NSBetaCriticalJoint (nuisance regularScore nuisance_norm uniform_regular)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

noncomputable def oracle (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : ℝ×F :=
  (NSBetaEdge.widthStatistic s (rate (p 0) (p 1)) n w,normalizedScore s (influence p e) n w)
noncomputable def radius (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) :=
  max 0 (min 1 (min ((rate (p 0) (p 1) n+(oracle p e s n w).1)/2)
    ((rate (p 0) (p 1) n*Threshold.sampleMin s n w+(oracle p e s n w).1)/2)))

theorem oracle_limit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    TendstoInDistribution (oracle p e s) atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) :=
  fractional_fit_influence_joint ha ha2 hb s e

theorem radius_measurable {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) (n : ℕ) :
    AEMeasurable (radius p e s n) P := by
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  have hm := ((oracle_limit ha ha2 hb s e).forall_aemeasurable n).fst
  exact aemeasurable_const.max (aemeasurable_const.min
    (((hm.const_add _).div_const _).min
      ((((Threshold.aemeasurable_sampleMin s n).const_mul _).add hm).div_const _)))

theorem radius_le_one (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) : radius p e s n w≤1 := by
  unfold radius
  exact max_le zero_le_one (min_le_left _ _)

theorem radius_probability {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    ∀ η : ℝ≥0∞,0<η →∃ δ>0,∀ᶠ n in atTop,P {w | radius p e s n w≤δ}<η := by
  intro η hη
  let ε := min 1 η/3
  have hε : 0<ε := ENNReal.div_pos (lt_min one_pos hη).ne' (by norm_num)
  have hεtop : ε≠∞ := ne_of_lt ((ENNReal.div_le_div (min_le_left (1:ℝ≥0∞) η) (le_rfl : (3:ℝ≥0∞)≤3)).trans_lt (by norm_num))
  have hεr : 0<ε.toReal := ENNReal.toReal_pos hε.ne' hεtop
  obtain ⟨δ,hδ,hC⟩ := fit_clearance ha ha2 hb s ε.toReal hεr
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) ε hε
  let t := min (1/2:ℝ) (δ/4)
  have ht : 0<t := lt_min (by norm_num) (by positivity)
  let r := rate (p 0) (p 1)
  have hrate := Edge.scale_tendsto (NSBetaEdge.edge (zero_lt_one.trans ha) hb).1
  refine ⟨t,ht,?_⟩
  filter_upwards [hC,hT,hrate.eventually (eventually_gt_atTop (R+2)),eventually_gt_atTop (0:ℕ)] with n hC hT hn hn0
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | ∃ i : Fin n,r n*s.obs i w+(oracle p e s n w).1≤δ}
  have hB : P B<ε := by
    apply (ENNReal.toReal_lt_toReal (measure_ne_top P _) hεtop).mp
    exact hC
  have hsub : {w | radius p e s n w≤t}⊆A∪B := by
    intro w hw
    by_contra hbad
    have hO : ‖oracle p e s n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl h)
    have hO1 : |(oracle p e s n w).1|≤R := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hO)
    have hW : 2<r n+(oracle p e s n w).1 := by
      linarith [(abs_le.mp hO1).1,show R+2<r n from hn]
    have hM := UnivariateML.Endpoint.min_spec hn0 (fun i : Fin n ↦ s.obs i w)
    rw [← Threshold.sampleMin_eq_fin s hn0] at hM
    obtain ⟨j,hj⟩ := hM.2
    have hgap : δ<r n*Threshold.sampleMin s n w+(oracle p e s n w).1 := by
      rw [← hj]
      exact lt_of_not_ge fun h ↦ hbad (Or.inr ⟨j,h⟩)
    change max 0 (min 1 (min ((r n+(oracle p e s n w).1)/2)
      ((r n*Threshold.sampleMin s n w+(oracle p e s n w).1)/2)))≤t at hw
    have hL : t<min 1 (min ((r n+(oracle p e s n w).1)/2)
      ((r n*Threshold.sampleMin s n w+(oracle p e s n w).1)/2)) :=
      lt_min ((min_le_left _ _).trans_lt (by norm_num : (1/2:ℝ)<1))
        (lt_min (by linarith [min_le_left (1/2:ℝ) (δ/4)]) (by linarith [min_le_right (1/2:ℝ) (δ/4)]))
    exact hL.not_ge ((le_max_right _ _).trans hw)
  have hη' : ε+ε≤η := by
    rw [← two_mul]
    calc
      _ ≤ 3*ε := mul_le_mul' (by norm_num) le_rfl
      _ = min 1 η := by unfold ε; rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]
      _ ≤ η := min_le_right _ _
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt ((ENNReal.add_lt_add hT hB).trans_le hη'))

/-- Exact contrast in outward endpoint and regular free shape coordinates. -/
noncomputable def jointContrast (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  let q := nuisance p e n z.2
  contrast d (q 0) (q 1) (z.1/rate (p 0) (p 1) n) 0-contrast d (p 0) (p 1) 0 0

noncomputable def separated (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  contrast d (p 0) (p 1) (z.1/rate (p 0) (p 1) n) 0-contrast d (p 0) (p 1) 0 0+
    ⟪regularScore p e s n w,z.2⟫-⟪op (freeInfo p e) z.2,z.2⟫/2

theorem sqrt_ratio {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)/rate a b n) atTop (𝓝 0) := by
  have H := continuous_sqrt.continuousAt.tendsto.comp (NSBetaEdge.rate_negligible (NSBetaEdge.edge ha hb).1 ha2)
  rw [sqrt_zero] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr : 0<rate a b n := Edge.scale_pos (NSBetaEdge.edge ha hb).1 hn
  change sqrt ((n:ℝ)/(rate a b n)^2)=_
  rw [sqrt_div (Nat.cast_nonneg n),sqrt_sq hr.le]

/-- Feasibility on the cleared random window. -/
theorem window_feasible {p : V} {e : Fin k ↪ Fin 2}
    {s : IIDSample P (betaMeasure (p 0) (p 1))} {n : ℕ} {w : Ω}
    {z : ℝ×F} (hn : 0<n) (hrate : 0<rate (p 0) (p 1) n) (hr : 0<radius p e s n w)
    (hz : z∈Metric.closedBall (oracle p e s n w) (radius p e s n w)) :
    radius p e s n w≤rate (p 0) (p 1) n+z.1 ∧
      ∀ i : Fin n,radius p e s n w≤rate (p 0) (p 1) n*s.obs i w+z.1 := by
  let r := rate (p 0) (p 1) n
  let o := (oracle p e s n w).1
  let R := radius p e s n w
  have hdist : |z.1-o|≤R := by
    have h := Metric.mem_closedBall.mp hz
    rw [dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,Real.norm_eq_abs] at h
    exact (le_max_left _ _).trans h
  have hR : R≤(r+o)/2 ∧ R≤(r*Threshold.sampleMin s n w+o)/2 := by
    have h : R=min 1 (min ((r+o)/2) ((r*Threshold.sampleMin s n w+o)/2)) := by
      unfold R radius
      have hp : 0<min 1 (min ((r+o)/2) ((r*Threshold.sampleMin s n w+o)/2)) := by
        exact (lt_max_iff.mp hr).resolve_left (lt_irrefl 0)
      rw [max_eq_right hp.le]
    rw [h]
    exact ⟨(min_le_right _ _).trans (min_le_left _ _),(min_le_right _ _).trans (min_le_right _ _)⟩
  have hmin := UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i w)
  rw [← Threshold.sampleMin_eq_fin s hn] at hmin
  refine ⟨by linarith [(abs_le.mp hdist).1,hR.1],fun i ↦ ?_⟩
  have h := mul_le_mul_of_nonneg_left (hmin.1 i) hrate.le
  linarith [(abs_le.mp hdist).1,hR.2]


theorem uniform_separated {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      ε≤|jointContrast p e s n w z-separated p e s n w z|}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  let r := rate (p 0) (p 1)
  have hrate : Tendsto r atTop atTop := Edge.scale_tendsto (NSBetaEdge.edge ha0 hb).1
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) (η/4) hη4
  obtain ⟨δ,hδ,hD⟩ := radius_probability ha ha2 hb s e (η/4) hη4
  let M := R+1
  let W := 1+M/δ
  have hM : 0<M := by dsimp [M]; linarith
  have hW : 1≤W := by dsimp [W]; linarith [div_nonneg hM.le hδ.le]
  have H1 := uniform_regular ha0 hb e s M (ε/2) hM (by positivity)
  have H2 := NSBetaMixedUniform.uniform_mixed_ratio ha hb s r hrate (sqrt_ratio ha0 hb ha2) M M W (ε/2) hW hM hM (by positivity)
  filter_upwards [hT,hD,H1.eventually (Iio_mem_nhds hη4),H2.eventually (Iio_mem_nhds hη4),eventually_gt_atTop (0:ℕ)] with n hT hD H1 H2 hn
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | radius p e s n w≤δ}
  let C := {w | ∃ v : F,‖v‖≤M ∧
      ε/2≤|contrast (fun i : Fin n ↦ s.obs i w) (nuisance p e n v 0) (nuisance p e n v 1) 0 0-
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0-⟪regularScore p e s n w,v⟫+
        ⟪op (freeInfo p e) v,v⟫/2|}
  let D := {w | ∃ u U Y : ℝ, |u|≤M/r n ∧
      |U-p 0|≤M/sqrt (n:ℝ) ∧ |Y-p 1|≤M/sqrt (n:ℝ) ∧
      (∀ i : Fin n, s.obs i w/W≤s.obs i w+u) ∧
      ε/2≤|contrast (fun i : Fin n ↦ s.obs i w) U Y u 0 -
        contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) u 0 -
        (contrast (fun i : Fin n ↦ s.obs i w) U Y 0 0 -
         contrast (fun i : Fin n ↦ s.obs i w) (p 0) (p 1) 0 0)|}
  have hr : 0<r n := Edge.scale_pos (NSBetaEdge.edge ha0 hb).1 hn
  have hsub : {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      ε≤|jointContrast p e s n w z-separated p e s n w z|}⊆((A∪B)∪C)∪D := by
    rintro w ⟨z,hz,herr⟩
    by_contra hbad
    have hO : ‖oracle p e s n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
    have hrad : δ<radius p e s n w := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inr h)))
    have hnorm : ‖z‖≤M := by
      have h := norm_add_le (z-oracle p e s n w) (oracle p e s n w)
      rw [sub_add_cancel] at h
      have hh : ‖z-oracle p e s n w‖≤1 := (by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hz : ‖z-oracle p e s n w‖≤radius p e s n w).trans (radius_le_one p e s n w)
      dsimp [M]; linarith
    have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hnorm)
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hnorm)
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    let q := nuisance p e n z.2
    let u := z.1/r n
    have hu : |u|≤M/r n := by unfold u; rw [abs_div,abs_of_pos hr]; gcongr
    have hcoord (i : Fin 2) : |q i-p i|≤M/sqrt (n:ℝ) :=
      (nuisance_norm (p:=p) e hn z.2 i).trans (div_le_div_of_nonneg_right hz2 (sqrt_nonneg _))
    have hF := window_feasible hn hr (hδ.trans hrad) hz
    have hratio (i : Fin n) : d i/W≤d i+u := by
      have hh : δ/r n≤d i+u := by
        apply (div_le_iff₀ hr).mpr
        have H := hF.2 i
        dsimp [d,u]
        rw [add_mul,div_mul_cancel₀ _ hr.ne']
        linarith
      have h1 : (M/δ)*(d i+u)≥M/r n := by
        have H := mul_le_mul_of_nonneg_left hh (div_nonneg hM.le hδ.le)
        have he : M/δ*(δ/r n)=M/r n := by field_simp [hδ.ne',hr.ne']
        rwa [he] at H
      apply (div_le_iff₀ (zero_lt_one.trans_le hW)).mpr
      unfold W
      nlinarith [neg_abs_le u]
    have hC : |contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0-
      ⟪regularScore p e s n w,z.2⟫+⟪op (freeInfo p e) z.2,z.2⟫/2|<ε/2 :=
      lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨z.2,hz2,h⟩))
    have hD : |contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) u 0-
       (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0)|<ε/2 :=
      lt_of_not_ge fun h ↦ hbad (Or.inr ⟨u,q 0,q 1,hu,hcoord 0,hcoord 1,hratio,h⟩)
    have he : jointContrast p e s n w z-separated p e s n w z =
      (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0-
      ⟪regularScore p e s n w,z.2⟫+⟪op (freeInfo p e) z.2,z.2⟫/2)+
      (contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) u 0-
       (contrast d (q 0) (q 1) 0 0-contrast d (p 0) (p 1) 0 0)) := by
      unfold jointContrast separated
      dsimp only
      change contrast d (q 0) (q 1) u 0-contrast d (p 0) (p 1) 0 0-_=_
      ring
    rw [he] at herr
    linarith [herr.trans (abs_add_le _ _)]
  have hP := (measure_mono (μ:=P) hsub).trans ((measure_union_le _ _).trans
    (add_le_add ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl))
  have hsum : η/4+η/4+η/4+η/4=η := by
    rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
    norm_num
    rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
  exact hP.trans_lt (hsum ▸ ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hT hD) H1) H2)


/-- Scaled endpoint log-likelihood derivative. -/
theorem endpoint_deriv {n : ℕ} (d : Fin n→ℝ) (a b : ℝ) {r v : ℝ} (hr : 0<r)
    (hgap : ∀ i,0<r*d i+v) (hW : 0<r+v) :
    HasDerivAt (fun v ↦ contrast d a b (v/r) 0) (score a b r d v) v := by
  have hg (i : Fin n) : 0<d i+v/r := by
    have H := div_pos (hgap i) hr
    rw [add_div,mul_div_cancel_left₀ _ hr.ne'] at H
    exact H
  have hw : 0<1+v/r := by
    have H := div_pos hW hr
    rwa [add_div,div_self hr.ne'] at H
  have hD : HasDerivAt (fun v : ℝ ↦ v/r) (r⁻¹) v := by
    simpa [div_eq_mul_inv] using (hasDerivAt_id v).div_const r
  have hL := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
    (fun i _ ↦ ((hD.const_add (d i)).log (hg i).ne'))
  have hR := (hD.const_add 1).log hw.ne'
  have H := (((hL.const_mul (a-1)).add_const ((b-1)*(∑ i,log (1-d i)))).sub
    (hR.const_mul ((n:ℝ)*(a+b-1)))).sub_const ((n:ℝ)*Beta.logPartition (a,b))
  convert H using 1
  · funext x
    simp [contrast]
  · have he (i : Fin n) : r⁻¹/(d i+v/r)=(r*d i+v)⁻¹ := by
      rw [show d i+v/r=(r*d i+v)/r by field_simp [hr.ne']]
      field_simp [(hgap i).ne',hr.ne']
    have hE : r⁻¹/(1+v/r)=(r+v)⁻¹ := by
      rw [show 1+v/r=(r+v)/r by field_simp [hr.ne']]
      field_simp [hW.ne',hr.ne']
    change score a b r d v = (a-1)*(∑ i,r⁻¹/(d i+v/r))-(n:ℝ)*(a+b-1)*(r⁻¹/(1+v/r))
    simp_rw [he]
    rw [hE]
    unfold score
    ring

theorem score_deriv {n : ℕ} (d : Fin n→ℝ) (a b r : ℝ) {v : ℝ}
    (hgap : ∀ i,0<r*d i+v) (hW : 0<r+v) :
    HasDerivAt (score a b r d)
      (-(a-1)*(∑ i,(r*d i+v)⁻¹^2)+(a+b-1)*(n:ℝ)*(r+v)⁻¹^2) v := by
  have hL := HasDerivAt.fun_sum (u:=(Finset.univ : Finset (Fin n)))
    (fun i _ ↦ ((hasDerivAt_id v).const_add (r*d i)).inv (hgap i).ne')
  have hR := ((hasDerivAt_id v).const_add r).inv hW.ne'
  have H := (hL.const_mul (a-1)).sub (hR.const_mul ((a+b-1)*(n:ℝ)))
  convert H using 1
  · funext t; simp [score,div_eq_mul_inv]
  · simp only [id_eq,neg_div,one_div,← inv_pow,Finset.sum_neg_distrib]
    ring

theorem endpoint_gap {n : ℕ} (d : Fin n→ℝ) {a b r t u κ : ℝ} (hr : 0<r)
    (ht : ∀ i,0<r*d i+t) (hu : ∀ i,0<r*d i+u) (hWt : 0<r+t) (hWu : 0<r+u)
    (hroot : score a b r d t=0)
    (hcurv : ∀ v∈uIcc t u,deriv (score a b r d) v≤ -κ) :
    κ*(u-t)^2/2≤contrast d a b (t/r) 0-contrast d a b (u/r) 0 := by
  let x (v : ℝ) := t+v*(u-t)
  let f (v : ℝ) := contrast d a b (x v/r) 0
  let g (v : ℝ) := (u-t)*score a b r d (x v)
  let h (v : ℝ) := (u-t)^2*deriv (score a b r d) (x v)
  have hx (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : x v∈uIcc t u := by
    rw [uIcc]
    constructor <;> dsimp [x]
    · by_cases H : t≤u
      · rw [min_eq_left H]; nlinarith [mul_nonneg hv.1 (sub_nonneg.mpr H)]
      · rw [min_eq_right (le_of_not_ge H)]
        nlinarith [mul_nonneg (sub_nonneg.mpr hv.2) (sub_nonneg.mpr (le_of_not_ge H))]
    · by_cases H : t≤u
      · rw [max_eq_right H]; nlinarith [mul_nonneg (sub_nonneg.mpr hv.2) (sub_nonneg.mpr H)]
      · rw [max_eq_left (le_of_not_ge H)]
        nlinarith [mul_nonneg hv.1 (sub_nonneg.mpr (le_of_not_ge H))]
  have hpos (v : ℝ) (hv : v∈Icc (0:ℝ) 1) (i : Fin n) : 0<r*d i+x v := by
    have hh := (hx v hv).1
    rcases min_choice t u with h|h
    · rw [h] at hh; linarith [ht i]
    · rw [h] at hh; linarith [hu i]
  have hW (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : 0<r+x v := by
    have hh := (hx v hv).1
    rcases min_choice t u with h|h
    · rw [h] at hh; linarith
    · rw [h] at hh; linarith
  have hDx (v : ℝ) : HasDerivAt x (u-t) v := by
    simpa [x] using ((hasDerivAt_id v).mul_const (u-t)).const_add t
  have hF (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : HasDerivAt f (g v) v := by
    have H := (endpoint_deriv d a b hr (hpos v hv) (hW v hv)).comp v (hDx v)
    simpa [f,g,Function.comp_def,mul_comm] using H
  have hG (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : HasDerivAt g (h v) v := by
    have hD := (score_deriv d a b r (hpos v hv) (hW v hv)).differentiableAt.hasDerivAt
    have H := (hD.comp v (hDx v)).const_mul (u-t)
    convert H using 1
    · rfl
    · unfold h; ring
  have hbound (v : ℝ) (hv : v∈Icc (0:ℝ) 1) : h v≤ -(κ*(u-t)^2) := by
    unfold h
    have H := mul_le_mul_of_nonneg_left (hcurv (x v) (hx v hv)) (sq_nonneg (u-t))
    linarith
  have H := ParetoClanFractionalJoint.quadratic_drop hF hG hbound (show g 0=0 by simp [g,x,hroot])
  simpa [f,x] using H


set_option maxHeartbeats 800000 in
theorem separated_gap_probability {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) (η : ℝ≥0∞) (hη : 0<η) :
    ∃ κ>0,∀ᶠ n in atTop,P {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      separated p e s n w (oracle p e s n w)-separated p e s n w z<κ*‖z-oracle p e s n w‖^2}<η := by
  have ha0 : 0<p 0 := zero_lt_one.trans ha
  let := isProbabilityMeasureBeta ha0 hb
  let := Endpoint.poissonLaw_probability (p 0)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 0)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 0)))
  by_cases ht : η=∞
  · exact ⟨1,one_pos,Eventually.of_forall fun n ↦ by rw [ht]; exact measure_lt_top _ _⟩
  let he := (NSBetaEdge.edge ha0 hb).1
  let r := rate (p 0) (p 1)
  let a := p 0-1
  have ha' : 0<a := sub_pos.mpr ha
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hηr : 0<(η/4).toReal := ENNReal.toReal_pos hη4.ne' (ENNReal.div_ne_top ht (by norm_num))
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit ha ha2 hb s e) (η/4) hη4
  obtain ⟨δ,hδ,hRad⟩ := radius_probability ha ha2 hb s e (η/4) hη4
  have hmin : Tendsto (fun m : ℕ ↦ exp (-((m:ℝ)^(p 0)))) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
      ((tendsto_rpow_atTop ha0).comp tendsto_natCast_atTop_atTop))
  obtain ⟨m,hm,hm'⟩ := ((eventually_gt_atTop (0:ℕ)).and (hmin.eventually (Iio_mem_nhds hηr))).exists
  let M := (m:ℝ)
  have hM : 0<M := Nat.cast_pos.mpr hm
  let D := M+R+1
  have hD : 0<D := by dsimp [D]; linarith
  let κe := a/(2*D^2)
  have hκe : 0<κe := by dsimp [κe]; positivity
  let I := freeInfo p e
  let J := op I
  have hI := (freeMoments ha0 hb s e).posDef
  let H := Face.matrixInformation hI
  let κ := min κe H.curvature/2
  have hκ : 0<κ := half_pos (lt_min hκe H.positive)
  refine ⟨κ,hκ,?_⟩
  have hminlaw := ParetoClanEdge.minimum_survival he s M hM
  have hMlim : ∀ᶠ n in atTop,P {w | ∀ i : Fin n,M/r n<s.obs i w}<η/4 := by
    filter_upwards [hminlaw.eventually (Iio_mem_nhds (show exp (-M^(p 0))<(η/4).toReal from hm'))] with n hn
    apply (ENNReal.toReal_lt_toReal (measure_ne_top P _) (ENNReal.div_ne_top ht (by norm_num))).mp
    change P.real {w | ∀ i : Fin n,M/r n<s.obs i w}<(η/4).toReal
    have hEq : {w | ∀ i : Fin n,M/r n<s.obs i w}={w | ∀ i<n,M/r n<s.obs i w} := by
      ext w
      exact ⟨fun h i hi ↦ h ⟨i,hi⟩,fun h i ↦ h i i.isLt⟩
    rw [hEq]
    exact hn
  have hsmall := (NSBetaEdge.rate_negligible he ha2).const_mul (4*(p 0+p 1-1))
  rw [mul_zero] at hsmall
  filter_upwards [hT,hMlim,hRad,hsmall.eventually (Iio_mem_nhds hκe),
    (Edge.scale_tendsto he).eventually (eventually_gt_atTop (2*(R+1))),eventually_gt_atTop (0:ℕ)] with n hT hMlim hRad hsmall hrn hn
  have hr : 0<r n := Edge.scale_pos he hn
  let A := {w | R<‖oracle p e s n w‖}
  let B := {w | ∀ i : Fin n,M/r n<s.obs i w}
  let C := {w | radius p e s n w≤δ}
  have hsub : {w | ∃ z∈Metric.closedBall (oracle p e s n w) (radius p e s n w),
      separated p e s n w (oracle p e s n w)-separated p e s n w z<κ*‖z-oracle p e s n w‖^2} ≤ᵐ[P] (A∪B)∪C := by
    filter_upwards [NSBetaEdge.sample_lt_one s] with w hlt
    rintro ⟨z,hz,hbad⟩
    by_contra hb'
    let o := oracle p e s n w
    let rad := radius p e s n w
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    have ho : ‖o‖≤R := le_of_not_gt fun h ↦ hb' (Or.inl (Or.inl h))
    have hrad : δ<rad := lt_of_not_ge fun h ↦ hb' (Or.inr h)
    obtain ⟨j,hj⟩ : ∃ j : Fin n,d j≤M/r n := by
      by_contra! h
      exact hb' (Or.inl (Or.inr h))
    have hj' : r n*d j≤M := by
      have hh := (le_div_iff₀ hr).mp hj
      linarith
    have hroot : (∀ i,0<r n*d i+o.1) ∧ 0<r n+o.1 ∧ score (p 0) (p 1) (r n) d o.1=0 :=
      widthFit_root hn ha hb hr d (fun i ↦ hlt i)
    have hF := window_feasible hn hr (hδ.trans hrad) hz
    have ho1 : |o.1|≤R := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using ho)
    have hz1 : |z.1-o.1|≤rad := (le_max_left _ _).trans (by simpa [Metric.mem_closedBall,dist_eq_norm,Prod.norm_def,Real.norm_eq_abs] using hz)
    have hU : |z.1|≤R+1 := by
      have hh := abs_add_le (z.1-o.1) o.1
      rw [sub_add_cancel] at hh
      linarith [radius_le_one p e s n w]
    have hcurv (v : ℝ) (hv : v∈uIcc o.1 z.1) :
        deriv (score (p 0) (p 1) (r n) d) v≤ -κe := by
      have hpos (i : Fin n) : 0<r n*d i+v := by
        have hh := hv.1
        rcases min_choice o.1 z.1 with h|h
        · rw [h] at hh; linarith [hroot.1 i]
        · rw [h] at hh; linarith [hF.2 i]
      have hvmax : v≤R+1 := hv.2.trans (max_le (by linarith [le_abs_self o.1]) (by linarith [le_abs_self z.1]))
      have hvmin : -(R+1)≤v := (le_min (by linarith [neg_abs_le o.1]) (by linarith [neg_abs_le z.1])).trans hv.1
      have hvW : r n/2<r n+v := by linarith [show 2*(R+1)<r n from hrn]
      have hW : 0<r n+v := by linarith
      have hJ : r n*d j+v≤D := by dsimp [D]; linarith
      have hInv := inv_anti₀ (hpos j) hJ
      have hInv2 := pow_le_pow_left₀ (inv_nonneg.mpr hD.le) hInv 2
      have hsum : (r n*d j+v)⁻¹^2≤∑ i : Fin n,(r n*d i+v)⁻¹^2 :=
        Finset.single_le_sum (f:=fun i : Fin n ↦ (r n*d i+v)⁻¹^2) (fun _ _ ↦ sq_nonneg _) (Finset.mem_univ j)
      have hWInv : (r n+v)⁻¹≤2/r n := by
        have hh := inv_anti₀ (half_pos hr) hvW.le
        simpa [inv_div,one_div] using hh
      have hwidth := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (inv_nonneg.mpr hW.le) hWInv 2)
        (mul_nonneg (by linarith : 0≤p 0+p 1-1) (Nat.cast_nonneg n))
      have hE : (p 0+p 1-1)*(n:ℝ)*(2/r n)^2 =4*(p 0+p 1-1)*((n:ℝ)/(r n)^2) := by ring
      rw [hE] at hwidth
      have hMult := mul_le_mul_of_nonneg_left (hInv2.trans hsum) ha'.le
      have hκeq : a*D⁻¹^2=2*κe := by unfold κe; field_simp [hD.ne']
      rw [hκeq] at hMult
      rw [(score_deriv d (p 0) (p 1) (r n) hpos hW).deriv]
      change 4*(p 0+p 1-1)*((n:ℝ)/(r n)^2)<κe at hsmall
      change a*(∑ i : Fin n,(r n*d i+v)⁻¹^2)≥2*κe at hMult
      nlinarith
    have heGap := endpoint_gap d hr hroot.1 (fun i ↦ (hδ.trans hrad).trans_le (hF.2 i)) hroot.2.1
      ((hδ.trans hrad).trans_le hF.1) hroot.2.2 hcurv
    have hB : J o.2=regularScore p e s n w := by
      have he : o.2=op I⁻¹ (regularScore p e s n w) := by
        unfold o oracle regularScore influence normalizedScore
        rw [map_smul,map_sum]
      rw [he]
      change op I (op I⁻¹ (regularScore p e s n w))=_
      rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
      rfl
    have hreg := quadratic_growth J H.symmetric H.lower hB z.2
    have hQ : separated p e s n w o-separated p e s n w z≥
        κe*(z.1-o.1)^2/2+H.curvature/2*‖z.2-o.2‖^2 := by
      unfold separated
      dsimp only
      change contrast d (p 0) (p 1) (o.1/r n) 0-contrast d (p 0) (p 1) 0 0+
        ⟪regularScore p e s n w,o.2⟫-⟪J o.2,o.2⟫/2-
        (contrast d (p 0) (p 1) (z.1/r n) 0-contrast d (p 0) (p 1) 0 0+
        ⟪regularScore p e s n w,z.2⟫-⟪J z.2,z.2⟫/2)≥_
      linarith
    have hκ1 : κ≤κe/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
    have hκ2 : κ≤H.curvature/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
    change separated p e s n w o-separated p e s n w z<κ*‖z-o‖^2 at hbad
    rw [Prod.norm_def,Prod.fst_sub,Prod.snd_sub] at hbad
    by_cases hh : ‖z.1-o.1‖≤‖z.2-o.2‖
    · rw [max_eq_right hh] at hbad
      nlinarith [mul_le_mul_of_nonneg_right hκ2 (sq_nonneg ‖z.2-o.2‖),mul_nonneg hκe.le (sq_nonneg (z.1-o.1))]
    · rw [max_eq_left (le_of_not_ge hh),Real.norm_eq_abs,sq_abs] at hbad
      nlinarith [mul_le_mul_of_nonneg_right hκ1 (sq_nonneg (z.1-o.1)),mul_nonneg H.positive.le (sq_nonneg ‖z.2-o.2‖)]
  have hP := (measure_mono_ae (μ:=P) hsub).trans ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  have hS4 : η/4+η/4+η/4+η/4=η := by
    rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
    norm_num
    rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
  have hS : η/4+η/4+η/4≤η := (le_self_add : η/4+η/4+η/4≤η/4+η/4+η/4+η/4).trans_eq hS4
  exact hP.trans_lt ((ENNReal.add_lt_add (ENNReal.add_lt_add hT hMlim) hRad).trans_le hS)

end Asymptotics.NSBetaFractionalJoint
