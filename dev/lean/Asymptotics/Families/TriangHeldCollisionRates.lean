module
public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TriangHeldFaceLeftRates
import all Asymptotics.Families.TriangHeldInterior
import all Asymptotics.Endpoint.TriangFaceRates
import all Asymptotics.Families.TriangHeldFaceLeftRates
import all Asymptotics.Families.TriangHeldFaceConfinement
import all Asymptotics.Endpoint.TriangFace
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.Triang

open Edge.Gaussian (fixed_curvature_cutoff two_scale_inverse_change secant_square_bound inverse_linearization_point)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def HeldCollisionFits {a b : ℝ} (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω∈FaceRightHeldDomain b ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceRightHeldDomain b) (m.estimate n ω)

theorem heldCollision_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldCollisionFits s m) : Consistent P m.estimate (a,b,b) := by
  apply heldFace_consistency hab s m
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  have hh : m.estimate n ω ∈ domain ∧ (m.estimate n ω).2.1=b := h.1
  exact ⟨hh.1,h.2 (show (a,b,b) ∈ FaceRightHeldDomain b from by change (a,b,b) ∈ domain ∧ b=b; exact ⟨⟨hab,hab.le,le_rfl⟩,rfl⟩)⟩

theorem heldCollision_mode_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldCollisionFits s m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2.2-b)) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let ε := 1/(100*d)
  have hε : 0<ε := by positivity
  let q : ℝ := 101/100
  have hq : 1<q := by norm_num [q]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  let F := (2/d/ε^2)*(1-q⁻¹)⁻¹
  have ht : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (F/M)) atTop (𝓝 0) := by
    have ht' := tendsto_inv_atTop_zero.const_mul F
    simpa [div_eq_mul_inv] using ENNReal.tendsto_ofReal ht'
  obtain ⟨M,hM,hMη⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη2))).exists
  let R := M+2*d
  have hR : 0<R := by dsimp [R]; positivity
  refine ⟨R,hR.le,?_⟩
  have hc := heldCollision_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hbad := (hc (d/100) (by positivity)).eventually (Iio_mem_nhds hη2)
  filter_upwards [hbad,eventually_gt_atTop (0:ℕ),hm] with n hbad' hn hfitn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let G : Set Ω := {ω | ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j}
  let Cbad : Set Ω := {ω | d/100 ≤ dist (m.estimate n ω) (a,b,b)}
  have hG : P Gᶜ < η/2 := by
    have hg := face_tail_grid hab s hn hM hε hq
    change P Gᶜ ≤ _ at hg
    refine hg.trans_lt ?_
    convert hMη using 1
    congr 1
    dsimp [F]
    ring
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  have hsub : {ω | R < ‖(n:ℝ)*((m.estimate n ω).2.2-b)‖} ≤ᵐ[P] Gᶜ ∪ Cbad := by
    filter_upwards [hfitn,hsupp,face_sample_no_ties hab s] with ω hfit hx hinj
    intro hω
    by_contra hnot
    have hgrid : ω∈G := by
      by_contra h; exact hnot (Or.inl h)
    have hdist : dist (m.estimate n ω) (a,b,b)<d/100 :=
      lt_of_not_ge (fun h ↦ hnot (Or.inr h))
    let A := (m.estimate n ω).1
    let C := (m.estimate n ω).2.2
    have hheld : m.estimate n ω ∈ domain ∧ (m.estimate n ω).2.1=b := hfit.1
    have he : m.estimate n ω=(A,b,C) := Prod.ext rfl (Prod.ext hheld.2 rfl)
    have hdom := hheld.1
    rw [he] at hdom
    have hCb : C≤b := hdom.2.2
    rw [he,Prod.dist_eq,Prod.dist_eq,dist_self,Real.dist_eq,Real.dist_eq] at hdist
    have hAnear : |A-a|<d/100 := (le_max_left _ _).trans_lt hdist
    have hCnear : |C-b|<d/100 := ((le_max_right _ _).trans (le_max_right _ _)).trans_lt hdist
    have hCgt : A<C := by dsimp [d] at *; linarith [(abs_lt.mp hCnear).1,(abs_lt.mp hAnear).2]
    change R<‖(n:ℝ)*(C-b)‖ at hω
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos hn',abs_of_nonpos (sub_nonpos.mpr hCb)] at hω
    have hbig : R<(n:ℝ)*(b-C) := by linarith only [hω]
    have hClt : C<b := by
      by_contra! h; have he : C=b := le_antisymm hCb h
      rw [he,sub_self,mul_zero] at hbig
      exact hR.not_gt hbig
    have ht : M/(n:ℝ)≤b-C := by
      apply (div_le_iff₀ hn').mpr
      dsimp [R] at hbig
      nlinarith only [hbig,hd]
    have htw : b-C≤d/100 := by linarith [(abs_lt.mp hCnear).1]
    have hg := face_tail_grid_interpolate hab s hn ω hM (fun j ↦ hgrid j) ht htw
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    have hmax : ∀ t∈Ioo A b, likelihood x (A,b,t) ≤ likelihood x (A,b,C) := by
      intro t ht
      rw [← he]
      exact hfit.2 (show (A,b,t) ∈ FaceRightHeldDomain b from by change (A,b,t) ∈ domain ∧ b=b; exact ⟨⟨ht.1.trans ht.2,ht.1.le,ht.2.le⟩,rfl⟩)
    have htrue : 0<likelihood x (a,b,b) := Finset.prod_pos fun i _ ↦
      domain_density_positive (q:=(a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood x (A,b,C) := by
      rw [← he]
      exact htrue.trans_le (hfit.2 (show (a,b,b) ∈ FaceRightHeldDomain b from by change (a,b,b) ∈ domain ∧ b=b; exact ⟨⟨hab,hab.le,le_rfl⟩,rfl⟩))
    have hbr := heldEndpoints_count_bracket hn hCgt hClt x
      (fun i ↦ ⟨(feasible_left_strict hCgt hCb hpos i).1,(hx i).2⟩)
      (fun i j hij ↦ Fin.ext (hinj hij)) hmax
    have hcount : countSet s (Ioi (b-(b-C))) n ω =
        ∑ i : Fin n, if C<x i then (1:ℝ) else 0 := by
      unfold countSet
      rw [← Fin.sum_univ_eq_sum_range (fun i ↦ (Ioi (b-(b-C))).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      simp [x,Set.indicator_apply]
    rw [hcount] at hg
    have hwidth : (99/100:ℝ)*d ≤ b-A := by dsimp [d] at *; linarith [(abs_lt.mp hAnear).2]
    have hwd : 0<b-A := sub_pos.mpr (hCgt.trans hClt)
    have hratio : (n:ℝ)*(b-C)/(b-A) ≤ (105/100:ℝ)*(n:ℝ)*(b-C)/d := by
      apply (div_le_iff₀ hwd).mpr
      rw [div_mul_eq_mul_div]
      apply (le_div_iff₀ hd).mpr
      have h := mul_le_mul_of_nonneg_left hwidth (show 0≤(n:ℝ)*(b-C) by exact mul_nonneg hn'.le (sub_nonneg.mpr hCb))
      nlinarith only [h,show 0≤(n:ℝ)*(b-C)*(b-A) by exact mul_nonneg (mul_nonneg hn'.le (sub_nonneg.mpr hCb)) hwd.le]
    have hsmall : (90/100:ℝ)*(n:ℝ)*(b-C)/d≤1 := by
      dsimp [d] at hratio ⊢
      have hg1 := hg.1
      rw [show (195/100:ℝ)*(n:ℝ)*(b-C)/(b-a) = (195/100:ℝ)*((n:ℝ)*(b-C)/(b-a)) by ring] at hg1
      rw [show (105/100:ℝ)*(n:ℝ)*(b-C)/(b-a) = (105/100:ℝ)*((n:ℝ)*(b-C)/(b-a)) by ring] at hratio
      rw [show (90/100:ℝ)*(n:ℝ)*(b-C)/(b-a) = (90/100:ℝ)*((n:ℝ)*(b-C)/(b-a)) by ring]
      linarith only [hg1,(abs_le.mp hbr).2,hratio]
    have hu := (div_le_iff₀ hd).mp hsmall
    dsimp [R] at hbig
    nlinarith only [hu,hbig,hM,hd]
  exact (measure_mono_ae hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hG hbad'))

theorem heldCollision_boundary_score {n : ℕ} {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : ∀ t<b, likelihood x (t,b,b) ≤ likelihood x (a,b,b)) :
    (∑ i,leftRem (a,b,b) (x i))=∑ i,(x i-a)⁻¹ := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (t,b,b) (x i))
  have hD₁ (i : Fin n) : HasDerivAt (fun t ↦ Real.log (density (t,b,b) (x i)))
      (2/(b-a)-(x i-a)⁻¹) a := by
    have h1 := ((hasDerivAt_const a b).sub (hasDerivAt_id a)).log (sub_ne_zero.mpr hab.ne')
    have h2 := ((hasDerivAt_const a (x i)).sub (hasDerivAt_id a)).log (sub_ne_zero.mpr (hx i).1.ne')
    have h := (((hasDerivAt_const a (Real.log 2)).sub (h1.const_mul 2)).add h2)
    have h' : HasDerivAt (fun t : ℝ ↦ Real.log 2-2*Real.log (b-t)+Real.log (x i-t))
      (2/(b-a)-(x i-a)⁻¹) a := by
      convert h using 1
      · rfl
      · simp [div_eq_mul_inv]; ring
    apply h'.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hab,Iio_mem_nhds (hx i).1] with t ht htx
    rw [collision_right_density ht htx.le (hx i).2,
      Real.log_mul (div_ne_zero (by norm_num) (pow_ne_zero _ (sub_ne_zero.mpr ht.ne')))
        (sub_ne_zero.mpr htx.ne'),
      Real.log_div (by norm_num) (pow_ne_zero _ (sub_ne_zero.mpr ht.ne')),
      Real.log_pow]
    ring
  have hD : HasDerivAt f (∑ i, (2/(b-a)-(x i-a)⁻¹)) a := by
    convert HasDerivAt.sum (u := Finset.univ) (fun i _ ↦ hD₁ i) using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f a := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 a, ∀ i : Fin n, t<x i :=
      eventually_all.mpr fun i ↦ Iio_mem_nhds (hx i).1
    filter_upwards [Iio_mem_nhds hab,hnear] with t ht htx
    have hcmp := hm t ht
    have hp (i : Fin n) : 0<density (t,b,b) (x i) := by
      rw [collision_right_density ht (htx i).le (hx i).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr ht))) (sub_pos.mpr (htx i))
    have hq (i : Fin n) : 0<density (a,b,b) (x i) := by
      rw [collision_right_density hab (hx i).1.le (hx i).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))) (sub_pos.mpr (hx i).1)
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hp i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hp i).ne'),Real.log_prod (fun i _ ↦ (hq i).ne')] at hlog
    exact hlog
  have h := hloc.hasDerivAt_eq_zero hD
  rw [Finset.sum_sub_distrib,sub_eq_zero] at h
  rw [←h]
  apply Finset.sum_congr rfl
  intro i _
  rw [leftRem_max,max_eq_right (hx i).2]
  change (b-a)⁻¹+(b-a)⁻¹=2/(b-a)
  ring

theorem heldCollision_fit_equation {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    {n : ℕ} (hm : ∀ᵐ ω ∂P, m.estimate n ω∈FaceRightHeldDomain b ∧
      IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceRightHeldDomain b) (m.estimate n ω)) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 → q.2.2≤q.2.1 ∧
      (∀ i∈Finset.range n,a<s.obs i ω ∧ s.obs i ω<b ∧ q.1<s.obs i ω) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        ∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹ := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hm,hsupp] with ω hf hx
  let q := m.estimate n ω
  dsimp only
  intro hq
  have hheld : q∈domain ∧ q.2.1=b := hf.1
  have hd := hheld.1.2.2
  have ht : 0<likelihood (fun i : Fin n ↦ s.obs i ω) (a,b,b) := by
    unfold likelihood
    exact Finset.prod_pos fun i _ ↦ domain_density_positive (q := (a,b,b))
      ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
  have hpos : 0<likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    ht.trans_le (hf.2 (show (a,b,b)∈FaceRightHeldDomain b from ⟨⟨hab,hab.le,le_rfl⟩,rfl⟩))
  have hfeas := feasible_left_strict hq hd hpos
  have hh : (∑ i : Fin n,leftRem q (s.obs i ω)) =
      ∑ i : Fin n,(s.obs i ω-q.1)⁻¹ := by
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    have hcmp : ∀ t<q.2.2, likelihood x (t,q.2.1,q.2.2) ≤ likelihood x q := by
      intro t ht
      exact hf.2 (show (t,q.2.1,q.2.2)∈FaceRightHeldDomain b from
        ⟨⟨ht.trans_le hd,ht.le,hd⟩,hheld.2⟩)
    have hx' (i : Fin n) : q.1<x i ∧ x i<q.2.1 := ⟨(hfeas i).1,by rw [hheld.2]; exact (hx i).2⟩
    rcases hd.eq_or_lt with he|he
    · have hqeq : (q.1,q.2.1,q.2.1)=q := Prod.ext rfl (Prod.ext rfl he.symm)
      have h := heldCollision_boundary_score (hq.trans_le hd) x
        (fun i ↦ ⟨(hx' i).1,(hx' i).2.le⟩)
        (fun t ht ↦ by have h := hcmp t (by rw [he]; exact ht); rw [he] at h; rw [hqeq]; exact h)
      rw [hqeq] at h
      exact h
    · exact heldInterior_left_score_zero hq he x hx' hcmp
  change (∑ i : Fin n,leftRem q (s.obs i ω)) = ∑ i : Fin n,(s.obs i ω-q.1)⁻¹ at hh
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ leftRem q (s.obs i ω)),
    Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω-q.1)⁻¹)] at hh
  exact ⟨hd,fun i hi ↦ ⟨(hx i).1,(hx i).2,(hfeas ⟨i,Finset.mem_range.mp hi⟩).1⟩,hh⟩

theorem heldCollision_right_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : HeldCollisionFits s m) :
    BoundedInProbability P (fun n ω ↦ ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))) := by
  intro η hη
  obtain ⟨R,hR,hRT⟩ := heldCollision_mode_tight hab s m hm η hη
  refine ⟨R,hR,?_⟩
  filter_upwards [hRT,hm] with n hn hnfit
  apply (measure_mono_ae ?_).trans_lt hn
  filter_upwards [hnfit] with ω hw
  have h : (m.estimate n ω).2.1=b := hw.1.2
  simp [h,Prod.norm_def,not_lt.mpr hR]

theorem heldCollision_left_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    BoundedInProbability P (fun n ω ↦ rate n*((m.estimate n ω).1-a)) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let κ := 1/d^2
  have hκ : 0<κ := by positivity
  let δ := d/4
  have hδ : 0<δ := by positivity
  let J := 2/δ^2+1
  have hJ : 0<J := by positivity
  let r := rate
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  obtain ⟨δa,hδa,hfixed⟩ := fixed_curvature_cutoff (collision_right_edge hd)
    (collision_right_edgeDensity hd) (leftSample s) J hJ
  let ρ := min δ δa
  have hρ : 0<ρ := lt_min hδ hδa
  have hρδ := min_le_left δ δa
  have hρa := min_le_right δ δa
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  have hS : BoundedInProbability P S := boundedInProbability_of_limit (collision_right_critical_score hab s 0)
  have hRight := heldCollision_right_tight hab s m hm
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨V,hV,hVT⟩ := hS ((η/2)/2) hη4
  obtain ⟨U,hU,hUT⟩ := hRight ((η/2)/2) hη4
  let K := (V+4*U/δ^2+1)/(κ/8)
  have hK : 0<K := by positivity
  refine ⟨K,hK.le,?_⟩
  let Near n := {ω | ρ≤dist (m.estimate n ω) (a,b,b)}
  let Fixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δa (s.obs i ω-a))^2)<4*J*(n:ℝ)}
  let Crit n := {ω | (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2}
  let Clear n := {ω | ∃ i : Fin n,s.obs i ω-a≤K/r n}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp (heldCollision_consistency hab s m hm)) ρ hρ
  have hnFixed : Tendsto (fun n ↦ P (Fixed n)) atTop (𝓝 0) := hfixed
  have hnCrit : Tendsto (fun n ↦ P (Crit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (collision_right_square_lln hab s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  have hnClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance (collision_right_edge hd) (leftSample s) K hK)
  let Bad n := Near n ∪ (Fixed n ∪ (Crit n ∪ Clear n))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnFixed (vanishing_union hnCrit hnClear))
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_ge_atTop (2:ℕ),hVT,hUT,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (max 1 (8*J/κ))),hm] with n hn hVtail hUtail hbad hlogn hfitn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn'.le (by linarith))
  have hr1 : 1≤r n := by
    have hnn : (1:ℝ)≤(n:ℝ) := by exact_mod_cast (show 1≤n by omega)
    nlinarith [mul_le_mul hnn hlog1.le (by norm_num : 0≤(1:ℝ)) hn'.le]
  let Sbad := {ω | V<‖S n ω‖}
  let Ubad := {ω | U<‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | K<‖r n*((m.estimate n ω).1-a)‖} ≤ᵐ[P] (Sbad∪Ubad)∪Bad n := by
    filter_upwards [heldCollision_fit_equation hab s m hfitn] with ω hEq
    intro hfail
    by_contra hnot
    have hnS : ω∉Sbad ∧ ω∉Ubad ∧ ω∉Bad n := by simpa only [mem_union,not_or,and_assoc] using hnot
    have hgood : ω∉Near n ∧ ω∉Fixed n ∧ ω∉Crit n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or] using hnS.2.2
    let q := m.estimate n ω
    have hnear : dist q (a,b,b)<ρ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<ρ ∧ |q.2.1-b|<ρ ∧ |q.2.2-b|<ρ at hnear
    have hna := abs_lt.mp hnear.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap : δ≤q.2.2-q.1 := by dsimp [δ,d] at *; linarith
    have hq : q.1<q.2.2 := sub_pos.mp (hδ.trans_le hgap)
    have heq := hEq hq
    have hright : |(n:ℝ)*(q.2.1-b)|≤U ∧ |(n:ℝ)*(q.2.2-b)|≤U := by
      have hh : ‖((n:ℝ)*(q.2.1-b),(n:ℝ)*(q.2.2-b))‖≤U := le_of_not_gt hnS.2.1
      simpa only [Prod.norm_def,Real.norm_eq_abs,max_le_iff] using hh
    have htot : (n:ℝ)*totalError q (a,b,b)≤(n:ℝ)*|q.1-a|+2*U := by
      simp only [abs_mul,abs_of_pos hn'] at hright
      change (n:ℝ)*(|q.1-a|+|q.2.1-b|+|q.2.2-b|)≤_ 
      rw [mul_add,mul_add]
      linarith [hright.1,hright.2]
    have hrem := face_rem_sum_bound hδ (p := (a,b,b)) (q := q)
      ⟨by dsimp [δ,d]; linarith,le_rfl⟩ ⟨hgap,heq.1⟩ n (fun i ↦ s.obs i ω)
    rw [heq.2.2,face_truth_rem_sum _ _ (fun i hi ↦ (heq.2.1 i hi).2.1.le)] at hrem
    have hrem' : |(∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a)|≤
      J*(n:ℝ)*|q.1-a|+4*U/δ^2 := by
      apply hrem.trans
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hJ' : 2/δ^2≤J := by dsimp [J]; linarith
      have hhh := mul_le_mul_of_nonneg_right hJ' (mul_nonneg hn'.le (abs_nonneg (q.1-a)))
      ring_nf at hh hhh ⊢
      linarith only [hh,hhh]
    have hscore : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a)|≤V*r n := by
      have hh : |S n ω|≤V := le_of_not_gt hnS.1
      rw [show S n ω= _ from face_score_exact hab s n ω,abs_div,abs_of_pos hr] at hh
      exact (div_le_iff₀ hr).mp hh
    have hUpper : |(∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)|≤
        J*(n:ℝ)*|q.1-a|+4*U/δ^2+V*r n := by
      have hh := abs_sub ((∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a))
        ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a))
      rw [show ((∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(n:ℝ)*2/(b-a))-((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹)-(n:ℝ)*2/(b-a)) = (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹) by ring] at hh
      exact hh.trans (add_le_add hrem' hscore)
    have hJcrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤κ/2*(r n)^2 := by
      rw [hr2]
      have h := (div_lt_iff₀ hκ).mp ((le_max_right 1 (8*J/κ)).trans_lt hlogn)
      have h' := mul_le_mul_of_nonneg_right h.le hn'.le
      change 8*J*(n:ℝ) ≤ Real.log (n:ℝ)*κ*(n:ℝ) at h'
      nlinarith only [h']
    have hCrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.1))
    have hLower := two_scale_inverse_change (d := fun i ↦ s.obs i ω-a) (z := a-q.1)
      (fun i hi ↦ sub_pos.mpr (heq.2.1 i hi).1)
      (fun i hi ↦ by linarith [(heq.2.1 i hi).2.2])
      hδa hJ.le (show 0≤(κ/8)*(r n)^2 by positivity) (div_pos hK hr)
      (by rw [abs_sub_comm]; exact hnear.1.le.trans hρa)
      (fun i hi ↦ (lt_of_not_ge (fun hh ↦ hgood.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)).le)
      (le_of_not_gt hgood.2.1) hCrit
    have he : (fun i ↦ (s.obs i ω-a+(a-q.1))⁻¹)=(fun i ↦ (s.obs i ω-q.1)⁻¹) := by
      funext i; congr 1; ring
    rw [he,abs_sub_comm a q.1] at hLower
    have hmin := hLower.trans hUpper
    have hfail' : K/r n < |q.1-a| := by
      apply (div_lt_iff₀ hr).mpr
      simpa [Real.norm_eq_abs,abs_mul,abs_of_pos hr,mul_comm] using hfail
    rw [min_eq_right hfail'.le] at hmin
    have hsmall : (κ/8)*(r n)^2*(K/r n)=(κ/8)*K*r n := by field_simp
    rw [hsmall] at hmin
    have hK' : (κ/8)*K=V+4*U/δ^2+1 := by dsimp [K]; field_simp
    rw [hK'] at hmin
    have hmult := mul_le_mul_of_nonneg_left hr1 (show 0≤4*U/δ^2 by positivity)
    nlinarith only [hmin,hmult,hr]
  have hSU : P (Sbad∪Ubad)<η/2 := by
    refine (measure_union_le _ _).trans_lt ?_
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hVtail hUtail
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hSU hbad

/-- Critical inverse-score linearization for every global maximizer on the
full right-face fit domain. The remaining two coordinates have already
been localized, so no root-n mode assumption is needed. -/
theorem heldCollision_left_linearization {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    TendstoInMeasure P (fun n ω ↦ rate n*((m.estimate n ω).1-a) +
      (b-a)^2 * Edge.score (law (0,b-a,b-a)) 2 (rate n) n
        (fun i ↦ s.obs i ω-a) 0) atTop (fun _ ↦ 0) := by
  let d := b-a
  have hd : 0<d := sub_pos.mpr hab
  let κ := 1/d^2
  have hκ : 0<κ := by positivity
  let δ := d/4
  have hδ : 0<δ := by positivity
  let r := rate
  let S n ω := Edge.score (law (0,b-a,b-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  letI := law_probability_domain (p := (0,b-a,b-a)) ⟨sub_pos.mpr hab,sub_nonneg.mpr hab.le,le_rfl⟩
  have hleft := heldCollision_left_tight hab s m hm
  have hright := heldCollision_right_tight hab s m hm
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  obtain ⟨K0,hK0,hKT⟩ := hleft ((η/2)/2) hη4
  obtain ⟨U,hU,hUT⟩ := hright ((η/2)/2) hη4
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let D := K*(2*(κ+1)+1)+1
  have hD : 0<D := by positivity
  let t := min (1/2) (ε*κ/(2*D))
  have ht : 0<t := by positivity
  have ht2 : t≤1/2 := min_le_left _ _
  have htD : t*D≤ε*κ/2 := by
    have h := (le_div_iff₀ (show 0<2*D by positivity)).mp
      (min_le_right (1/2:ℝ) (ε*κ/(2*D)))
    linarith only [h]
  let Near n := {ω | δ≤dist (m.estimate n ω) (a,b,b)}
  let Crit n := {ω | t≤|(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ|}
  let Clear n := {ω | ∃ i : Fin n,s.obs i ω-a≤(K/t)/r n}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp (heldCollision_consistency hab s m hm)) δ hδ
  have hnCrit : Tendsto (fun n ↦ P (Crit n)) atTop (𝓝 0) := by
    simpa only [Crit,r,rate,κ,d,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (collision_right_square_lln hab s) t ht)
  have hnClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance (collision_right_edge hd)
      (leftSample s) (K/t) (div_pos hK ht))
  let Bad n := Near n ∪ (Crit n ∪ Clear n)
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnCrit hnClear)
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hrinf : Tendsto r atTop atTop := criticalRate_atTop
  have hratio : Tendsto (fun n : ℕ ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0) := by
    apply hlog.inv_tendsto_atTop.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ),hlog.eventually (eventually_gt_atTop (1:ℝ))] with n hn hl
    have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    change 1 < Real.log (n:ℝ) at hl
    have hl' : 0<Real.log (n:ℝ) := by linarith
    rw [show (r n)^2=(n:ℝ)*Real.log n from Real.sq_sqrt (mul_nonneg hn'.le hl'.le)]
    change (Real.log (n:ℝ))⁻¹ = _
    field_simp
  have hsmall : Tendsto (fun n : ℕ ↦ (2/δ^2)*(K*((n:ℝ)/(r n)^2)+2*U/(r n))) atTop (𝓝 0) := by
    have h := ((hratio.const_mul K).add (hrinf.inv_tendsto_atTop.const_mul (2*U))).const_mul (2/δ^2)
    simpa [div_eq_mul_inv] using h
  filter_upwards [eventually_ge_atTop (2:ℕ),hKT,hUT,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),hsmall.eventually (Iio_mem_nhds ht),hm] with n hn hkt hut hbad hlogn hs hfitn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  change 1 < Real.log (n:ℝ) at hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  let Lbad := {ω | K0<‖r n*((m.estimate n ω).1-a)‖}
  let Rbad := {ω | U<‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | ε≤‖r n*((m.estimate n ω).1-a)+d^2*S n ω-0‖} ≤ᵐ[P]
      (Lbad∪Rbad)∪ Bad n := by
    filter_upwards [heldCollision_fit_equation hab s m hfitn] with ω heq
    intro hfail
    by_contra hnot
    have hg : ω∉Lbad ∧ ω∉Rbad ∧ ω∉Near n ∧ ω∉Crit n ∧ ω∉Clear n := by
      simpa only [Bad,mem_union,not_or,and_assoc] using hnot
    let q := m.estimate n ω
    have hnear : dist q (a,b,b)<δ := lt_of_not_ge hg.2.2.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<δ ∧ |q.2.1-b|<δ ∧ |q.2.2-b|<δ at hnear
    have hgap : δ≤q.2.2-q.1 := by
      have h1 := (abs_lt.mp hnear.1).2
      have h2 := (abs_lt.mp hnear.2.2).1
      dsimp [δ,d] at *
      linarith
    have hfit := heq (sub_pos.mp (hδ.trans_le hgap))
    have hL : |q.1-a|≤K/r n := by
      have hh : |r n*(q.1-a)|≤K0 := le_of_not_gt hg.1
      rw [abs_mul,abs_of_pos hr] at hh
      apply (le_div_iff₀ hr).mpr
      dsimp [K]
      linarith [mul_comm (r n) |q.1-a|]
    have hR : |q.2.1-b|≤U/(n:ℝ) ∧ |q.2.2-b|≤U/(n:ℝ) := by
      have hh : ‖((n:ℝ)*(q.2.1-b),(n:ℝ)*(q.2.2-b))‖≤U := le_of_not_gt hg.2.1
      rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff,abs_mul,abs_mul,abs_of_pos hn'] at hh
      exact ⟨(le_div_iff₀ hn').mpr (by linarith [hh.1,mul_comm (n:ℝ) |q.2.1-b|]),
        (le_div_iff₀ hn').mpr (by linarith [hh.2,mul_comm (n:ℝ) |q.2.2-b|])⟩
    have htot : totalError q (a,b,b)≤K/r n+2*U/(n:ℝ) := by
      change |q.1-a|+|q.2.1-b|+|q.2.2-b|≤_
      rw [show 2*U/(n:ℝ)=2*(U/(n:ℝ)) by ring]
      linarith [hL,hR.1,hR.2]
    have hrem := face_rem_sum_bound hδ (p := (a,b,b)) (q := q)
      ⟨by dsimp [δ,d]; linarith,le_rfl⟩ ⟨hgap,hfit.1⟩ n (fun i ↦ s.obs i ω)
    rw [face_truth_rem_sum _ _ (fun i hi ↦ (hfit.2.1 i hi).2.1.le)] at hrem
    have hrem' : |(∑ i ∈ Finset.range n,leftRem q (s.obs i ω))-(n:ℝ)*2/(b-a)|/r n≤t := by
      apply (div_le_div_of_nonneg_right hrem hr.le).trans
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hh' := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hn'.le) hr.le
      apply hh'.trans
      rw [show (n:ℝ)*(2*(K/r n+2*U/(n:ℝ))/δ^2)/r n =
        (2/δ^2)*(K*((n:ℝ)/(r n)^2)+2*U/(r n)) by field_simp]
      exact hs.le
    have hcrit : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-κ|≤t :=
      (lt_of_not_ge hg.2.2.2.1).le
    have hclear (i : ℕ) (hi : i∈Finset.range n) : |a-q.1|≤t*(s.obs i ω-a) := by
      have hh : (K/t)/r n < s.obs i ω-a :=
        lt_of_not_ge (fun h ↦ hg.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      have hhh := (div_lt_iff₀ ht).mp (show K/r n/t < s.obs i ω-a by rwa [div_right_comm])
      rw [abs_sub_comm]
      linarith
    have hdpos (i : ℕ) (hi : i∈Finset.range n) : 0<s.obs i ω-a := sub_pos.mpr (hfit.2.1 i hi).1
    have hzpos (i : ℕ) (hi : i∈Finset.range n) : 0<s.obs i ω-a+(a-q.1) := by
      linarith [(hfit.2.1 i hi).2.2]
    have hsec := secant_square_bound hr ht.le ht2 hdpos hclear
    have hcurv : |(∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-κ|
        ≤ t*(2*(κ+1)+1) := by
      have hh := abs_sub ((∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2)
        (κ-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2)
      rw [sub_sub_sub_cancel_right,abs_sub_comm κ] at hh
      have hs' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2≤κ+1 by
        linarith [(abs_le.mp hcrit).2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hsec,hcrit,hs']
    have hfit' : (∑ i ∈ Finset.range n,leftRem q (s.obs i ω))=
        ∑ i ∈ Finset.range n,(s.obs i ω-a+(a-q.1))⁻¹ := by
      rw [hfit.2.2]
      apply Finset.sum_congr rfl
      intro i _
      congr 1
      ring
    have hlin := inverse_linearization_point (d := fun i ↦ s.obs i ω-a) (z := a-q.1)
      (k := κ) (S := S n ω) (R0 := (n:ℝ)*2/(b-a)) hr hκ hdpos hzpos hfit'
    have hzero : ((n:ℝ)*2/(b-a)-(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n+S n ω=0 := by
      rw [show S n ω=_ from face_score_exact hab s n ω]
      ring
    rw [hzero,abs_zero,add_zero] at hlin
    have hbound : |r n*(a-q.1)|≤K := by
      rw [abs_mul,abs_of_pos hr,abs_sub_comm]
      have hh := (le_div_iff₀ hr).mp hL
      linarith [mul_comm (r n) |q.1-a|]
    have h' := mul_le_mul hbound hcurv (abs_nonneg _) hK.le
    have hfinal : |r n*(a-q.1)-S n ω/κ|≤ε/2 := by
      apply hlin.trans
      apply (div_le_iff₀ hκ).mpr
      dsimp [D] at htD
      nlinarith only [h',hrem',htD]
    have he : r n*(q.1-a)+d^2*S n ω= -(r n*(a-q.1)-S n ω/κ) := by
      dsimp [κ]
      simp [div_eq_mul_inv]
      ring
    change ε≤‖r n*(q.1-a)+d^2*S n ω-0‖ at hfail
    rw [sub_zero,Real.norm_eq_abs,he,abs_neg] at hfail
    linarith
  have hLR : P (Lbad∪Rbad)<η/2 := by
    refine (measure_union_le _ _).trans_lt ?_
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hkt hut
  apply le_of_lt
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hLR hbad

theorem heldCollision_left_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : HeldCollisionFits s m) :
    TendstoInDistribution (fun n ω ↦ rate n*((m.estimate n ω).1-a)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((b-a)^2).toNNReal) := by
  have hscore := collision_right_critical_score hab s 0
  rw [mul_zero] at hscore
  have h := scale_normal_inverse (sq_pos_of_pos (sub_pos.mpr hab)) hscore
    (-(b-a)^2) (by ring)
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm' := m.measurable_estimate n
    fun_prop
  · convert heldCollision_left_linearization hab s m hm using 1
    funext n ω
    unfold rate
    ring

end Asymptotics.Endpoint.Triang
end
