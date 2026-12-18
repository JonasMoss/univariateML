module

public import Asymptotics.Families.TriangHeldInterior
public import Asymptotics.Families.TriangHeldFaceConfinement
public import Asymptotics.Endpoint.TriangFaceGlobal
import all Asymptotics.Families.TriangHeldInterior
import all Asymptotics.Families.TriangHeldFaceConfinement
import all Asymptotics.Endpoint.TriangFaceGlobal
import all Asymptotics.Endpoint.TriangFaceRates
import all Asymptotics.Endpoint.TriangFace
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Endpoint.TriangFaceTransfer
import all Asymptotics.Endpoint.TriangFaceArgmax
import all Asymptotics.Endpoint.TriangFaceMixed
import all Asymptotics.Endpoint.TriangFaceMesh
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.PoissonWindow

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators
namespace Asymptotics.Endpoint.Triang
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def FaceLeftHeldDomain (a : ℝ) : Set Param := {p | p∈domain ∧ p.1=a}

def FaceLeftHeldFits {a b : ℝ} (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω∈FaceLeftHeldDomain a ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceLeftHeldDomain a) (m.estimate n ω)

theorem faceLeftHeld_consistency {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceLeftHeldFits s m) : Consistent P m.estimate (a,b,b) := by
  apply heldFace_consistency hab s m
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  exact ⟨h.1.1,h.2 ⟨⟨hab,hab.le,le_rfl⟩,rfl⟩⟩

theorem faceLeftHeld_falling_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,b,c)) :
    (∑ i, if c<x i then (b-x i)⁻¹ else 0) =
      (n:ℝ)/(b-a)+(∑ i, if c<x i then (1:ℝ) else 0)/(b-c) := by
  have h := heldInterior_right_score_zero ha hb x hx
    (fun t ht ↦ hm ⟨⟨ha.trans ht,ha.le,ht.le⟩,rfl⟩)
  have he (i : Fin n) : rightRem (a,b,c) (x i) =
    (b-a)⁻¹ + (if c<x i then (b-c)⁻¹ else (b-x i)⁻¹) := by
    rw [rightRem_min]
    by_cases hi : c<x i
    · rw [min_eq_right hi.le,if_pos hi]
    · rw [min_eq_left (le_of_not_gt hi),if_neg hi]
  simp_rw [he] at h
  have hk (i : Fin n) :
      (if c<x i then (b-c)⁻¹ else (b-x i)⁻¹) =
      (if c<x i then (1:ℝ) else 0)*(b-c)⁻¹ +
      (b-x i)⁻¹-(if c<x i then (b-x i)⁻¹ else 0) := by
    split <;> simp
  simp_rw [hk,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  simp_rw [Finset.sum_add_distrib,← Finset.sum_mul] at h
  rw [div_eq_mul_inv,div_eq_mul_inv]
  linarith only [h]

theorem faceLeftHeld_mode_le_truth {n : ℕ} (hn : 0<n) {A B C b : ℝ}
    (ha : A<C) (hb : C≤B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain A) (A,B,C)) : C≤b := by
  by_contra! h
  have hab : A<b := (hx ⟨0,hn⟩).1.trans (hx ⟨0,hn⟩).2
  have hq : (A,B,b) ∈ domain := ⟨hab.trans_le (h.le.trans hb),hab.le,h.le.trans hb⟩
  have hstrict (i : Fin n) : density (A,B,C) (x i) < density (A,B,b) (x i) := by
    rw [rising_density ha hb (hx i).1.le ((hx i).2.trans h).le,
      rising_density hab (h.le.trans hb) (hx i).1.le (hx i).2.le]
    apply mul_lt_mul_of_pos_right _ (sub_pos.mpr (hx i).1)
    apply div_lt_div_of_pos_left (by norm_num)
    · exact mul_pos (sub_pos.mpr (ha.trans_le hb)) (sub_pos.mpr hab)
    · exact mul_lt_mul_of_pos_left (sub_lt_sub_right h A) (sub_pos.mpr (ha.trans_le hb))
  have hcmp : likelihood x (A,B,C)<likelihood x (A,B,b) := by
    unfold likelihood
    apply Finset.prod_lt_prod₀
    · intro i _
      rw [rising_density ha hb (hx i).1.le ((hx i).2.trans h).le]
      exact mul_pos (div_pos (by norm_num) (mul_pos (sub_pos.mpr (ha.trans_le hb))
        (sub_pos.mpr ha))) (sub_pos.mpr (hx i).1)
    · exact fun i _ ↦ (hstrict i).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,hstrict _⟩
  exact (not_lt_of_ge (hm ⟨hq,rfl⟩)) hcmp

theorem faceLeftHeld_interior_mode_bound {n : ℕ} (hn : 0<n) {a b A B C : ℝ}
    (hab : a<b) (ha : A<C) (hb : C<B) (x : Fin n → ℝ)
    (hx : ∀ i, A<x i ∧ x i<B ∧ x i<b) (hinj : Function.Injective x)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain A) (A,B,C))
    (hw1 : (99/100:ℝ)*(b-a)≤B-A) (hw2 : B-A≤(101/100:ℝ)*(b-a))
    (hk1 : (195/100:ℝ)*(n:ℝ)*(b-C)/(b-a)≤∑ i, if C<x i then (1:ℝ) else 0)
    (hk2 : (∑ i, if C<x i then (1:ℝ) else 0)≤(205/100:ℝ)*(n:ℝ)*(b-C)/(b-a))
    (hj1 : (975/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)≤
      ∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)
    (hj2 : (∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)≤
      (1025/1000:ℝ)*(n:ℝ)*(b-C)/(b-a)) :
    (n:ℝ)*(b-C)/(b-a)<100 := by
  by_contra! hlarge
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have ht : 0<b-C := by
    by_contra! h
    have h' := div_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos hn'.le h)
      (sub_nonneg.mpr hab.le)
    linarith
  have hfeas (i : Fin n) : A<x i ∧ x i<B := ⟨(hx i).1,(hx i).2.1⟩
  have hbr := heldEndpoints_count_bracket hn ha hb x hfeas hinj
    (fun t ht ↦ hm ⟨⟨ht.1.trans ht.2,ht.1.le,ht.2.le⟩,rfl⟩)
  have hs := faceLeftHeld_falling_score_zero ha hb x hfeas hm
  apply face_large_gap_contradiction
    (N := (n:ℝ)) (d := b-a) (W := B-A) (t := b-C) (U := B-b)
    (K := ∑ i, if C<x i then (1:ℝ) else 0)
    (J := ∑ i, if b-(b-C)/2<x i then (1:ℝ) else 0)
    (R := ∑ i, if C<x i then (B-x i)⁻¹ else 0)
    hn' (sub_pos.mpr hab) ht (sub_pos.mpr (ha.trans hb)) (by linarith)
    hw1 hw2 hlarge hk1 hk2 hj1 hj2
  · convert hbr using 1 <;> ring
  · convert hs using 1 <;> ring
  · intro hU
    exact right_two_bin_bound x (sub_pos.mp ht) (sub_pos.mp hU) (fun i ↦ (hx i).2.2)

theorem faceLeftHeld_right_tight {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceLeftHeldFits s m) :
    BoundedInProbability P (fun n ω ↦
      ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))) := by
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
  let R := 2*M+100*d
  have hR : 0<R := by dsimp [R]; positivity
  have hMR : M≤R := by dsimp [R]; linarith
  let H := R+(101/100:ℝ)*d*((205/100:ℝ)*R/d+1)
  have hH : R≤H := by dsimp [H]; apply le_add_of_nonneg_right; positivity
  refine ⟨H,hR.le.trans hH,?_⟩
  have hc := faceLeftHeld_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have hbad := (hc (d/400) (by positivity)).eventually (Iio_mem_nhds hη2)
  have hnlarge : ∀ᶠ n : ℕ in atTop, R/(n:ℝ)≤d/100 := by
    have h := tendsto_natCast_atTop_atTop (R := ℝ)
    filter_upwards [h.eventually (eventually_ge_atTop (100*R/d)),eventually_gt_atTop (0:ℕ)] with n hn hn'
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn'
    apply (div_le_iff₀ hp).mpr
    have h' := (div_le_iff₀ hd).mp hn
    nlinarith only [h']
  filter_upwards [hbad,hnlarge,eventually_gt_atTop (0:ℕ),hm] with n hbad' hnR hn hfitn
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let G : Set Ω := {ω | ∀ j : ℕ,
      |countSet s (Ioi (b-M*q^j/(n:ℝ))) n ω -
        (n:ℝ)*(law (a,b,b)).real (Ioi (b-M*q^j/(n:ℝ)))| ≤ ε*M*q^j}
  let Cbad : Set Ω := {ω | d/400 ≤ dist (m.estimate n ω) (a,b,b)}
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
  have hsub : {ω | H < ‖((n:ℝ)*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-b))‖} ≤ᵐ[P] Gᶜ ∪ Cbad := by
    filter_upwards [hfitn,hsupp,face_sample_no_ties hab s] with ω hfit hx hinj
    intro hω
    by_contra hnot
    have hgrid : ω∈G := by
      by_contra h; exact hnot (Or.inl h)
    have hdist : dist (m.estimate n ω) (a,b,b)<d/400 :=
      lt_of_not_ge (fun h ↦ hnot (Or.inr h))

    change H < ‖((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b))‖ at hω
    generalize hqt : m.estimate n ω = z at hfit hdist hω
    rcases z with ⟨A,B,C⟩
    have hdom := hfit.1.1
    change A<B ∧ A≤C ∧ C≤B at hdom
    have hAa : A=a := hfit.1.2
    have hmax : IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceLeftHeldDomain A) (A,B,C) := by
      have hh := hfit.2
      rw [hAa] at hh ⊢
      exact hh
    rw [dist_eq_norm,Prod.norm_def,Real.norm_eq_abs,Prod.norm_def,Real.norm_eq_abs,
      Real.norm_eq_abs] at hdist
    have hdistA : |A-a|<d/400 := (lt_of_le_of_lt (le_max_left _ _) hdist)
    have hdistB : |B-b|<d/400 := (lt_of_le_of_lt (le_max_left _ _) 
      (lt_of_le_of_lt (le_max_right _ _) hdist))
    have hdistC : |C-b|<d/400 := (lt_of_le_of_lt (le_max_right _ _) 
      (lt_of_le_of_lt (le_max_right _ _) hdist))
    have hA : A<C := by
      have h1 := (abs_lt.mp hdistA).2
      have h2 := (abs_lt.mp hdistC).1
      dsimp [d] at *
      linarith
    have hw1 : (99/100:ℝ)*d≤B-A := by
      have h1 := (abs_lt.mp hdistA).2
      have h2 := (abs_lt.mp hdistB).1
      dsimp [d] at *
      linarith
    have hw2 : B-A≤(101/100:ℝ)*d := by
      have h1 := (abs_lt.mp hdistA).1
      have h2 := (abs_lt.mp hdistB).2
      dsimp [d] at *
      linarith
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    have htpos (i : Fin n) : 0<density (a,b,b) (x i) :=
      domain_density_positive (q := (a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood x (A,B,C) :=
      (Finset.prod_pos fun i _ ↦ htpos i).trans_le
        (hmax ⟨⟨hab,hab.le,le_rfl⟩,hAa.symm⟩)
    have hfeas := feasible_left_strict hA hdom.2.2 hpos
    have hC : C≤b := faceLeftHeld_mode_le_truth hn hA hdom.2.2 x
      (fun i ↦ ⟨(hfeas i).1,(hx i).2⟩) hmax
    have hgrid' (j : ℕ) := hgrid j
    have hcount (t : ℝ) :
        countSet s (Ioi (b-t)) n ω = ∑ i : Fin n, if b-t<x i then (1:ℝ) else 0 := by
      unfold countSet
      rw [← Fin.sum_univ_eq_sum_range (fun i ↦ (Ioi (b-t)).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω))]
      simp [x,Set.indicator_apply]
    have hcap : (n:ℝ)*(b-C)≤R := by
      by_contra! hbig
      have ht : M/(n:ℝ)≤ (b-C)/2 := by
        apply (div_le_iff₀ hn').mpr
        dsimp [R] at hbig
        nlinarith only [hbig,mul_comm (n:ℝ) (b-C),hd]
      have ht' : M/(n:ℝ)≤ b-C := by linarith [div_pos hM hn']
      have htw : b-C≤d/100 := by linarith [(abs_lt.mp hdistC).1]
      rcases hdom.2.2.eq_or_lt with hbc | hbc
      · have hg := face_tail_grid_interpolate hab s hn ω hM hgrid' ht' htw
        have hz : countSet s (Ioi (b-(b-C))) n ω=0 := by
          rw [hcount,show b-(b-C)=C by ring]
          apply Finset.sum_eq_zero
          intro i _
          have hle : x i≤C := hbc ▸ (hfeas i).2
          simp [not_lt.mpr hle]
        rw [hz] at hg
        have hp : 0<(195/100:ℝ)*(n:ℝ)*(b-C)/(b-a) := by
          exact div_pos (mul_pos (mul_pos (by norm_num) hn') (by linarith [div_pos hM hn'])) hd
        linarith [hg.1]
      · have hfstrict (i : Fin n) : A<x i ∧ x i<B := by
          refine ⟨(hfeas i).1,lt_of_le_of_ne (hfeas i).2 ?_⟩
          intro he
          have hz : density (A,B,C) (x i) = 0 := by
            rw [he,density_right (p := (A,B,C)) hA hbc hbc.le le_rfl,sub_self,mul_zero]
          exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
        have h₁ := face_tail_grid_interpolate hab s hn ω hM hgrid' ht' htw
        have h₂ := face_tail_grid_interpolate hab s hn ω hM hgrid' ht (by linarith : (b-C)/2≤d/100)
        rw [hcount,show b-(b-C)=C by ring] at h₁
        rw [hcount] at h₂
        have h := faceLeftHeld_interior_mode_bound hn hab hA hbc x
          (fun i ↦ ⟨(hfstrict i).1,(hfstrict i).2,(hx i).2⟩)
          (fun i j h ↦ Fin.ext (hinj h)) hmax hw1 hw2 h₁.1 h₁.2
          (by convert h₂.1 using 1 <;> ring) (by convert h₂.2 using 1 <;> ring)
        have hh : (100:ℝ)*d < (n:ℝ)*(b-C) := by
          dsimp [R] at hbig
          linarith
        exact (not_lt_of_ge (le_of_lt ((lt_div_iff₀ hd).mpr hh))) h
    have hCabs : |(n:ℝ)*(C-b)|≤R := by
      rw [abs_mul,abs_of_pos hn',abs_of_nonpos (sub_nonpos.mpr hC)]
      linarith [hcap]
    have hBC : (n:ℝ)*(B-C)≤(101/100:ℝ)*d*((205/100:ℝ)*R/d+1) := by
      rcases hdom.2.2.eq_or_lt with hbc | hbc
      · rw [← hbc,sub_self,mul_zero]
        positivity
      · have hfstrict (i : Fin n) : A<x i ∧ x i<B := by
          refine ⟨(hfeas i).1,lt_of_le_of_ne (hfeas i).2 ?_⟩
          intro he
          have hz : density (A,B,C) (x i) = 0 := by
            rw [he,density_right (p := (A,B,C)) hA hbc hbc.le le_rfl,sub_self,mul_zero]
          exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
        have hbr := heldEndpoints_count_bracket hn hA hbc x hfstrict
          (fun i j h ↦ Fin.ext (hinj h))
          (fun t ht ↦ hmax ⟨⟨ht.1.trans ht.2,ht.1.le,ht.2.le⟩,rfl⟩)
        have hcnt := (face_tail_grid_interpolate hab s hn ω hM hgrid'
          (div_le_div_of_nonneg_right hMR hn'.le) hnR).2
        have htcap : b-C≤R/(n:ℝ) := (le_div_iff₀ hn').mpr (by rwa [mul_comm])
        have hmon := tail_count_mono s n ω b htcap
        have hh := hmon.trans hcnt
        dsimp only at hh
        rw [hcount,show b-(b-C)=C by ring] at hh
        rw [show (205/100:ℝ)*(n:ℝ)*(R/(n:ℝ))/(b-a)=(205/100:ℝ)*R/d by
          dsimp [d]; field_simp] at hh
        have h1 : (n:ℝ)*(B-C)/(B-A)≤(205/100:ℝ)*R/d+1 := by 
          linarith [(abs_le.mp hbr).1,hh]
        have h2 := (div_le_iff₀ (sub_pos.mpr hdom.1)).mp h1
        exact h2.trans (by
          apply (mul_le_mul_of_nonneg_left hw2 (by positivity :
            0≤(205/100:ℝ)*R/d+1)).trans_eq
          ring)
    have hBabs : |(n:ℝ)*(B-b)|≤H := by
      rw [show (n:ℝ)*(B-b)=(n:ℝ)*(B-C)+(n:ℝ)*(C-b) by ring]
      apply (abs_add_le _ _).trans
      rw [abs_of_nonneg (mul_nonneg hn'.le (sub_nonneg.mpr hdom.2.2))]
      dsimp [H]
      linarith
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hω
    exact (not_lt_of_ge (max_le hBabs (hCabs.trans hH))) hω

  have hcb : P Cbad < η/2 := hbad'
  calc
    _ ≤ P (Gᶜ ∪ Cbad) := measure_mono_ae hsub
    _ ≤ P Gᶜ+P Cbad := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hG hcb
    _ = η := ENNReal.add_halves η

theorem faceLeftHeld_at_sample_max {n : ℕ} (hn : 0<n) {a b : ℝ} (hab : a<b)
    (x : Fin n → ℝ) (hx : ∀ i, a<x i ∧ x i≤b)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,b,b)) :
    ∃ i, x i=b := by
  classical
  by_contra! H
  have hn' : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨i,hi,hiMax⟩ := Finset.exists_max_image Finset.univ x hn'
  have ha := (hx i).1
  have hb := lt_of_le_of_ne (hx i).2 (H i)
  have hcmp := hm (show (a,x i,x i)∈FaceLeftHeldDomain a from ⟨⟨ha,ha.le,le_rfl⟩,rfl⟩)
  have hstrict : likelihood x (a,b,b) < likelihood x (a,x i,x i) := by
    unfold likelihood
    apply Finset.prod_lt_prod₀
    · intro j _
      rw [collision_right_density hab (hx j).1.le (hx j).2]
      exact mul_pos (div_pos (by norm_num) (sq_pos_of_pos (sub_pos.mpr hab))) (sub_pos.mpr (hx j).1)
    · intro j hj
      rw [collision_right_density hab (hx j).1.le (hx j).2,
        collision_right_density ha (hx j).1.le (hiMax j hj)]
      have hsq : (x i-a)^2 ≤ (b-a)^2 := by
        nlinarith [mul_nonneg (sub_nonneg.mpr hb.le) (show 0≤b-a+(x i-a) by linarith)]
      exact mul_le_mul_of_nonneg_right (div_le_div_of_nonneg_left (by norm_num)
        (sq_pos_of_pos (sub_pos.mpr ha)) hsq) (sub_nonneg.mpr (hx j).1.le)
    · refine ⟨i,hi,?_⟩
      rw [collision_right_density hab ha.le hb.le,collision_right_density ha ha.le le_rfl]
      have hsq : (x i-a)^2 < (b-a)^2 := by
        nlinarith [mul_pos (sub_pos.mpr hb) (show 0<b-a+(x i-a) by linarith)]
      exact mul_lt_mul_of_pos_right (div_lt_div_of_pos_left (by norm_num)
        (sq_pos_of_pos (sub_pos.mpr ha)) hsq) (sub_pos.mpr ha)
  exact (not_lt_of_ge hcmp) hstrict

theorem faceLeftHeld_interior_mode_observed {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c<b) (x : Fin n → ℝ)
    (hx : ∀ i,a<x i ∧ x i<b)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,b,c)) :
    ∃ i, x i=c := by
  by_contra! hno
  have hnear : ∀ᶠ t : ℝ in 𝓝 c, a<t ∧ t<b ∧
      ∀ i : Fin n, (x i<c → x i<t) ∧ (c<x i → t<x i) := by
    have hside : ∀ᶠ t : ℝ in 𝓝 c, ∀ i : Fin n,
        (x i<c → x i<t) ∧ (c<x i → t<x i) := by
      apply eventually_all.mpr
      intro i
      rcases lt_or_gt_of_ne (hno i) with h | h
      · filter_upwards [Ioi_mem_nhds h] with t ht
        exact ⟨fun _ ↦ ht,fun hn ↦ (not_lt_of_ge h.le hn).elim⟩
      · filter_upwards [Iio_mem_nhds h] with t ht
        exact ⟨fun hn ↦ (not_lt_of_ge h.le hn).elim,fun _ ↦ ht⟩
    filter_upwards [Ioi_mem_nhds ha,Iio_mem_nhds hb,hside] with t ht ht' hs
    exact ⟨ht,ht',hs⟩
  obtain ⟨δ,hδ,hδnear⟩ := Metric.eventually_nhds_iff.mp hnear
  let e := δ/2
  have he : 0<e := by positivity
  have hleft := hδnear (show dist (c-e) c<δ by
    rw [Real.dist_eq,show c-e-c= -e by ring,abs_neg,abs_of_pos he]
    dsimp [e]
    linarith)
  have hright := hδnear (show dist (c+e) c<δ by
    rw [Real.dist_eq,show c+e-c=e by ring,abs_of_pos he]
    dsimp [e]
    linarith)
  have hside (i : Fin n) : x i<c-e ∨ c+e<x i := by
    rcases lt_or_gt_of_ne (hno i) with h | h
    · exact Or.inl ((hleft.2.2 i).1 h)
    · exact Or.inr ((hright.2.2 i).2 h)
  have hpos (i : Fin n) : 0<density (a,b,c) (x i) :=
    interior_density_positive ha hb (hx i).1 (hx i).2
  have hlt (i : Fin n) := mode_midpoint_density he hleft.1 hright.2.1 (hx i) (hside i)
  have hprod : likelihood x (a,b,c)*likelihood x (a,b,c) <
      likelihood x (a,b,c-e)*likelihood x (a,b,c+e) := by
    unfold likelihood
    rw [← Finset.prod_mul_distrib,← Finset.prod_mul_distrib]
    apply Finset.prod_lt_prod₀
    · intro i _
      exact mul_pos (hpos i) (hpos i)
    · exact fun i _ ↦ (hlt i).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,hlt _⟩
  have hml := hm (show (a,b,c-e)∈FaceLeftHeldDomain a from ⟨⟨ha.trans hb,hleft.1.le,hleft.2.1.le⟩,rfl⟩)
  have hmr := hm (show (a,b,c+e)∈FaceLeftHeldDomain a from ⟨⟨ha.trans hb,hright.1.le,hright.2.1.le⟩,rfl⟩)
  have hq : 0≤likelihood x (a,b,c) := (Finset.prod_pos fun i _ ↦ hpos i).le
  have hl : 0≤likelihood x (a,b,c-e) := by
    unfold likelihood
    exact Finset.prod_nonneg fun i _ ↦ (density_bounds (p := (a,b,c-e))
      ⟨ha.trans hb,hleft.1.le,hleft.2.1.le⟩ (x i)).1
  have hr : 0≤likelihood x (a,b,c+e) := by
    unfold likelihood
    exact Finset.prod_nonneg fun i _ ↦ (density_bounds (p := (a,b,c+e))
      ⟨ha.trans hb,hright.1.le,hright.2.1.le⟩ (x i)).1
  exact (not_lt_of_ge (mul_le_mul hml hmr hr hq)) hprod

/-- At a positive fit on the right half of the parameter space the
collision atom is exactly the sample maximum mode. -/
theorem faceLeftHeld_atom_iff_max_mode {n : ℕ} (hn : 0<n) {a b c : ℝ}
    (ha : a<c) (hb : c≤b) (x : Fin n → ℝ)
    (hpos : 0<likelihood x (a,b,c)) (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,b,c)) :
    c=b ↔ ((∃ i,x i=c) ∧ ∀ i,x i≤c) := by
  have hx := feasible_left_strict ha hb hpos
  constructor
  · intro h
    subst c
    exact ⟨faceLeftHeld_at_sample_max hn ha x hx hm,fun i ↦ (hx i).2⟩
  · intro h
    by_contra! hne
    have hcb := lt_of_le_of_ne hb hne
    exact (not_lt_of_ge (hm ⟨⟨ha,ha.le,le_rfl⟩,rfl⟩))
      (upper_shrink_likelihood hn x ha hcb (fun i ↦ ⟨(hx i).1,h.2 i⟩))

theorem faceLeftHeld_local_max_compare {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {a B u v w z : ℝ}
    (ha : a<B-v/(n:ℝ)) (hb : B-v/(n:ℝ)≤B+u/(n:ℝ))
    (hB : a<B) (hx : ∀ i,a<x i ∧ x i≤B)
    (hfit : ∀ i,x i≤B+u/(n:ℝ))
    (hfit' : ∀ i,B-v/(n:ℝ)<x i → x i<B+u/(n:ℝ))
    (htrial : a<B-z/(n:ℝ) ∧ B-z/(n:ℝ)≤B+w/(n:ℝ))
    (htrial' : ∀ i,x i≤B+w/(n:ℝ))
    (htrial'' : ∀ i,B-z/(n:ℝ)<x i → x i<B+w/(n:ℝ))
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,B+u/(n:ℝ),B-v/(n:ℝ))) :
    faceLocal (Finset.univ.filter (fun i ↦ B-z/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) w z n ≤
    faceLocal (Finset.univ.filter (fun i ↦ B-v/(n:ℝ)<x i))
      (fun i ↦ (n:ℝ)*(B-x i)) (B-a) u v n := by
  rw [faceLocal_eq_log_ratio hn x htrial.1 htrial.2 hB
    (fun i ↦ ⟨(hx i).1,htrial' i,(hx i).2⟩) htrial'',
    faceLocal_eq_log_ratio hn x ha hb hB (fun i ↦ ⟨(hx i).1,hfit i,(hx i).2⟩) hfit']
  have hbase : 0<likelihood x (a,B,B) := by
    unfold likelihood
    apply Finset.prod_pos
    intro i _
    rw [collision_right_density hB (hx i).1.le (hx i).2]
    have h1 := sub_pos.mpr hB
    have h2 := sub_pos.mpr (hx i).1
    positivity
  have htrialpos : 0<likelihood x (a,B+w/(n:ℝ),B-z/(n:ℝ)) := by
    unfold likelihood
    apply Finset.prod_pos
    intro i _
    by_cases hi : B-z/(n:ℝ)<x i
    · rw [falling_correction htrial.1 (hi.trans (htrial'' i hi)) hi (htrial' i)]
      have h1 := sub_pos.mpr (htrial.1.trans_le htrial.2)
      have h2 := sub_pos.mpr htrial.1
      have h3 := sub_pos.mpr (hx i).1
      have h4 := sub_pos.mpr (htrial'' i hi)
      have h5 := sub_pos.mpr (hi.trans (htrial'' i hi))
      positivity
    · rw [rising_density htrial.1 htrial.2 (hx i).1.le (le_of_not_gt hi)]
      have h1 := sub_pos.mpr (htrial.1.trans_le htrial.2)
      have h2 := sub_pos.mpr htrial.1
      have h3 := sub_pos.mpr (hx i).1
      positivity
  apply Real.log_le_log (div_pos htrialpos hbase)
  apply div_le_div_of_nonneg_right _ hbase.le
  exact hm ⟨⟨htrial.1.trans_le htrial.2,htrial.1.le,htrial.2⟩,rfl⟩

theorem faceLeftHeld_sample_compare {n : ℕ} (hn : 0<n) {ι : Type*} [Fintype ι]
    (x : Fin n → ℝ) (e : ι ↪ Fin n) (Y : ι → ℝ) (k j : ι)
    {a B U : ℝ} (hB : a<B) (hA : a<x (e k))
    (hord : ∀ i j,Y i<Y j ↔ x (e j)<x (e i))
    (hcover : ∀ j i,x (e j)<x i → ∃ k,e k=i)
    (hx : ∀ i,a<x i ∧ x i≤B ∧ x i≤U)
    (hfit : ∀ i,x (e k)<x i → x i<U)
    (hm : IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,U,x (e k))) :
    let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
    let y i := (n:ℝ)*(B-x (e i))
    faceLocal (S j) y (B-a) (faceRoot (S j) y (B-a) (y j)) (y j) n ≤
      faceLocal (S k) y (B-a) ((n:ℝ)*(U-B)) (y k) n := by
  classical
  let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y i := (n:ℝ)*(B-x (e i))
  let u := (n:ℝ)*(U-B)
  let w := faceRoot (S j) y (B-a) (y j)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hc (j : ι) : B-y j/(n:ℝ)=x (e j) := by
    dsimp [y]
    field_simp
    <;> ring
  have hu : B+u/(n:ℝ)=U := by
    dsimp [u]
    field_simp
    <;> ring
  have ht := faceSample_trial_feasible hn x e Y j hB (fun i ↦ (hx i).1) hord (hcover j)
  change a<B-y j/(n:ℝ) ∧ B-y j/(n:ℝ)≤B+w/(n:ℝ) ∧
    (∀ i,x i≤B+w/(n:ℝ)) ∧
    (∀ i,B-y j/(n:ℝ)<x i → x i<B+w/(n:ℝ)) at ht
  have hcmp := faceLeftHeld_local_max_compare hn x (show a<B-y k/(n:ℝ) by rwa [hc])
    (show B-y k/(n:ℝ)≤B+u/(n:ℝ) by rw [hc,hu]; exact (hx (e k)).2.2)
    hB (fun i ↦ ⟨(hx i).1,(hx i).2.1⟩)
    (show ∀ i,x i≤B+u/(n:ℝ) by simpa only [hu] using fun i ↦ (hx i).2.2)
    (show ∀ i,B-y k/(n:ℝ)<x i → x i<B+u/(n:ℝ) by simpa only [hc,hu] using hfit)
    ⟨ht.1,ht.2.1⟩ ht.2.2.1 ht.2.2.2
    (show IsMaxOn (likelihood x) (FaceLeftHeldDomain a) (a,B+u/(n:ℝ),B-y k/(n:ℝ)) by rwa [hu,hc])
  rw [hc,hc,← faceSample_predecessors x e Y j hord (hcover j),
    ← faceSample_predecessors x e Y k hord (hcover k),faceLocal_map,faceLocal_map] at hcmp
  exact hcmp

/-- Deterministic transfer from matched windows of actual global fits.
All comparisons are proved by feasibility of the trial parameters. -/
theorem faceLeftHeld_sample_matched_limit {ι : Type*} [Fintype ι] [DecidableEq ι]
    (Y : ι → ℝ) (hY : Function.Injective Y)
    {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    (x : ∀ n,Fin (N n) → ℝ) (e : ∀ n,ι ↪ Fin (N n))
    {a U : ℕ → ℝ} {A B R : ℝ} (hAB : A<B)
    (ha : Tendsto a atTop (𝓝 A))
    (hy : ∀ j,Tendsto (fun n ↦ (N n:ℝ)*(B-x n (e n j))) atTop (𝓝 (Y j)))
    (k : ℕ → ι) (j₀ : ι)
    (huniq : let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
      ∀ j,j≠j₀ → faceProfile (S j) Y (B-A) (Y j) (faceRoot (S j) Y (B-A) (Y j)) <
        faceProfile (S j₀) Y (B-A) (Y j₀) (faceRoot (S j₀) Y (B-A) (Y j₀)))
    (hb : ∀ᶠ n in atTop,(N n:ℝ)*(U n-B)∈Icc (-R) R)
    (hcover : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ k,e n k=i)
    (hfit : ∀ᶠ n in atTop,
      (∀ i,a n<x n i ∧ x n i≤B ∧ x n i≤U n) ∧
      (∀ i,x n (e n (k n))<x n i → x n i<U n) ∧
      IsMaxOn (likelihood (x n)) (FaceLeftHeldDomain (a n)) (a n,U n,x n (e n (k n)))) :
    (∀ᶠ n in atTop,k n=j₀) ∧
      Tendsto (fun n ↦ (N n:ℝ)*(U n-B)) atTop
        (𝓝 (faceRoot (Finset.univ.filter (fun i ↦ Y i<Y j₀)) Y (B-A) (Y j₀))) := by
  let S j := Finset.univ.filter (fun i ↦ Y i<Y j)
  let y n j := (N n:ℝ)*(B-x n (e n j))
  have hpos := hN.eventually (eventually_gt_atTop (0:ℕ))
  have hBA := ha.eventually (Iio_mem_nhds hAB)
  have hord : ∀ᶠ n in atTop, ∀ i j,Y i<Y j ↔ x n (e n j)<x n (e n i) := by
    apply eventually_all.mpr
    intro i
    apply eventually_all.mpr
    intro j
    rcases eq_or_ne i j with rfl|h
    · exact Eventually.of_forall fun _ ↦ by simp
    · rcases lt_or_gt_of_ne (fun he ↦ h (hY he)) with hij|hji
      · filter_upwards [hpos,(hy i).eventually_lt (hy j) hij] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_true hij (by linarith)
      · filter_upwards [hpos,(hy j).eventually_lt (hy i) hji] with n hn h
        have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
        have hh := lt_of_mul_lt_mul_left h hn'.le
        exact iff_of_false (not_lt_of_ge hji.le) (by linarith)
  have hfeas : ∀ᶠ n in atTop,-y n (k n)≤(N n:ℝ)*(U n-B) ∧
      ∀ j∈S (k n),0<(N n:ℝ)*(U n-B)+y n j ∧ y n j≤y n (k n) := by
    filter_upwards [hfit,hord,hpos] with n hf ho hn
    have hn' : 0<(N n:ℝ) := Nat.cast_pos.mpr hn
    constructor
    · dsimp [y]
      nlinarith [(hf.1 (e n (k n))).2.2]
    · intro j hj
      have hh := (ho j (k n)).mp (Finset.mem_filter.mp hj).2
      have hu := hf.2.1 (e n j) hh
      dsimp [y]
      constructor <;> nlinarith
  have hcmp (j : ι) : ∀ᶠ n in atTop,
      faceLocal (S j) (y n) (B-a n) (faceRoot (S j) (y n) (B-a n) (y n j)) (y n j) (N n) ≤
      faceLocal (S (k n)) (y n) (B-a n) ((N n:ℝ)*(U n-B)) (y n (k n)) (N n) := by
    filter_upwards [hfit,hord,hpos,hBA,hcover] with n hf ho hn ha hc
    exact faceLeftHeld_sample_compare hn (x n) (e n) Y (k n) j ha
      (hf.1 (e n (k n))).1 ho hc hf.1 hf.2.1 hf.2.2
  exact faceLocal_competitive_winner S hN (sub_pos.mpr hAB)
    (tendsto_const_nhds.sub ha) hy (fun i j hj ↦ (Finset.mem_filter.mp hj).2)
    k j₀ huniq hb hfeas hcmp

@[expose] def faceLeftHeldFitGood {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K n : ℕ) (ω : Ω) : Prop :=
  let q := m.estimate n ω
  K+1≤n ∧ |q.1-a|≤1/((K+1:ℕ):ℝ) ∧
  |(n:ℝ)*(q.2.1-b)|≤R ∧
  q.1<q.2.2 ∧ q.2.2≤q.2.1 ∧
  (∀ i : Fin n,q.1<s.obs i ω ∧ s.obs i ω<b ∧ s.obs i ω≤q.2.1) ∧
  (∀ i : Fin n,q.2.2<s.obs i ω → s.obs i ω<q.2.1) ∧
  0<likelihood (fun i : Fin n ↦ s.obs i ω) q ∧
  IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceLeftHeldDomain q.1) q ∧
  ∃ i : Fin n,s.obs i ω=q.2.2 ∧
    Edge.scale (2/(b-a)) 1 n*(b-s.obs i ω)∈Ioc 0 (M:ℝ)

/-- The full finite matched sample sequence transfers both coordinates
and the exact collision indicator to the reference Poisson winner. -/
theorem faceLeftHeld_matched_output_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    {K N : ℕ → ℕ} (hK : Tendsto K atTop atTop)
    (ω : ℕ → Ω)
    (hgood : ∀ n,faceLeftHeldFitGood s m M R (K n) (N n) (ω n))
    (hcount : ∀ n,faceMeshSampleCounts (M:=M) (K:=K n+1) s (N n) (ω n)=
      poissonCellCounts 1 (faceMeshPartition M (K n+1)) η) :
    Tendsto (fun n ↦ faceFitOutput b (N n) (m.estimate (N n) (ω n))) atTop
      (𝓝 (facePoissonOutput (b-a) η)) := by
  classical
  let ι := {p // p∈facePrefix η M}
  let t := (b-a)/2
  have ht : 0<t := by dsimp [t]; linarith
  let Y (p : ι) := t*faceLocation η p.val
  let j₀ : ι := ⟨facePoissonWinner η,(facePrefix_mem η M _).mpr ⟨hwin,hw.1⟩⟩
  let q n := m.estimate (N n) (ω n)
  have hN : Tendsto N atTop atTop := tendsto_atTop.mpr fun z ↦
    (hK.eventually (eventually_ge_atTop z)).mono fun n hn ↦ hn.trans
      (Nat.le_of_succ_le (hgood n).1)
  have hsimp := hK.eventually (faceMeshPoisson_simple_eventually η M hloc hdist)
  -- The eventually simple meshes admit exact matched embeddings.
  obtain ⟨n₀,hn₀⟩ := eventually_atTop.mp hsimp
  let σ (n : ℕ) := n+n₀
  have hσ : Tendsto σ atTop atTop := tendsto_add_atTop_nat n₀
  have hsimple (n : ℕ) : Function.Injective (fun p : ι ↦
      faceMeshLabel (Nat.succ_pos (K (σ n))) ⟨faceLocation η p.val,
        facePrefix_location_mem η M hloc p⟩) := hn₀ _ (by dsimp [σ]; omega)
  have hNpos (n : ℕ) : 0<N (σ n) := by have := (hgood (σ n)).1; omega
  choose e he hcover using fun n ↦ faceMesh_matching (Nat.succ_pos (K (σ n)))
    hab s (N (σ n)) (hNpos n) (ω (σ n)) η hloc (hsimple n) (hcount (σ n))
  let x n (i : Fin (N (σ n))) := s.obs i (ω (σ n))
  have hz (n : ℕ) (p : ι) :
      |(N (σ n):ℝ)*(b-x n (e n p))-Y p|≤t/((K (σ n)+1:ℕ):ℝ) := by
    have hh := (he n p).2
    rw [face_scale_one] at hh
    have hmul := mul_le_mul_of_nonneg_left hh ht.le
    have hscale : t*(2/(b-a))=1 := by dsimp [t]; field_simp [sub_ne_zero.mpr hab.ne']
    have heq : (N (σ n):ℝ)*(b-x n (e n p))-Y p =
        t*((2/(b-a))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-faceLocation η p.val) := by
      change _ - t*faceLocation η p.val = _
      rw [show t*((2/(b-a))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-faceLocation η p.val) =
        (t*(2/(b-a)))*(N (σ n):ℝ)*(b-s.obs (e n p) (ω (σ n)))-t*faceLocation η p.val by ring,hscale,one_mul]
    rw [heq,abs_mul,abs_of_pos ht]
    rw [← mul_div_assoc, mul_one] at hmul
    exact hmul
  have hmesh : Tendsto (fun n ↦ t/((K (σ n)+1:ℕ):ℝ)) atTop (𝓝 0) := by
    have h : Tendsto (fun n ↦ ((K (σ n)+1:ℕ):ℝ)) atTop atTop :=
      (tendsto_natCast_atTop_atTop (R:=ℝ)).comp ((tendsto_add_atTop_nat 1).comp (hK.comp hσ))
    have hh := h.inv_tendsto_atTop.const_mul t
    rw [mul_zero] at hh
    exact hh.congr fun n ↦ by rw [div_eq_mul_inv]; rfl
  have hy (p : ι) : Tendsto (fun n ↦ (N (σ n):ℝ)*(b-x n (e n p))) atTop (𝓝 (Y p)) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmesh
      (fun _ ↦ abs_nonneg _) (fun n ↦ hz n p)
  have ha : Tendsto (fun n ↦ (q (σ n)).1) atTop (𝓝 a) := by
    apply tendsto_iff_norm_sub_tendsto_zero.mpr
    simp only [Real.norm_eq_abs]
    have hh : Tendsto (fun n ↦ 1/((K (σ n)+1:ℕ):ℝ)) atTop (𝓝 0) := by
      have h : Tendsto (fun n ↦ ((K (σ n)+1:ℕ):ℝ)) atTop atTop :=
        (tendsto_natCast_atTop_atTop (R:=ℝ)).comp ((tendsto_add_atTop_nat 1).comp (hK.comp hσ))
      exact h.inv_tendsto_atTop.congr fun n ↦ by rw [one_div]; rfl
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hh
      (fun _ ↦ abs_nonneg _) (fun n ↦ (hgood (σ n)).2.1)
  have hmode (n : ℕ) : ∃ j : ι,x n (e n j)=(q (σ n)).2.2 := by
    obtain ⟨i,hi,hw⟩ := (hgood (σ n)).2.2.2.2.2.2.2.2.2
    obtain ⟨j,hj⟩ := hcover n i hw
    exact ⟨j,by rw [hj]; exact hi⟩
  choose k hk using hmode
  let S (j : ι) := Finset.univ.filter (fun i ↦ Y i<Y j)
  have hroot (j : ι) : faceRoot (S j) Y (b-a) (Y j)=t*facePoissonRoot η j.val := by
    let T := Finset.univ.filter (fun i : ι ↦ faceLocation η i.val<faceLocation η j.val)
    have heq : S j=T := by
      ext i
      simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and,Y]
      exact (mul_lt_mul_iff_of_pos_left ht)
    rw [heq,show b-a=t*2 by dsimp [t]; ring]
    have hT (i : ι) (hi : i∈T) : faceLocation η i.val<faceLocation η j.val :=
      (Finset.mem_filter.mp hi).2
    rw [show Y=(fun i : ι ↦ t*faceLocation η i.val) from rfl,faceRoot_scale T _ ht (by norm_num) hT]
    congr 1
    unfold facePoissonRoot
    rw [← facePrefix_predecessors η M hloc j,faceRoot_map T (Function.Embedding.subtype _) _
      (by norm_num) hT]
    rfl
  have hvalue (j : ι) : faceProfile (S j) Y (b-a) (Y j) (faceRoot (S j) Y (b-a) (Y j)) =
      facePoissonValue η j.val := by
    let T := Finset.univ.filter (fun i : ι ↦ faceLocation η i.val<faceLocation η j.val)
    have heq : S j=T := by
      ext i
      simp only [S,T,Finset.mem_filter,Finset.mem_univ,true_and,Y]
      exact mul_lt_mul_iff_of_pos_left ht
    rw [hroot,heq,show b-a=t*2 by dsimp [t]; ring]
    change faceProfile T (fun i : ι ↦ t*faceLocation η i.val) (t*2)
      (t*faceLocation η j.val) (t*facePoissonRoot η j.val)=_
    rw [faceProfile_scale _ _ ht]
    unfold facePoissonValue
    rw [← facePrefix_predecessors η M hloc j,faceProfile_map]
    rfl
  have huniq (j : ι) (hj : j≠j₀) :
      faceProfile (S j) Y (b-a) (Y j) (faceRoot (S j) Y (b-a) (Y j)) <
      faceProfile (S j₀) Y (b-a) (Y j₀) (faceRoot (S j₀) Y (b-a) (Y j₀)) := by
    rw [hvalue,hvalue]
    exact hw.2 j.val ((facePrefix_mem η M _).mp j.property).2
      (fun h ↦ hj (Subtype.ext h))
  have hcov : ∀ᶠ n in atTop,∀ j i,x n (e n j)<x n i → ∃ p,e n p=i := by
    apply Eventually.of_forall
    intro n j i hi
    apply hcover n i
    have hs : 0<Edge.scale (2/(b-a)) 1 (N (σ n)) := by
      rw [face_scale_one]
      have hn : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
      positivity
    have hx := ((hgood (σ n)).2.2.2.2.2.1 i).2.1
    exact ⟨mul_pos hs (sub_pos.mpr hx),
      (mul_le_mul_of_nonneg_left (by dsimp [x] at hi; linarith) hs.le).trans (he n j).1.2⟩
  have hfit : ∀ᶠ n in atTop,
      (∀ i,(q (σ n)).1<x n i ∧ x n i≤b ∧ x n i≤(q (σ n)).2.1) ∧
      (∀ i,x n (e n (k n))<x n i → x n i<(q (σ n)).2.1) ∧
      IsMaxOn (likelihood (x n)) (FaceLeftHeldDomain (q (σ n)).1) ((q (σ n)).1,(q (σ n)).2.1,x n (e n (k n))) := by
    apply Eventually.of_forall
    intro n
    have hg := hgood (σ n)
    rw [hk n]
    exact ⟨fun i ↦ ⟨(hg.2.2.2.2.2.1 i).1,(hg.2.2.2.2.2.1 i).2.1.le,
      (hg.2.2.2.2.2.1 i).2.2⟩,hg.2.2.2.2.2.2.1,hg.2.2.2.2.2.2.2.2.1⟩
  have hlim := faceLeftHeld_sample_matched_limit Y (fun i j h ↦ Subtype.ext (hdist
    ((mul_left_cancel₀ ht.ne') h))) (hN.comp hσ) x e hab ha hy k j₀ huniq
    (Eventually.of_forall fun n ↦ abs_le.mp (hgood (σ n)).2.2.1) hcov hfit
  have hu := hlim.2
  rw [hroot] at hu
  have hv : Tendsto (fun n ↦ (N (σ n):ℝ)*((q (σ n)).2.2-b)) atTop
      (𝓝 (-Y j₀)) := by
    refine (hy j₀).neg.congr' ?_
    filter_upwards [hlim.1] with n hn
    rw [← hk n,hn]
    ring
  have hord : ∀ᶠ n in atTop,∀ i j : ι,Y i<Y j ↔ x n (e n j)<x n (e n i) := by
    apply eventually_all.mpr
    intro i
    apply eventually_all.mpr
    intro j
    rcases eq_or_ne i j with rfl|h
    · exact Eventually.of_forall fun _ ↦ by simp
    · rcases lt_or_gt_of_ne (fun he ↦ h (Subtype.ext (hdist
        ((mul_left_cancel₀ ht.ne') he)))) with hij|hji
      · filter_upwards [(hy i).eventually_lt (hy j) hij] with n hh
        have hs : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
        have hh' := lt_of_mul_lt_mul_left hh hs.le
        exact iff_of_true hij (by linarith)
      · filter_upwards [(hy j).eventually_lt (hy i) hji] with n hh
        have hs : 0<(N (σ n):ℝ) := Nat.cast_pos.mpr (hNpos n)
        have hh' := lt_of_mul_lt_mul_left hh hs.le
        exact iff_of_false (not_lt_of_ge hji.le) (by linarith)
  have hatom : ∀ᶠ n in atTop, ((q (σ n)).2.2=(q (σ n)).2.1) ↔ facePoissonAtom η := by
    filter_upwards [hlim.1,hcov,hord] with n hn hc ho
    have hg := hgood (σ n)
    have hmax := faceLeftHeld_atom_iff_max_mode (hNpos n) hg.2.2.2.1 hg.2.2.2.2.1
      (x n) hg.2.2.2.2.2.2.2.1 hg.2.2.2.2.2.2.2.2.1
    rw [hmax]
    have hmode := hk n
    rw [hn] at hmode
    -- Every observation above this mode lies in the matched window.
    have hT : facePoissonAtom η ↔ ∀ j : ι,¬Y j<Y j₀ := by
      unfold facePoissonAtom
      change faceBefore η j₀.val=∅ ↔ _
      rw [← facePrefix_predecessors η M hloc j₀]
      simp only [Finset.map_eq_empty,Finset.filter_eq_empty_iff,Finset.mem_univ,true_implies,Y,
        mul_lt_mul_iff_of_pos_left ht]
      exact ⟨fun h j ↦ h (x:=j),fun h j ↦ h j⟩
    rw [hT]
    constructor
    · intro h j hj
      exact (not_lt_of_ge (h.2 (e n j))) (hmode ▸ (ho j j₀).mp hj)
    · intro h
      refine ⟨⟨e n j₀,hmode⟩,fun i ↦ ?_⟩
      by_contra! hi
      obtain ⟨j,hj⟩ := hc j₀ i (by rwa [hmode])
      exact h j ((ho j j₀).mpr (by rwa [hj,hmode]))
  have hI : Tendsto (fun n ↦ if (q (σ n)).2.2=(q (σ n)).2.1 then (1:ℝ) else 0)
      atTop (𝓝 (if facePoissonAtom η then 1 else 0)) :=
    tendsto_const_nhds.congr' (hatom.mono fun n h ↦ by simp only [h])
  apply (tendsto_add_atTop_iff_nat n₀).mp
  change Tendsto (fun n ↦ faceFitOutput b (N (σ n)) (q (σ n))) atTop
    (𝓝 (facePoissonOutput (b-a) η))
  have h := (hu.prodMk_nhds hv).prodMk_nhds hI
  convert h using 1
  · rfl
  · unfold facePoissonOutput facePoissonArgmax
    dsimp [Y,j₀,t]
    congr 1
    congr 1
    ring

/-- The sample good events have arbitrarily high eventual probability,
uniformly in the choice of fixed mesh, after choosing a compact bound. -/
theorem faceLeftHeldFitGood_probability [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (hm : FaceLeftHeldFits s m) {ε : ℝ≥0∞} (hε : 0<ε) :
    ∃ R : ℝ, 0≤R ∧ ∀ M : ℕ, (2/(b-a))*R≤M → ∀ K : ℕ,
      ∀ᶠ n in atTop,P {ω | ¬faceLeftHeldFitGood s m M R K n ω}<ε := by
  obtain ⟨R,hR,hRtail⟩ := faceLeftHeld_right_tight hab s m hm (ε/2)
    (ENNReal.div_pos_iff.mpr ⟨hε.ne',by simp⟩)
  refine ⟨R,hR,?_⟩
  intro M hM K
  let δ := min ((b-a)/4) (1/((K+1:ℕ):ℝ))
  have hδ : 0<δ := lt_min (by positivity) (by positivity)
  have hc := faceLeftHeld_consistency hab s m hm
  rw [Consistent,tendstoInMeasure_iff_dist] at hc
  have htail := (hc δ hδ).eventually (Iio_mem_nhds
    (ENNReal.div_pos_iff.mpr ⟨hε.ne',by simp⟩ : 0<ε/2))
  have hsupp : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo a b :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ a<x ∧ x<b) (by fun_prop)).mpr
      (collision_right_support hab)
  filter_upwards [hRtail,htail,hm,eventually_ge_atTop (K+1)] with n hRt hct hfit hn
  have hnpos : 0<n := by omega
  let G := {ω | δ≤dist (m.estimate n ω) (a,b,b)}
  let H := {ω | R < ‖((n:ℝ)*((m.estimate n ω).2.1-b),
      (n:ℝ)*((m.estimate n ω).2.2-b))‖}
  have hsub : {ω | ¬faceLeftHeldFitGood s m M R K n ω} ≤ᵐ[P] G∪H := by
    filter_upwards [hfit,hsupp] with ω hf hx
    intro hbad
    by_contra hnot
    have hdist : dist (m.estimate n ω) (a,b,b)<δ :=
      lt_of_not_ge fun h ↦ hnot (Or.inl h)
    have hright : ‖((n:ℝ)*((m.estimate n ω).2.1-b),
        (n:ℝ)*((m.estimate n ω).2.2-b))‖≤R :=
      le_of_not_gt fun h ↦ hnot (Or.inr h)
    apply hbad
    unfold faceLeftHeldFitGood
    generalize he : m.estimate n ω = p at hf hdist hright ⊢
    rcases p with ⟨A,U,C⟩
    have hdom := hf.1.1
    have hAa : A=a := hf.1.2
    have hmax : IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceLeftHeldDomain A) (A,U,C) := by
      have hh := hf.2
      rw [hAa] at hh ⊢
      exact hh
    change A<U ∧ A≤C ∧ C≤U at hdom
    rw [dist_eq_norm,Prod.norm_def,Real.norm_eq_abs,Prod.norm_def,Real.norm_eq_abs,
      Real.norm_eq_abs] at hdist
    have hA : |A-a|<δ := (le_max_left _ _).trans_lt hdist
    have hC : |C-b|<δ := (le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hdist)
    have haC : A<C := by
      have hδ' : δ≤(b-a)/4 := min_le_left _ _
      linarith [(abs_lt.mp hA).2,(abs_lt.mp hC).1]
    have hAb : |A-a|≤1/((K+1:ℕ):ℝ) := hA.le.trans (min_le_right _ _)
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs] at hright
    have hU : |(n:ℝ)*(U-b)|≤R := (le_max_left _ _).trans hright
    have hCv : |(n:ℝ)*(C-b)|≤R := (le_max_right _ _).trans hright
    let x : Fin n → ℝ := fun i ↦ s.obs i ω
    have htpos (i : Fin n) : 0<density (a,b,b) (x i) :=
      domain_density_positive (q:=(a,b,b)) ⟨hab,hab.le,le_rfl⟩ (hx i).1 (hx i).2
    have hpos : 0<likelihood x (A,U,C) :=
      (Finset.prod_pos fun i _ ↦ htpos i).trans_le
        (hmax ⟨⟨hab,hab.le,le_rfl⟩,hAa.symm⟩)
    have hfeas := feasible_left_strict haC hdom.2.2 hpos
    have hstrict (i : Fin n) (hi : C<x i) : x i<U := by
      by_contra! h
      have heq : x i=U := le_antisymm (hfeas i).2 h
      have hz : density (A,U,C) (x i)=0 := by
        rw [falling_correction haC (hi.trans_le (hfeas i).2) hi (hfeas i).2,heq,sub_self,
          zero_div,mul_zero,zero_mul]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hmode : ∃ i : Fin n,x i=C := by
      rcases hdom.2.2.eq_or_lt with h|h
      · have hh := hmax
        rw [h] at hh
        exact (faceLeftHeld_at_sample_max hnpos (haC.trans_le h.le) x
          (fun i ↦ hfeas i) hh).imp fun i hi ↦ hi.trans h.symm
      · exact faceLeftHeld_interior_mode_observed hnpos haC h x
          (fun i ↦ ⟨(hfeas i).1,if hi:C<x i then hstrict i hi else (le_of_not_gt hi).trans_lt h⟩) hmax
    refine ⟨hn,hAb,hU,haC,hdom.2.2,fun i ↦ ⟨(hfeas i).1,(hx i).2,(hfeas i).2⟩,
      hstrict,hpos,hmax,?_⟩
    obtain ⟨i,hi⟩ := hmode
    refine ⟨i,hi,?_⟩
    have hscale : 0<Edge.scale (2/(b-a)) 1 n := by
      rw [face_scale_one]
      positivity
    refine ⟨mul_pos hscale (sub_pos.mpr (hx i).2),?_⟩
    rw [face_scale_one,show s.obs i ω=C from hi]
    calc
      _ = (2/(b-a))*(-((n:ℝ)*(C-b))) := by ring
      _ ≤ (2/(b-a))*R := mul_le_mul_of_nonneg_left (by linarith [(abs_le.mp hCv).1]) (by positivity)
      _ ≤ M := hM
  exact (measure_mono_ae hsub).trans_lt
    ((measure_union_le G H).trans_lt (by
      have hh : P G+P H<ε/2+ε/2 := ENNReal.add_lt_add hct hRt
      rwa [ENNReal.add_halves] at hh))

/-- Accept a count vector if some good sample (of sufficiently large
size) with those counts has its augmented fit in the specified event.
No maximizer selector is used for this acceptance rule. -/
@[expose] def faceLeftHeldMeshAccept {a b : ℝ} (s : IIDSample P (law (a,b,b)))
    (m : EstimatorSequence Ω Param) (M : ℕ) (R : ℝ) (K : ℕ)
    (D : Set ((ℝ × ℝ) × ℝ)) : Set (Fin M × Option (Fin (K+1)) → ℕ) :=
  {z | ∃ n ω,faceLeftHeldFitGood s m M R K n ω ∧ faceMeshSampleCounts s n ω=z ∧
    faceFitOutput b n (m.estimate n ω)∈D}

theorem faceLeftHeldMeshAccept_robust {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param)
    (M : ℕ) (R : ℝ) (η : PoissonSpace)
    (hloc : ∀ p : FaceIndex,(p.1:ℝ)<faceLocation η p ∧ faceLocation η p<(p.1:ℝ)+1)
    (hdist : Function.Injective (faceLocation η))
    (hw : facePoissonWins η (facePoissonWinner η))
    (hwin : (facePoissonWinner η).1<M)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hD : facePoissonOutput (b-a) η∉closure D) :
    ∀ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∉
      faceLeftHeldMeshAccept s m M R K D := by
  classical
  by_contra h
  have hf : ∃ᶠ K in atTop,poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈
      faceLeftHeldMeshAccept s m M R K D := (not_eventually.mp h).mono fun _ h ↦ not_not.mp h
  obtain ⟨K,hK,hbad⟩ := extraction_of_frequently_atTop hf
  choose N ω hg hc hD' using fun n ↦ hbad n
  have hlim := faceLeftHeld_matched_output_limit hab s m M R η hloc hdist hw hwin
    hK.tendsto_atTop ω hg hc
  have hnot := hlim.eventually (isClosed_closure.isOpen_compl.mem_nhds hD)
  obtain ⟨n,hn⟩ := hnot.exists
  exact hn (subset_closure (hD' n))


/-- Fixed-mesh count event convergence without estimating a held Gaussian
coordinate. The rare-count result is independent of the fitted model. -/
theorem faceLeftHeld_mesh_events {M K : ℕ} (hK : 0<K)
    {a b : ℝ} (hab : a<b) (s : IIDSample P (law (a,b,b)))
    (E : Set (Fin M × Option (Fin K) → ℕ)) :
    Tendsto (fun n ↦ P.real {ω | faceMeshSampleCounts s n ω∈E}) atTop
      (𝓝 ((poissonLaw 1).real {η | poissonCellCounts 1 (faceMeshPartition M K) η∈E})) := by
  letI := poissonLaw_probability 1
  apply discrete_mass_to_events (fun n ↦ faceMeshSampleCounts s n)
    (poissonCellCounts 1 (faceMeshPartition M K)) (faceMeshSampleCounts_aemeasurable s)
    (measurable_poissonCellCounts 1 _ (faceMeshPartition_measurable M K)).aemeasurable
  intro k
  rw [faceMesh_poisson_mass hK k]
  have h := collision_right_box_counts hab s faceMeshLeft faceMeshRight
    (fun j ↦ (Nat.cast_nonneg _).trans (faceMesh_bounds j).1) (fun j ↦ (faceMesh_bounds j).2.1)
    (fun n ↦ faceMeshSample_disjoint hab n) k
  apply h.congr
  intro n
  congr 1
  ext ω
  simp [faceMeshSampleCounts,funext_iff]

theorem faceLeftHeld_output_upper [IsProbabilityMeasure P] {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m)
    (D : Set ((ℝ × ℝ) × ℝ))
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n in atTop,
      P.real {ω | faceFitOutput b n (m.estimate n ω)∈D} ≤
      (poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D)+4*ε := by
  classical
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := facePoissonOutput (b-a)
  have hT := facePoissonOutput_measurable (b-a)
  have hclosure : μ.real (T ⁻¹' closure D)=μ.real (T ⁻¹' D) := by
    apply measureReal_congr
    have h : ∀ᵐ η ∂μ,T η∉frontier D := ae_iff.mpr (by rw [show {a | ¬T a ∉ frontier D} = T ⁻¹' frontier D by ext x; simp]; exact hDn)
    filter_upwards [h] with η he
    change T η∈closure D ↔ T η∈D
    constructor
    · intro hc
      have hi : T η∈interior D := by
        by_contra hn
        exact he (show T η∈frontier D from ⟨hc,hn⟩)
      exact interior_subset hi
    · intro h; exact subset_closure h
  obtain ⟨R,hR,hgood⟩ := faceLeftHeldFitGood_probability hab s m hm (ENNReal.ofReal_pos.mpr hε)
  let W (M : ℕ) : Set PoissonSpace := {η | (facePoissonWinner η).1<M}
  have hW (M : ℕ) : MeasurableSet (W M) :=
    facePoissonWinner_measurable.fst (measurableSet_Iio)
  have hWlim : Tendsto (fun M ↦ μ (W M)ᶜ) atTop (𝓝 0) :=
    tendsto_measure_compl_of_ae_eventually hW
      (ae_of_all _ fun η ↦ eventually_gt_atTop (facePoissonWinner η).1)
  have hMlarge : ∀ᶠ M : ℕ in atTop,(2/(b-a))*R≤(M:ℝ) :=
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop _)
  obtain ⟨M,hM,hWsmall⟩ := (hMlarge.and (hWlim.eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hε)))).exists
  let E K := faceLeftHeldMeshAccept s m M R K D
  let V (K : ℕ) : Set PoissonSpace :=
    {η | poissonCellCounts 1 (faceMeshPartition M (K+1)) η∈E K}
  let G K := (T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (V K)ᶜ
  have hV (K : ℕ) : MeasurableSet (V K) :=
    (measurable_poissonCellCounts 1 _ (faceMeshPartition_measurable M (K+1)))
      (isOpen_discrete _).measurableSet
  have hG (K : ℕ) : MeasurableSet (G K) :=
    ((hT isClosed_closure.measurableSet).union (hW M).compl).union (hV K).compl
  have hGae : ∀ᵐ η ∂μ,∀ᶠ K in atTop,η∈G K := by
    filter_upwards [poisson_location_support (by norm_num : (0:ℝ)<1),
      face_poisson_location_distinct,facePoissonWinner_spec] with η hloc hdist hw
    by_cases hD : T η∈closure D
    · exact Eventually.of_forall fun _ ↦ Or.inl (Or.inl hD)
    by_cases hwin : η∈W M
    · have hh := faceLeftHeldMeshAccept_robust hab s m M R η (fun p ↦ hloc p.1 p.2)
        (fun p q he ↦ by by_contra hn; exact hdist p q hn he) hw hwin D hD
      exact hh.mono fun _ h ↦ Or.inr h
    · exact Eventually.of_forall fun _ ↦ Or.inl (Or.inr hwin)
  have hGlim := tendsto_measure_compl_of_ae_eventually hG hGae
  obtain ⟨K,hGsmall⟩ := (hGlim.eventually
    (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hε))).exists
  have hVr : μ.real (V K)≤μ.real (T ⁻¹' D)+2*ε := by
    have hsub : V K⊆(T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (G K)ᶜ := by
      intro η hη
      by_contra h
      have hg : η∈G K := by
        by_contra hn
        exact h (Or.inr hn)
      rcases hg with (hg|hg)|hg
      · exact h (Or.inl (Or.inl hg))
      · exact h (Or.inl (Or.inr hg))
      · exact hg hη
    have hWreal : μ.real (W M)ᶜ<ε := by
      have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hWsmall
      rwa [ENNReal.toReal_ofReal hε.le] at this
    have hGreal : μ.real (G K)ᶜ<ε := by
      have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hGsmall
      rwa [ENNReal.toReal_ofReal hε.le] at this
    calc
      _ ≤ μ.real ((T ⁻¹' closure D) ∪ (W M)ᶜ ∪ (G K)ᶜ) := measureReal_mono hsub
      _ ≤ μ.real ((T ⁻¹' closure D) ∪ (W M)ᶜ)+μ.real (G K)ᶜ := measureReal_union_le _ _
      _ ≤ μ.real (T ⁻¹' D)+2*ε := by
        have hh := measureReal_union_le (μ:=μ) (T ⁻¹' closure D) (W M)ᶜ
        rw [hclosure] at hh
        linarith
  have hlim := faceLeftHeld_mesh_events (Nat.succ_pos K) hab s (E K)
  have htail := hgood M hM K
  have hrect := hlim.eventually (Iio_mem_nhds
    (show μ.real (V K)<μ.real (V K)+ε by linarith))
  filter_upwards [htail,hrect] with n hbad hrect
  have hsub : {ω | faceFitOutput b n (m.estimate n ω)∈D} ⊆
      {ω | faceMeshSampleCounts s n ω∈E K} ∪
        {ω | ¬faceLeftHeldFitGood s m M R K n ω} := by
    intro ω hω
    by_cases h : faceLeftHeldFitGood s m M R K n ω
    · exact Or.inl ⟨n,ω,h,rfl,hω⟩
    · exact Or.inr h
  have hbadreal : P.real {ω | ¬faceLeftHeldFitGood s m M R K n ω}<ε := by
    have := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hbad
    rwa [ENNReal.toReal_ofReal hε.le] at this
  change P.real _ ≤ μ.real (T ⁻¹' D)+4*ε
  exact (measureReal_mono hsub).trans ((measureReal_union_le _ _).trans
    (by linarith [hrect,hbadreal,hVr]))


/-- All continuity event probabilities converge by complementary upper
bounds, with no localization assumption beyond the proved n-tight fit. -/
theorem faceLeftHeld_output_event {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m)
    (D : Set ((ℝ × ℝ) × ℝ)) (hD : MeasurableSet D)
    (hDn : (poissonLaw 1) ((facePoissonOutput (b-a)) ⁻¹' frontier D)=0) :
    Tendsto (fun n ↦ P.real {ω | faceFitOutput b n (m.estimate n ω)∈D}) atTop
      (𝓝 ((poissonLaw 1).real ((facePoissonOutput (b-a)) ⁻¹' D))) := by
  let μ := poissonLaw 1
  letI := poissonLaw_probability 1
  let T := facePoissonOutput (b-a)
  let f n ω := faceFitOutput b n (m.estimate n ω)
  have hcomp : μ.real (T ⁻¹' Dᶜ)=1-μ.real (T ⁻¹' D) := by
    rw [preimage_compl,measureReal_compl (facePoissonOutput_measurable _ hD),probReal_univ]
  have hsplit (n : ℕ) : P.real (f n ⁻¹' Dᶜ)=1-P.real (f n ⁻¹' D) := by
    rw [preimage_compl,probReal_compl_eq_one_sub]
    exact (faceFitOutput_measurable b n |>.comp (m.measurable_estimate n)) hD
  change Tendsto (fun n ↦ P.real (f n ⁻¹' D)) atTop (𝓝 (μ.real (T ⁻¹' D)))
  apply tendsto_order.2
  constructor
  · intro t ht
    let ε := (μ.real (T ⁻¹' D)-t)/5
    have hε : 0<ε := by dsimp [ε]; linarith
    have H := faceLeftHeld_output_upper hab s m hm Dᶜ (by rwa [frontier_compl]) hε
    filter_upwards [H] with n hn
    change P.real (f n ⁻¹' Dᶜ)≤μ.real (T ⁻¹' Dᶜ)+4*ε at hn
    rw [hsplit,hcomp] at hn
    dsimp [ε] at hn
    linarith
  · intro t ht
    let ε := (t-μ.real (T ⁻¹' D))/5
    have hε : 0<ε := by dsimp [ε]; linarith
    filter_upwards [faceLeftHeld_output_upper hab s m hm D hDn hε] with n hn
    change P.real (f n ⁻¹' D)≤μ.real (T ⁻¹' D)+4*ε at hn
    dsimp [ε] at hn
    linarith

/-- Actual global fixed-left-endpoint fit at the rising triangle face:
the full two-dimensional Poisson argmax including the collision atom. -/
theorem faceLeftHeld_augmented_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m) :
    letI := poissonLaw_probability 1
    let F := (poissonLaw 1).map (facePoissonOutput (b-a))
    letI := (Measure.isProbabilityMeasure_map_iff (facePoissonOutput_measurable (b-a)).aemeasurable).mpr
      (poissonLaw_probability 1)
    TendstoInDistribution (fun n ω ↦ faceFitOutput b n (m.estimate n ω))
      atTop id (fun _ ↦ P) F := by
  letI := poissonLaw_probability 1
  let T := facePoissonOutput (b-a)
  let F := (poissonLaw 1).map T
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (facePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  let Y n ω := faceFitOutput b n (m.estimate n ω)
  have hY (n : ℕ) : AEMeasurable (Y n) P :=
    (faceFitOutput_measurable b n).comp_aemeasurable (m.measurable_estimate n).aemeasurable
  refine ⟨hY,measurable_id.aemeasurable,?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ((ℝ×ℝ)×ℝ) := ⟨P.map (Y n),inferInstance⟩
  let q : ProbabilityMeasure ((ℝ×ℝ)×ℝ) := ⟨F,inferInstance⟩
  have hq : (⟨F.map id,inferInstance⟩ : ProbabilityMeasure ((ℝ×ℝ)×ℝ))=q := Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  let V := {s : Set ((ℝ×ℝ)×ℝ) | MeasurableSet s ∧ F (frontier s)=0}
  have hV : IsPiSystem V := by
    intro a ha b hb _
    exact ⟨ha.1.inter hb.1,measure_mono_null (frontier_inter_subset a b)
      (measure_union_null (measure_mono_null inter_subset_left ha.2)
        (measure_mono_null inter_subset_right hb.2))⟩
  apply hV.tendsto_probabilityMeasure_of_tendsto_of_mem
  · intro D hD; exact hD.1
  · intro U hU x hx
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds hx)
    obtain ⟨r',hr',hrnull⟩ := exists_null_frontier_thickening F {x} hr
    rw [Metric.thickening_singleton] at hrnull
    exact ⟨Metric.ball x r',⟨Metric.isOpen_ball.measurableSet,hrnull⟩,
      Metric.ball_mem_nhds _ hr'.1,(Metric.ball_subset_ball hr'.2.le).trans hrsub⟩
  · intro D hD
    have hn : (poissonLaw 1) (T ⁻¹' frontier D)=0 := by
      rw [← Measure.map_apply (facePoissonOutput_measurable _) isClosed_frontier.measurableSet]
      exact hD.2
    have h := faceLeftHeld_output_event hab s m hm D hD.1 hn
    have h' : Tendsto (fun n ↦ (μ n : Measure _).real D) atTop (𝓝 ((q:Measure _).real D)) := by
      change Tendsto _ _ (𝓝 (F.real D))
      rw [map_measureReal_apply (facePoissonOutput_measurable _) hD.1]
      apply h.congr
      intro n
      change _ = (P.map (Y n)).real D
      rw [measureReal_def,measureReal_def,Measure.map_apply_of_aemeasurable (hY n) hD.1]
      rfl
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal h'


/-- Physical upper-endpoint/mode Poisson law when the noncolliding
left endpoint is held. -/
theorem faceLeftHeld_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m) :
    letI := facePoissonArgmaxLaw_probability (b-a)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((m.estimate n ω).2.1-b),(n:ℝ)*((m.estimate n ω).2.2-b)))
      atTop id (fun _ ↦ P) (facePoissonArgmaxLaw (b-a)) := by
  letI := poissonLaw_probability 1
  letI := facePoissonArgmaxLaw_probability (b-a)
  let F := (poissonLaw 1).map (facePoissonOutput (b-a))
  letI : IsProbabilityMeasure F := (Measure.isProbabilityMeasure_map_iff
    (facePoissonOutput_measurable (b-a)).aemeasurable).mpr inferInstance
  have h := (faceLeftHeld_augmented_limit hab s m hm).continuous_comp
    (g:=Prod.fst) continuous_fst
  have hf : F.map Prod.fst=facePoissonArgmaxLaw (b-a) := by
    unfold F
    rw [Measure.map_map measurable_fst (facePoissonOutput_measurable _)]
    rfl
  refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := h.tendsto
  simp only [Function.comp_id] at hh
  have he : (⟨F.map Prod.fst,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
    ⟨facePoissonArgmaxLaw (b-a),inferInstance⟩ := Subtype.ext hf
  rw [he] at hh
  simp only [Measure.map_id]
  apply hh.congr
  intro n
  apply Subtype.ext
  rfl

theorem faceLeftHeld_atom_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,b))) (m : EstimatorSequence Ω Param) (hm : FaceLeftHeldFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).2.1})
      atTop (𝓝 facePoissonAtomProbability) := by
  classical
  let D : Set ((ℝ × ℝ) × ℝ) := univ ×ˢ Ioi (1/2:ℝ)
  have hD : MeasurableSet D := MeasurableSet.univ.prod measurableSet_Ioi
  have hn : (poissonLaw 1) (facePoissonOutput (b-a) ⁻¹' frontier D)=0 := by
    have he : facePoissonOutput (b-a) ⁻¹' frontier D=∅ := by
      ext η
      dsimp only [D]
      rw [frontier_prod_eq]
      by_cases h : facePoissonAtom η <;>
        simp [facePoissonOutput,h,frontier_Ioi] <;> norm_num
    rw [he,measure_empty]
  have h := faceLeftHeld_output_event hab s m hm D hD hn
  have he : facePoissonOutput (b-a) ⁻¹' D={η | facePoissonAtom η} := by
    ext η
    by_cases h : facePoissonAtom η <;> simp [D,facePoissonOutput,h] <;> norm_num
  rw [he] at h
  refine h.congr fun n ↦ ?_
  congr 1
  ext ω
  by_cases h : (m.estimate n ω).2.2=(m.estimate n ω).2.1 <;>
    simp [D,faceFitOutput,h] <;> norm_num


def FaceRightHeldDomain (b : ℝ) : Set Param := {p | p∈domain ∧ p.2.1=b}

def FaceRightHeldFits {a b : ℝ} (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) :=
  ∀ᶠ n in atTop, ∀ᵐ ω ∂P, m.estimate n ω∈FaceRightHeldDomain b ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω)) (FaceRightHeldDomain b) (m.estimate n ω)

theorem faceRightHeld_negFits {a b : ℝ} (s : IIDSample P (law (a,b,a)))
    (m : EstimatorSequence Ω Param) (hm : FaceRightHeldFits s m) :
    FaceLeftHeldFits (negSample s) (negEstimator m) := by
  filter_upwards [hm] with n hn
  filter_upwards [hn] with ω h
  let p := m.estimate n ω
  have hp : p∈FaceRightHeldDomain b := h.1
  have hd : p.1<p.2.1 ∧ p.1≤p.2.2 ∧ p.2.2≤p.2.1 := hp.1
  refine ⟨⟨⟨by change -p.2.1< -p.1; linarith [hd.1],
    by change -p.2.1≤ -p.2.2; linarith [hd.2.2],
    by change -p.2.2≤ -p.1; linarith [hd.2.1]⟩,
    by change -p.2.1= -b; rw [hp.2]⟩,?_⟩
  intro q hq
  rcases q with ⟨A,B,C⟩
  have hD : A<B ∧ A≤C ∧ C≤B := hq.1
  have hheld : A= -b := hq.2
  have hc : (-B,-A,-C)∈FaceRightHeldDomain b :=
    ⟨⟨by linarith [hD.1],by linarith [hD.2.2],by linarith [hD.2.1]⟩,by change -A=b; linarith⟩
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have he : likelihood (fun i ↦ -x i) (A,B,C)=likelihood x (-B,-A,-C) := by
    unfold likelihood
    apply Finset.prod_congr rfl
    intro i _
    simpa using density_neg (-B) (-A) (-C) (x i)
  have he' : likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)=likelihood x p := by
    unfold likelihood
    exact Finset.prod_congr rfl fun i _ ↦ density_neg p.1 p.2.1 p.2.2 (x i)
  change likelihood (fun i ↦ -x i) (A,B,C) ≤ likelihood (fun i ↦ -x i) (-p.2.1,-p.1,-p.2.2)
  rw [he,he']
  exact h.2 hc

/-- Physical lower-endpoint and mode errors at the decreasing face
when the noncolliding upper endpoint is held. -/
theorem faceRightHeld_joint_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceRightHeldFits s m) :
    letI := facePoissonReflectLaw_probability (b-a)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((m.estimate n ω).1-a),(n:ℝ)*((m.estimate n ω).2.2-a)))
      atTop id (fun _ ↦ P) (facePoissonReflectLaw (b-a)) := by
  letI := facePoissonReflectLaw_probability (b-a)
  letI := facePoissonArgmaxLaw_probability (-a- -b)
  let F := facePoissonArgmaxLaw (-a- -b)
  let f : ℝ×ℝ→ℝ×ℝ := fun z ↦ (-z.1,-z.2)
  have hf : Continuous f := by unfold f; fun_prop
  have H := (faceLeftHeld_joint_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (faceRightHeld_negFits s m hm)).continuous_comp hf
  have hmap : F.map f=facePoissonReflectLaw (b-a) := by
    unfold F facePoissonReflectLaw
    rw [show -a- -b=b-a by ring]
  have h : TendstoInDistribution (fun (n : ℕ) ω ↦ f
      ((n:ℝ)*(((negEstimator m).estimate n ω).2.1- -a),
       (n:ℝ)*(((negEstimator m).estimate n ω).2.2- -a))) atTop id (fun _ ↦ P)
      (facePoissonReflectLaw (b-a)) := by
    refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have hh := H.tendsto
    simp only [Function.comp_id] at hh
    have he : (⟨F.map f,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ))=
      ⟨facePoissonReflectLaw (b-a),inferInstance⟩ := Subtype.ext hmap
    rw [he] at hh
    simp only [Measure.map_id]
    apply hh.congr
    intro n
    apply Subtype.ext
    rfl
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  apply Prod.ext <;> simp [f,negEstimator] <;> ring

theorem faceRightHeld_atom_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (law (a,b,a))) (m : EstimatorSequence Ω Param) (hm : FaceRightHeldFits s m) :
    Tendsto (fun n ↦ P.real {ω | (m.estimate n ω).2.2=(m.estimate n ω).1})
      atTop (𝓝 facePoissonAtomProbability) := by
  have h := faceLeftHeld_atom_limit (a:= -b) (b:= -a) (by linarith)
    (negSample s) (negEstimator m) (faceRightHeld_negFits s m hm)
  refine h.congr fun n ↦ ?_
  congr 1
  ext ω
  exact neg_face_atom n ω

end Asymptotics.Endpoint.Triang
end
