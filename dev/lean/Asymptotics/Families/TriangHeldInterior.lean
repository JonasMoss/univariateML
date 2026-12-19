module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TriangHeldModeEndpoints
import all Asymptotics.Families.TriangHeldModeEndpoints
import all Asymptotics.Endpoint.TriangFit
import all Asymptotics.Endpoint.TriangLimit
import all Asymptotics.Edge.General
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators
namespace Asymptotics.Endpoint.Triang

open Edge.Gaussian (fixed_curvature_cutoff two_scale_inverse_change secant_square_bound inverse_linearization_point)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param}


/-- Arbitrary endpoint hold mask, with mode free. -/
def HeldInteriorDomain (p : Param) (holdA holdB : Bool) : Set Param :=
  {q | q∈domain ∧ (holdA=true → q.1=p.1) ∧ (holdB=true → q.2.1=p.2.1)}

def HeldInteriorFits (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (holdA holdB : Bool) : Prop :=
  ∀ n>0, ∀ᵐ ω ∂P, m.estimate n ω∈HeldInteriorDomain p holdA holdB ∧
    IsMaxOn (likelihood (fun i : Fin n ↦ s.obs i ω))
      (HeldInteriorDomain p holdA holdB) (m.estimate n ω)

theorem heldInterior_consistency (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    {holdA holdB : Bool} (hm : HeldInteriorFits s m holdA holdB) :
    Consistent P m.estimate p := by
  apply competitive_consistency ha hb s m
  intro n hn
  filter_upwards [hm n hn] with ω h
  exact ⟨h.1.1,h.2 ⟨⟨ha.trans hb,ha.le,hb.le⟩,fun _ ↦ rfl,fun _ ↦ rfl⟩⟩

theorem heldInterior_left_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t<c, likelihood x (t,b,c) ≤ likelihood x (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i)) = ∑ i,(x i-a)⁻¹ := by
  let f : ℝ → ℝ := fun t ↦ ∑ i, Real.log (density (t,b,c) (x i))
  have hD : HasDerivAt f (∑ i,(leftRem (a,b,c) (x i)-(x i-a)⁻¹)) a := by
    have h := HasDerivAt.sum (u := Finset.univ) fun i _ ↦ endpoint_log_derivative ha hb (hx i).1 (hx i).2
    convert h using 1
    funext t
    simp [f,Finset.sum_apply]
  have hloc : IsLocalMax f a := by
    have hnear : ∀ᶠ t : ℝ in 𝓝 a, ∀ i : Fin n, t<x i :=
      eventually_all.mpr fun i ↦ Iio_mem_nhds (hx i).1
    filter_upwards [Iio_mem_nhds ha,hnear] with t ht htx
    have ht' : t<c := ht
    have hcmp : likelihood x (t,b,c) ≤ likelihood x (a,b,c) :=
      hm t ht'
    have hpos (i : Fin n) := interior_density_positive (p := (t,b,c)) ht' hb (htx i) (hx i).2
    have hcpos (i : Fin n) := interior_density_positive (p := (a,b,c)) ha hb (hx i).1 (hx i).2
    have hlog := Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos i) hcmp
    unfold likelihood at hlog
    rw [Real.log_prod (fun i _ ↦ (hpos i).ne'),Real.log_prod (fun i _ ↦ (hcpos i).ne')] at hlog
    exact hlog
  have h := hloc.hasDerivAt_eq_zero hD
  rw [Finset.sum_sub_distrib,sub_eq_zero] at h
  exact h

theorem heldInterior_right_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t>c, likelihood x (a,t,c) ≤ likelihood x (a,b,c)) :
    (∑ i,rightRem (a,b,c) (x i)) = ∑ i,(b-x i)⁻¹ := by
  let y := fun i : Fin n ↦ -x i
  have hy (i : Fin n) : -b < y i ∧ y i < -a := by dsimp [y]; constructor <;> linarith [(hx i).1,(hx i).2]
  have hmax : ∀ t< -c, likelihood y (t,-a,-c) ≤ likelihood y (-b,-a,-c) := by
    intro t ht
    have he : likelihood y (t,-a,-c)=likelihood x (a,-t,c) := by
      unfold likelihood y
      apply Finset.prod_congr rfl
      intro i _
      simpa using density_neg a (-t) c (x i)
    have he' : likelihood y (-b,-a,-c)=likelihood x (a,b,c) := by
      unfold likelihood y
      exact Finset.prod_congr rfl fun i _ ↦ density_neg a b c (x i)
    rw [he,he']
    exact hm (-t) (by linarith)
  have hh := heldInterior_left_score_zero (a:=-b) (b:=-a) (c:=-c)
    (by linarith) (by linarith) y hy hmax
  have hrem (i : Fin n) : leftRem (-b,-a,-c) (y i)=rightRem (a,b,c) (x i) := by
    unfold leftRem rightRem y
    have h : -a- -b=b-a := by ring
    have h' : -c- -b=b-c := by ring
    have h'' : -x i- -b=b-x i := by ring
    rw [h,h',h'']
    by_cases hc : c≤x i
    · rw [ite_eq_left (by linarith),ite_eq_left hc]
    · rw [ite_eq_right (by linarith),ite_eq_right hc]
  simp_rw [hrem] at hh
  convert hh using 1
  apply Finset.sum_congr rfl
  intro i _
  dsimp [y]
  congr 1
  ring

private theorem heldInterior_mode_bound {n : ℕ} (hn : 0 < n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b) (hinj : Function.Injective x)
    (hmax : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    |(∑ i, (if x i ≤ c then (1:ℝ) else 0))/(n:ℝ)-(c-a)/(b-a)| ≤ 1/(n:ℝ) := by
  classical
  let L := ∑ i : Fin n, (if x i < c then (1:ℝ) else 0)
  let R := ∑ i : Fin n, (if x i ≤ c then (1:ℝ) else 0)
  have hl := left_mode_score_nonneg ha hb x hx hmax
  have hr := right_mode_score_nonpos ha hb x hx hmax
  have heL : (∑ i, (if x i < c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -L/(c-a)+((n:ℝ)-L)/(b-c) := by
    have he (i : Fin n) : (if x i < c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i < c then 1 else 0)/(c-a)+(1-(if x i < c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  have heR : (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ)) =
      -R/(c-a)+((n:ℝ)-R)/(b-c) := by
    have he (i : Fin n) : (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ) =
        -(if x i ≤ c then 1 else 0)/(c-a)+(1-(if x i ≤ c then 1 else 0))/(b-c) := by
      split <;> simp
    simp_rw [he,Finset.sum_add_distrib,← Finset.sum_div,Finset.sum_neg_distrib,
      Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  rw [heL] at hl
  rw [heR] at hr
  apply mode_cdf_bound ha hb (Nat.cast_pos.mpr hn) hl hr
  have he : R-L = ∑ i : Fin n, (if x i = c then (1:ℝ) else 0) := by
    unfold R L
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    rcases lt_trichotomy (x i) c with h | h | h
    · simp [h,h.le,h.ne]
    · simp [h]
    · simp [h.not_ge,h.not_gt,h.ne']
  rw [he]
  by_cases h : ∃ i, x i = c
  · obtain ⟨i,hi⟩ := h
    have hsum : (∑ j : Fin n, (if x j = c then (1:ℝ) else 0)) =
        (if x i=c then (1:ℝ) else 0) := by
      apply Finset.sum_eq_single i
      · intro j _ hj
        rw [ite_eq_right (fun h ↦ hj (hinj (h.trans hi.symm)))]
      · simp
    rw [hsum,ite_eq_left hi]
  · push Not at h
    simp [h]

theorem heldInterior_fit_equations_ae (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {holdA holdB : Bool} (hm : HeldInteriorFits s m holdA holdB)
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 ∧ q.2.2<q.2.1 →
      (∀ i ∈ Finset.range n, p.1<s.obs i ω ∧ s.obs i ω<p.2.1 ∧
          q.1<s.obs i ω ∧ s.obs i ω<q.2.1) ∧
      (if holdA then q.1=p.1 else (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹)) ∧
      (if holdB then q.2.1=p.2.1 else (∑ i ∈ Finset.range n,rightRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(q.2.1-s.obs i ω)⁻¹)) ∧
      |ecdf s n ω q.2.2-(q.2.2-q.1)/(q.2.1-q.1)|≤(n:ℝ)⁻¹ := by
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω ∈ Ioo p.1 p.2.1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x ↦ p.1 < x ∧ x < p.2.1) (by fun_prop)).mpr
      (law_support ha hb)
  filter_upwards [hm n hn,hsupp,sample_no_ties ha hb s] with ω hfit hx hinj
  let q := m.estimate n ω
  dsimp only
  intro hq
  have hcompare : likelihood (fun i : Fin n ↦ s.obs i ω) p ≤
      likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    hfit.2 ⟨⟨ha.trans hb,ha.le,hb.le⟩,fun _ ↦ rfl,fun _ ↦ rfl⟩
  have hpos : 0 < likelihood (fun i : Fin n ↦ s.obs i ω) q :=
    (Finset.prod_pos fun (i : Fin n) (_ : i ∈ Finset.univ) ↦ interior_density_positive
      ha hb (hx i).1 (hx i).2).trans_le hcompare
  have hfeas (i : Fin n) : q.1 < s.obs i ω ∧ s.obs i ω < q.2.1 := by
    have h := feasible_of_positive hpos i
    have hne1 : s.obs i ω ≠ q.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_left hq.1 hq.2 le_rfl hq.1.le,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    have hne2 : s.obs i ω ≠ q.2.1 := by
      intro he
      have hz : density q (s.obs i ω) = 0 := by
        rw [he,density_right hq.1 hq.2 hq.2.le le_rfl,sub_self,mul_zero]
      exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
    exact ⟨lt_of_le_of_ne h.1 hne1.symm,lt_of_le_of_ne h.2 hne2⟩
  have hleft : if holdA then q.1=p.1 else
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹) := by
    split_ifs with hA
    · exact hfit.1.2.1 hA
    · have h := heldInterior_left_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas
        (fun t ht ↦ hfit.2 ⟨⟨ht.trans hq.2,ht.le,hq.2.le⟩,fun h ↦ (hA h).elim,hfit.1.2.2⟩)
      rwa [Fin.sum_univ_eq_sum_range (fun i ↦ leftRem q (s.obs i ω)),
        Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω-q.1)⁻¹)] at h
  have hright : if holdB then q.2.1=p.2.1 else
      (∑ i ∈ Finset.range n,rightRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(q.2.1-s.obs i ω)⁻¹) := by
    split_ifs with hB
    · exact hfit.1.2.2 hB
    · have h := heldInterior_right_score_zero hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas
        (fun t ht ↦ hfit.2 ⟨⟨hq.1.trans ht,hq.1.le,ht.le⟩,hfit.1.2.1,fun h ↦ (hB h).elim⟩)
      rwa [Fin.sum_univ_eq_sum_range (fun i ↦ rightRem q (s.obs i ω)),
        Fin.sum_univ_eq_sum_range (fun i ↦ (q.2.1-s.obs i ω)⁻¹)] at h
  have hmode := heldInterior_mode_bound hn hq.1 hq.2 (fun i : Fin n ↦ s.obs i ω) hfeas
    (fun i j hij ↦ Fin.ext (hinj hij))
    (fun t ht ↦ hfit.2 ⟨⟨ht.1.trans ht.2,ht.1.le,ht.2.le⟩,hfit.1.2.1,hfit.1.2.2⟩)
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ (if s.obs i ω ≤ q.2.2 then 1 else 0 : ℝ))] at hmode
  refine ⟨fun i hi ↦ ⟨(hx i).1,(hx i).2,hfeas ⟨i,Finset.mem_range.mp hi⟩⟩,hleft,hright,?_⟩
  simpa [ecdf,countSet,Set.indicator_apply,div_eq_mul_inv,mul_comm,q] using hmode

theorem heldInterior_localization_point {a b c A B C : ℝ} {n : ℕ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (x : ℕ → ℝ) (F : ℝ)
    (hx : ∀ i ∈ Finset.range n,a<x i ∧ x i<b ∧ A<x i ∧ x i<B)
    {δ δa δb K U V J H r N : ℝ}
    (hδ : 0<δ) (hδa : 0<δa) (hδb : 0<δb)
    (hgap : δ≤c-a ∧ δ≤b-c ∧ δ≤C-A ∧ δ≤B-C)
    (hnear : |A-a|≤δa ∧ |B-b|≤δb ∧ (a+c)/2≤C ∧ C≤(b+c)/2)
    (hr : 0<r) (hN : 0<N) (hNr : N≤r)
    (hN2 : N^2=(n:ℝ)) (hK : 0<K) (hU : 0≤U) (hV : 0≤V)
    (hJ : 0<J) (hH : 0<H)
    (habsorb : 20/δ^2≤J)
    (hlarge : 2*V+8*U/δ^2 < H*K/r^2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)|≤ U/(4*(b-a)*N)+|C-c|/(4*(b-a)))
    (hcount : |F-(C-A)/(B-A)|≤ U/(4*(b-a)*N))
    (hleft : A=a ∨ (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(x i-A)⁻¹)
    (hright : B=b ∨ (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(B-x i)⁻¹)
    (hscoreA : |(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹)|≤V*r)
    (hscoreB : |(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹)|≤V*r)
    (hclearA : ∀ i ∈ Finset.range n,K/r≤x i-a)
    (hclearB : ∀ i ∈ Finset.range n,K/r≤b-x i)
    (hfixedA : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δa (x i-a))^2)
    (hfixedB : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δb (b-x i))^2)
    (hcritA : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(x i-a)⁻¹^2)
    (hcritB : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(b-x i)⁻¹^2) :
    r*|A-a|≤K ∧ r*|B-b|≤K ∧ N*|C-c|≤8*K+2*U := by
  let E := |A-a|+|B-b|
  let M := |C-c|
  have hE : 0≤E := by dsimp [E]; positivity
  have hM : 0≤M := abs_nonneg _
  have hw : 0<b-a := sub_pos.mpr (ha.trans hb)
  have hmode := mode_error_bound ha hb (hA.trans hB) hA.le hB.le hnear.2.2.1 hnear.2.2.2 hCDF hcount
  change M≤2*E+2*(b-a)*(U/(4*(b-a)*N)+M/(4*(b-a))+U/(4*(b-a)*N)) at hmode
  have hmode' : M≤4*E+2*U/N := by
    have he : 2*(b-a)*(U/(4*(b-a)*N)+M/(4*(b-a))+U/(4*(b-a)*N)) =
        U/N+M/2 := by field_simp; ring
    rw [he] at hmode
    rw [show 2*U/N=2*(U/N) by ring]
    linarith only [hmode]
  have htot : totalError (A,B,C) (a,b,c) ≤ 5*E+2*U/N := by
    change E+M≤_
    linarith
  have hrems := rem_sum_difference hδ (p:=(a,b,c)) (q:=(A,B,C))
    ⟨hgap.1,hgap.2.1⟩ ⟨hgap.2.2.1,hgap.2.2.2⟩ n x
  have hL := two_scale_inverse_change (d:=fun i ↦ x i-a) (z:=a-A)
    (fun i hi ↦ sub_pos.mpr (hx i hi).1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.1])
    hδa hJ.le hH.le (div_pos hK hr) (by simpa [abs_sub_comm] using hnear.1)
    hclearA hfixedA hcritA
  have hR := two_scale_inverse_change (d:=fun i ↦ b-x i) (z:=B-b)
    (fun i hi ↦ sub_pos.mpr (hx i hi).2.1)
    (fun i hi ↦ by linarith [(hx i hi).2.2.2])
    hδb hJ.le hH.le (div_pos hK hr) hnear.2.1 hclearB hfixedB hcritB
  have hLe : (fun i ↦ (x i-a+(a-A))⁻¹)=(fun i ↦ (x i-A)⁻¹) := by
    funext i; congr 1; ring
  have hRe : (fun i ↦ (b-x i+(B-b))⁻¹)=(fun i ↦ (B-x i)⁻¹) := by
    funext i; congr 1; ring
  rw [hLe,abs_sub_comm a A] at hL
  rw [hRe] at hR
  have hLU : |(∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(x i-a)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹) =
      ((∑ i ∈ Finset.range n,leftRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(x i-a)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.1 hscoreA)
  have hRU : |(∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
        (∑ i ∈ Finset.range n,(b-x i)⁻¹)| ≤ (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rw [show (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹) =
      ((∑ i ∈ Finset.range n,rightRem (A,B,C) (x i))-(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i)))+
      ((∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-(∑ i ∈ Finset.range n,(b-x i)⁻¹)) by ring]
    exact (abs_add_le _ _).trans (add_le_add hrems.2 hscoreB)
  have hLB : J*(n:ℝ)*|A-a|+H*min |A-a| (K/r) ≤
      (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rcases hleft with he|he
    · rw [he,sub_self,abs_zero,min_eq_left (div_nonneg hK.le hr.le),mul_zero,mul_zero,zero_add]
      rw [he] at hLU
      exact (abs_nonneg _).trans hLU
    · rw [← he] at hL
      exact hL.trans hLU
  have hRB : J*(n:ℝ)*|B-b|+H*min |B-b| (K/r) ≤
      (n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r := by
    rcases hright with he|he
    · rw [he,sub_self,abs_zero,min_eq_left (div_nonneg hK.le hr.le),mul_zero,mul_zero,zero_add]
      rw [he] at hRU
      exact (abs_nonneg _).trans hRU
    · rw [← he] at hR
      exact hR.trans hRU
  have hLower := add_le_add hLB hRB
  have hcoeff : (n:ℝ)*4*totalError (A,B,C) (a,b,c)/δ^2 ≤ J*(n:ℝ)*E+8*U/δ^2*N := by
    have hh := mul_le_mul_of_nonneg_left htot (show 0≤(n:ℝ)*4/δ^2 by positivity)
    have he : (n:ℝ)*4/δ^2*(5*E+2*U/N) =
        (20/δ^2)*(n:ℝ)*E+8*U/δ^2*N := by rw [←hN2]; field_simp; ring
    rw [he] at hh
    have h := mul_le_mul_of_nonneg_right habsorb (mul_nonneg (Nat.cast_nonneg n) hE)
    ring_nf at hh h ⊢
    linarith only [hh,h]
  have hmin : H*(min |A-a| (K/r)+min |B-b| (K/r)) ≤ 2*V*r+8*U/δ^2*N := by
    change J*(n:ℝ)*|A-a|+H*min |A-a| (K/r)+
      (J*(n:ℝ)*|B-b|+H*min |B-b| (K/r)) ≤
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r)+
      ((n:ℝ)*(2*totalError (A,B,C) (a,b,c)/δ^2)+V*r) at hLower
    dsimp [E] at hcoeff
    ring_nf at hLower hcoeff ⊢
    linarith only [hLower,hcoeff]
  have hlarge' : (2*V+8*U/δ^2)*r < H*(K/r) := by
    rw [show H*K/r^2=(H*(K/r))/r by ring] at hlarge
    exact (lt_div_iff₀ hr).mp hlarge
  have hsmallA : |A-a|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (B-b)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have hsmallB : |B-b|≤K/r := by
    by_contra! hn
    rw [min_eq_right hn.le] at hmin
    have h0 := mul_nonneg hH.le (le_min (abs_nonneg (A-a)) (div_nonneg hK.le hr.le))
    have h1 := mul_le_mul_of_nonneg_left hNr (show 0≤8*U/δ^2 by positivity)
    nlinarith only [hmin,h0,h1,hlarge']
  have h1 := (le_div_iff₀ hr).mp hsmallA
  have h2 := (le_div_iff₀ hr).mp hsmallB
  refine ⟨by linarith [mul_comm r |A-a|],by linarith [mul_comm r |B-b|],?_⟩
  have hN1 := mul_le_mul_of_nonneg_left hmode' hN.le
  have hN2' := mul_le_mul_of_nonneg_right hNr hE
  have hEq : N*(2*U/N)=2*U := by field_simp
  dsimp [E,M] at hN1 hN2'
  nlinarith only [hN1,hN2',hEq,h1,h2]

set_option maxHeartbeats 1200000 in
theorem heldInterior_localization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    {holdA holdB : Bool} (hm : HeldInteriorFits s m holdA holdB) (hc : Consistent P m.estimate p) :
    BoundedInProbability P (scaledError m p) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let ν := law (a,b,c)
  let := law_probability (p := (a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let r := rate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let W := b-a
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  let δ := min (c-a) (b-c)/4
  have hδ : 0<δ := div_pos (lt_min (sub_pos.mpr ha) (sub_pos.mpr hb)) (by norm_num)
  have hδ1 : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδ2 : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  let J := 20/δ^2+1
  have hJ : 0<J := by dsimp [J]; positivity
  let ka := 1/((b-a)*(c-a))
  let kb := 1/((b-a)*(b-c))
  have hka : 0<ka := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr ha))
  have hkb : 0<kb := div_pos (by norm_num) (mul_pos hW (sub_pos.mpr hb))
  let κ := min ka kb
  have hκ : 0<κ := lt_min hka hkb
  have hEdgeA := zero_left_edge (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  have hDensityA := zero_left_density (w:=b-a) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hDensityB := zero_left_density (w:=b-a) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  obtain ⟨δa,hδa,hfixedA⟩ := fixed_curvature_cutoff hEdgeA hDensityA (leftSample s) J hJ
  obtain ⟨δb,hδb,hfixedB⟩ := fixed_curvature_cutoff hEdgeB hDensityB (rightSample s) J hJ
  let ρ := min δ (min δa δb)
  have hρ : 0<ρ := lt_min hδ (lt_min hδa hδb)
  have hρδ : ρ≤δ := min_le_left _ _
  have hρa : ρ≤δa := (min_le_right _ _).trans (min_le_left _ _)
  have hρb : ρ≤δb := (min_le_right _ _).trans (min_le_right _ _)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  have hLA : BoundedInProbability P LA := by
    apply boundedInProbability_of_limit (left_critical_score ha hb s 0)
  have hLB : BoundedInProbability P LB := by
    apply boundedInProbability_of_limit (right_critical_score ha hb s 0)
  let L := 2/W
  let ε := 1/(4*W)
  have hL : 0≤L := div_nonneg (by norm_num) hW.le
  have hε : 0<ε := div_pos (by norm_num) (mul_pos (by norm_num) hW)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hη4 : 0<(η/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη2.ne',by simp⟩
  have hη8 : 0<((η/2)/2)/2 := ENNReal.div_pos_iff.mpr ⟨hη4.ne',by simp⟩
  obtain ⟨Va,hVa,hVaTail⟩ := hLA (((η/2)/2)/2) hη8
  obtain ⟨Vb,hVb,hVbTail⟩ := hLB (((η/2)/2)/2) hη8
  let V := max Va Vb+1
  have hV : 0≤V := by dsimp [V]; linarith [le_max_left Va Vb]
  obtain ⟨D,hD,hCDF⟩ := relative_ecdf_radius s c L ε hL hε (truth_cdf_lipschitz ha hb) hη4
  let U := 4*W*((2*ε+L)*D+1)
  have hU : 0≤U := by dsimp [U]; positivity
  let K := (2*V+8*U/δ^2+1)/(κ/8)
  have hK : 0<K := by dsimp [K]; positivity
  let bound := 8*K+2*U
  refine ⟨bound,by dsimp [bound]; positivity,?_⟩
  let Anear n := {ω | ρ≤dist (m.estimate n ω) (a,b,c)}
  have hNear : Tendsto (fun n ↦ P (Anear n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) ρ hρ
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  let Arem n := {ω | 1≤|RA n ω|}
  let Brem n := {ω | 1≤|RB n ω|}
  have hremA : Tendsto (fun n ↦ P (Arem n)) atTop (𝓝 0) := by
    simpa only [Arem,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 1 (by norm_num))
  have hremB : Tendsto (fun n ↦ P (Brem n)) atTop (𝓝 0) := by
    simpa only [Brem,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 1 (by norm_num))
  let Afixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δa (s.obs i ω-a))^2)<4*J*(n:ℝ)}
  let Bfixed n := {ω | (∑ i ∈ Finset.range n,(tailInverse δb (b-s.obs i ω))^2)<4*J*(n:ℝ)}
  have hfixedA' : Tendsto (fun n ↦ P (Afixed n)) atTop (𝓝 0) := hfixedA
  have hfixedB' : Tendsto (fun n ↦ P (Bfixed n)) atTop (𝓝 0) := hfixedB
  let Acrit n := {ω | (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2}
  let Bcrit n := {ω | (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2}
  have hcritA : Tendsto (fun n ↦ P (Acrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_left ka kb])]
    linarith [min_le_left ka kb]
  have hcritB : Tendsto (fun n ↦ P (Bcrit n)) atTop (𝓝 0) := by
    have h := (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) (κ/2) (by positivity))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
      (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    intro ω hw
    change (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2<κ/2 at hw
    change κ/2≤‖(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [min_le_right ka kb])]
    linarith [min_le_right ka kb]
  let Aclear n := {ω | ∃ i : Fin n,s.obs i ω-a≤K/r n}
  let Bclear n := {ω | ∃ i : Fin n,b-s.obs i ω≤K/r n}
  have hclearA : Tendsto (fun n ↦ P (Aclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) K hK)
  have hclearB : Tendsto (fun n ↦ P (Bclear n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) K hK)
  let Bad n := Anear n ∪ (Arem n ∪ (Brem n ∪ (Afixed n ∪ (Bfixed n ∪
    (Acrit n ∪ (Bcrit n ∪ (Aclear n ∪ Bclear n)))))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hNear (vanishing_union hremA (vanishing_union hremB
      (vanishing_union hfixedA' (vanishing_union hfixedB' (vanishing_union hcritA
        (vanishing_union hcritB (vanishing_union hclearA hclearB)))))))
  let Cbad n := {ω | ¬ ∀ x : ℝ,|ecdf s n ω x-ν.real (Iic x)|≤
    (2*ε+L)*D/N n+ε*|x-c|}
  let SbadA n := {ω | Va<‖LA n ω‖}
  let SbadB n := {ω | Vb<‖LB n ω‖}
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [eventually_ge_atTop (2:ℕ),hVaTail,hVbTail,
    hBad.eventually (Iio_mem_nhds hη2),hlog.eventually (eventually_gt_atTop (max 1 (8*J/κ)))] with
      n hn hsa hsb hbad hlogn
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := (le_max_left _ _).trans_lt hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hr2 : (r n)^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn'.le (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith)
  have hN1 : 1≤N n := by
    change 1≤Real.sqrt (n:ℝ)
    rw [← Real.sqrt_one]
    exact Real.sqrt_le_sqrt (by exact_mod_cast (show 1≤n by omega))
  have hsub : {ω | bound<‖scaledError m (a,b,c) n ω‖} ≤ᵐ[P]
      ((SbadA n ∪ SbadB n) ∪ Cbad n) ∪ Bad n := by
    filter_upwards [heldInterior_fit_equations_ae ha hb s m hm hn0] with ω hEq
    intro hbadfit
    by_contra hnot
    have hnS : ω∉(SbadA n ∪ SbadB n) ∧ ω∉Cbad n ∧ ω∉Bad n := by
      exact ⟨fun h ↦ hnot (Or.inl (Or.inl h)),fun h ↦ hnot (Or.inl (Or.inr h)),fun h ↦ hnot (Or.inr h)⟩
    have hgood : ω∉Anear n ∧ ω∉Arem n ∧ ω∉Brem n ∧ ω∉Afixed n ∧ ω∉Bfixed n ∧
        ω∉Acrit n ∧ ω∉Bcrit n ∧ ω∉Aclear n ∧ ω∉Bclear n := by
      simpa only [Bad,mem_union,not_or] using hnS.2.2
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<ρ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith [hna.2,hnc.1]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith [hnb.1,hnc.2]
    have hq1 : q.1<q.2.2 := by linarith
    have hq2 : q.2.2<q.2.1 := by linarith
    have hEq' := hEq ⟨hq1,hq2⟩
    have hscoreA : |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n|≤V := by
      have h1 : |RA n ω|≤1 := (lt_of_not_ge hgood.2.1).le
      have h2 : |LA n ω|≤Va := le_of_not_gt (fun h ↦ hnS.1 (Or.inl h))
      change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n+LA n ω|≤1 at h1
      have h := abs_sub (RA n ω) (LA n ω)
      rw [show RA n ω-LA n ω=((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n by dsimp [RA]; ring] at h
      dsimp [V]
      linarith [show |RA n ω|≤1 from (lt_of_not_ge hgood.2.1).le,le_max_left Va Vb]
    have hscoreB : |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n|≤V := by
      have h1 : |RB n ω|≤1 := (lt_of_not_ge hgood.2.2.1).le
      have h2 : |LB n ω|≤Vb := le_of_not_gt (fun h ↦ hnS.1 (Or.inr h))
      have h := abs_sub (RB n ω) (LB n ω)
      rw [show RB n ω-LB n ω=((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
          (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n by dsimp [RB]; ring] at h
      dsimp [V]
      linarith [le_max_right Va Vb]
    rw [abs_div,abs_of_pos hr] at hscoreA hscoreB
    have hFA : |ecdf s n ω q.2.2-ν.real (Iic q.2.2)|≤(2*ε+L)*D/N n+ε*|q.2.2-c| :=
      (not_not.mp hnS.2.1) q.2.2
    have hUeq : U/(4*(b-a)*N n)=((2*ε+L)*D+1)/N n := by
      dsimp only [U,W]
      have hw : b-a ≠ 0 := sub_ne_zero.mpr (ha.trans hb).ne'
      field_simp [hw,hN.ne']
    have hcdf' : |ecdf s n ω q.2.2-ν.real (Iic q.2.2)|≤
        U/(4*(b-a)*N n)+|q.2.2-c|/(4*(b-a)) := by
      rw [hUeq,show |q.2.2-c|/(4*(b-a))=ε*|q.2.2-c| by dsimp [ε,W]; ring]
      rw [show ((2*ε+L)*D+1)/N n=(2*ε+L)*D/N n+1/N n by ring]
      linarith only [hFA,div_nonneg (by norm_num : 0≤(1:ℝ)) hN.le]
    have hcount : |ecdf s n ω q.2.2-(q.2.2-q.1)/(q.2.1-q.1)|≤U/(4*(b-a)*N n) := by
      apply hEq'.2.2.2.trans
      rw [hUeq]
      have h1 : (n:ℝ)⁻¹≤(N n)⁻¹ := (inv_le_inv₀ hn' hN).mpr (by nlinarith)
      have h2 : (N n)⁻¹≤((2*ε+L)*D+1)/N n := by
        rw [← one_div]
        exact div_le_div_of_nonneg_right (by nlinarith [mul_nonneg (show 0≤2*ε+L by positivity) hD.le]) hN.le
      exact h1.trans h2
    have hH : 0<(κ/8)*(r n)^2 := mul_pos (by positivity) (sq_pos_of_pos hr)
    have hJcrit : 2*(J*(n:ℝ)+(κ/8)*(r n)^2)≤κ/2*(r n)^2 := by
      rw [hr2]
      have h := (div_lt_iff₀ hκ).mp ((le_max_right 1 (8*J/κ)).trans_lt hlogn)
      have h' := mul_le_mul_of_nonneg_right h.le hn'.le
      change 8*J*(n:ℝ) ≤ Real.log (n:ℝ)*κ*(n:ℝ) at h'
      nlinarith only [h']
    have hCritA : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.1))
    have hCritB : 2*(J*(n:ℝ)+(κ/8)*(r n)^2) ≤ ∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2 :=
      hJcrit.trans ((le_div_iff₀ (sq_pos_of_pos hr)).mp (le_of_not_gt hgood.2.2.2.2.2.2.1))
    have hlarge : 2*V+8*U/δ^2 < ((κ/8)*(r n)^2)*K/(r n)^2 := by
      rw [show ((κ/8)*(r n)^2)*K/(r n)^2=(κ/8)*K by field_simp]
      dsimp [K]
      field_simp [hκ.ne']
      <;> nlinarith
    have hh := heldInterior_localization_point ha hb hq1 hq2 (fun i ↦ s.obs i ω) (ecdf s n ω q.2.2)
      hEq'.1 hδ hδa hδb ⟨by linarith,by linarith,hgap1,hgap2⟩
      ⟨hnear.1.le.trans hρa,hnear.2.1.le.trans hρb,by linarith,by linarith⟩
      hr hN hNr hN2 hK hU hV hJ hH (by dsimp [J]; linarith) hlarge hcdf' hcount
      (by have h := hEq'.2.1; split_ifs at h <;> [exact Or.inl h; exact Or.inr h])
      (by have h := hEq'.2.2.1; split_ifs at h <;> [exact Or.inl h; exact Or.inr h])
      ((div_le_iff₀ hr).mp hscoreA) ((div_le_iff₀ hr).mp hscoreB)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (fun i hi ↦ (lt_of_not_ge (fun h ↦ hgood.2.2.2.2.2.2.2.2 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)).le)
      (le_of_not_gt hgood.2.2.2.1) (le_of_not_gt hgood.2.2.2.2.1) hCritA hCritB
    have hnorm : ‖scaledError m (a,b,c) n ω‖≤bound := by
      unfold scaledError
      rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
        abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN]
      exact max_le (hh.1.trans (by dsimp [bound]; linarith)) (max_le
        (hh.2.1.trans (by dsimp [bound]; linarith)) hh.2.2)
    exact not_lt_of_ge hnorm hbadfit
  have hCbad : P (Cbad n)<(η/2)/2 := hCDF n hn0
  have hS : P (SbadA n∪SbadB n)<(η/2)/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hsa hsb
  have hSC : P ((SbadA n∪SbadB n)∪Cbad n)<η/2 := by
    apply (measure_union_le _ _).trans_lt
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hS hCbad
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hSC hbad


/-- Remove the held-coordinate oracle components, keeping the mode. -/
def heldInteriorProject (holdA holdB : Bool) (z : Param) : Param :=
  (if holdA then 0 else z.1, if holdB then 0 else z.2.1, z.2.2)

set_option maxHeartbeats 1600000 in
theorem heldInterior_linearization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    {holdA holdB : Bool} (hm : HeldInteriorFits s m holdA holdB) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInMeasure P (fun n ω ↦ scaledError m p n ω-heldInteriorProject holdA holdB (oracleVector s n ω))
      atTop (fun _ ↦ 0) := by
  rcases p with ⟨a,b,c⟩
  change a<c at ha
  change c<b at hb
  let := law_probability (p:=(a,b,c)) ha hb
  let := law_probability (p := (0,b-a,c-a)) (sub_pos.mpr ha) (show c-a<b-a by linarith)
  let := law_probability (p := (0,b-a,b-c)) (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let W := b-a
  let ka := 1/(W*(c-a))
  let kb := 1/(W*(b-c))
  let M := max ka kb
  let κ := min ka kb
  let δ := min (c-a) (b-c)/4
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let r := rate
  have hW : 0<W := sub_pos.mpr (ha.trans hb)
  have hka : 0<ka := by dsimp [ka,W]; positivity
  have hkb : 0<kb := by dsimp [kb,W]; positivity
  have hM : 0<M := lt_of_lt_of_le hka (le_max_left _ _)
  have hκ : 0<κ := lt_min hka hkb
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hδa : 4*δ≤c-a := by dsimp [δ]; linarith [min_le_left (c-a) (b-c)]
  have hδb : 4*δ≤b-c := by dsimp [δ]; linarith [min_le_right (c-a) (b-c)]
  have hEdgeA := zero_left_edge (sub_pos.mpr ha) (show c-a<b-a by linarith)
  have hEdgeB := zero_left_edge (sub_pos.mpr hb) (show b-c<b-a by linarith)
  let LA n ω := Edge.score (law (0,b-a,c-a)) 2 (r n) n (fun i ↦ s.obs i ω-a) 0
  let LB n ω := Edge.score (law (0,b-a,b-c)) 2 (r n) n (fun i ↦ b-s.obs i ω) 0
  let RA n ω := ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω
  let RB n ω := ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω
  have hNinf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := by
    have hh := (Real.tendsto_sqrt_atTop.comp hlog).inv_tendsto_atTop
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hp : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    dsimp [N,r,rate,Function.comp_def] at *
    rw [Real.sqrt_mul hp.le]
    field_simp [Real.sqrt_pos.mpr hp |>.ne']
  apply tendstoInMeasure_iff_norm.mpr
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := ht (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let D := K*(2*(M+1)+1)+2
  have hD : 0<D := by dsimp [D]; positivity
  let t := min (1/2) (ε*κ/(4*D))
  have ht0 : 0<t := by dsimp [t]; positivity
  have ht2 : t≤1/2 := min_le_left _ _
  have htD : t*D≤ε*κ/4 := by
    have hh := (le_div_iff₀ (show 0<4*D by positivity)).mp (min_le_right (1/2:ℝ) (ε*κ/(4*D)))
    linarith only [hh]
  let Near n := {ω | δ≤dist (m.estimate n ω) (a,b,c)}
  let RemA n := {ω | t≤|RA n ω|}
  let RemB n := {ω | t≤|RB n ω|}
  let CritA n := {ω | t≤|(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|}
  let CritB n := {ω | t≤|(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|}
  let ClearA n := {ω | ∃ i : Fin n,s.obs i ω-a≤(K/t)/r n}
  let ClearB n := {ω | ∃ i : Fin n,b-s.obs i ω≤(K/t)/r n}
  let Inc n := {ω | ¬ ∀ x : ℝ, |x-c|≤K/N n →
        N n*|ecdfIncrement s n ω c x|≤ε/(4*W)}
  have hnNear : Tendsto (fun n ↦ P (Near n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_dist.mp hc) δ hδ
  have hnRemA : Tendsto (fun n ↦ P (RemA n)) atTop (𝓝 0) := by
    simpa only [RemA,RA,LA,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).1 t ht0)
  have hnRemB : Tendsto (fun n ↦ P (RemB n)) atTop (𝓝 0) := by
    simpa only [RemB,RB,LB,r,Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp (normalized_truth_scores ha hb s).2 t ht0)
  have hnCritA : Tendsto (fun n ↦ P (CritA n)) atTop (𝓝 0) := by
    simpa only [CritA,r,rate,ka,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (left_square_lln ha hb s) t ht0)
  have hnCritB : Tendsto (fun n ↦ P (CritB n)) atTop (𝓝 0) := by
    simpa only [CritB,r,rate,kb,W,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (right_square_lln ha hb s) t ht0)
  have hnClearA : Tendsto (fun n ↦ P (ClearA n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeA (leftSample s) (K/t) (div_pos hK ht0))
  have hnClearB : Tendsto (fun n ↦ P (ClearB n)) atTop (𝓝 0) :=
    vanishing_measure_of_real (Edge.Gaussian.critical_clearance hEdgeB (rightSample s) (K/t) (div_pos hK ht0))
  have hnInc : Tendsto (fun n ↦ P (Inc n)) atTop (𝓝 0) :=
    local_ecdf_increment s c (2/W) K (by positivity) hK (truth_cdf_lipschitz ha hb) (div_pos hε (by positivity))
  let Bad n := Near n ∪ (RemA n ∪ (RemB n ∪ (CritA n ∪ (CritB n ∪
       (ClearA n ∪ (ClearB n ∪ Inc n))))))
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) :=
    vanishing_union hnNear (vanishing_union hnRemA (vanishing_union hnRemB
      (vanishing_union hnCritA (vanishing_union hnCritB
        (vanishing_union hnClearA (vanishing_union hnClearB hnInc))))))
  have hmodeSmall : Tendsto (fun n ↦ W*(N n)⁻¹+2*K*(N n/r n)+W*M*K^2*(N n)⁻¹) atTop (𝓝 0) := by
    have h := ((tendsto_const_nhds (x:=W)).mul hNinf.inv_tendsto_atTop).add
      ((tendsto_const_nhds (x:=2*K)).mul hratio) |>.add
      ((tendsto_const_nhds (x:=W*M*K^2)).mul hNinf.inv_tendsto_atTop)
    simpa using h
  filter_upwards [eventually_ge_atTop (2:ℕ),hTail,hBad.eventually (Iio_mem_nhds hη2),
    hlog.eventually (eventually_gt_atTop (1:ℝ)),
    hratio.eventually (Iio_mem_nhds (show 0<t*δ^2/(6*K) by positivity)),
    hmodeSmall.eventually (Iio_mem_nhds (show 0<ε/2 by positivity))] with n hn htail hbad hlogn hrat hmode
  have hn0 : 0<n := by omega
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hN : 0<N n := Real.sqrt_pos.mpr hn'
  have hlog1 : 1<Real.log (n:ℝ) := hlogn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hn' (by linarith))
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hn'.le
  have hNr : N n≤r n := Real.sqrt_le_sqrt (by nlinarith only [mul_le_mul_of_nonneg_left hlog1.le hn'.le])
  have hsub : {ω | ε≤‖scaledError m (a,b,c) n ω-heldInteriorProject holdA holdB (oracleVector s n ω)-0‖} ≤ᵐ[P]
      ({ω | K0<‖scaledError m (a,b,c) n ω‖} ∪ Bad n) := by
    filter_upwards [heldInterior_fit_equations_ae ha hb s m hm hn0] with ω heq
    intro hfail
    by_contra hnot
    have hgood : ω∉Near n ∧ ω∉RemA n ∧ ω∉RemB n ∧ ω∉CritA n ∧
        ω∉CritB n ∧ ω∉ClearA n ∧ ω∉ClearB n ∧ ω∉Inc n := by
      have hh : ω∉Bad n := fun h ↦ hnot (Or.inr h)
      simpa only [Bad,mem_union,not_or] using hh
    let q := m.estimate n ω
    have hnear : dist q (a,b,c)<δ := lt_of_not_ge hgood.1
    rw [Prod.dist_eq,Prod.dist_eq,max_lt_iff,max_lt_iff,Real.dist_eq,Real.dist_eq,Real.dist_eq] at hnear
    change |q.1-a|<δ ∧ |q.2.1-b|<δ ∧ |q.2.2-c|<δ at hnear
    have hna := abs_lt.mp hnear.1
    have hnb := abs_lt.mp hnear.2.1
    have hnc := abs_lt.mp hnear.2.2
    have hgap1 : δ≤q.2.2-q.1 := by linarith only [hna.2,hnc.1,hδa,hδ]
    have hgap2 : δ≤q.2.1-q.2.2 := by linarith only [hnb.1,hnc.2,hδb,hδ]
    have hq1 : q.1<q.2.2 := by linarith only [hgap1,hδ]
    have hq2 : q.2.2<q.2.1 := by linarith only [hgap2,hδ]
    have heq' := heq ⟨hq1,hq2⟩
    have hbox : ‖scaledError m (a,b,c) n ω‖≤K := (le_of_not_gt (fun hh ↦ hnot (Or.inl hh))).trans (by dsimp [K]; linarith)
    unfold scaledError at hbox
    rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs,
      abs_mul,abs_mul,abs_mul,abs_of_pos hr,abs_of_pos hN,max_le_iff,max_le_iff] at hbox
    have hBA : |q.1-a|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.1])
    have hBB : |q.2.1-b|≤K/r n := (le_div_iff₀ hr).mpr (by linarith only [hbox.2.1])
    have hBC : |q.2.2-c|≤K/N n := (le_div_iff₀ hN).mpr (by linarith only [hbox.2.2])
    have htot : totalError q (a,b,c)≤3*K/N n := by
      have h := div_le_div_of_nonneg_left hK.le hN hNr
      change |q.1-a|+|q.2.1-b|+|q.2.2-c|≤3*K/N n
      rw [show 3*K/N n=3*(K/N n) by ring]
      linarith only [hBA,hBB,hBC,h]
    have hpδ : δ≤((a,b,c):Param).2.2-((a,b,c):Param).1 ∧ δ≤((a,b,c):Param).2.1-((a,b,c):Param).2.2 := by
      change δ≤c-a ∧ δ≤b-c
      exact ⟨by linarith only [hδa,hδ],by linarith only [hδb,hδ]⟩
    have hrem := rem_sum_difference hδ hpδ
      ⟨hgap1,hgap2⟩ n (fun i ↦ s.obs i ω)
    have hsmallRem : (n:ℝ)*(2*totalError q (a,b,c)/δ^2)/r n≤t := by
      have hh := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left htot (by norm_num : 0≤(2:ℝ))) (sq_nonneg δ)
      have hh' := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hh hn'.le) hr.le
      refine hh'.trans ?_
      have he : (n:ℝ)*(2*(3*K/N n)/δ^2)/r n=(6*K/δ^2)*(N n/r n) := by
        rw [← hN2]
        field_simp [hN.ne']
        <;> ring
      rw [he]
      have ht' := (lt_div_iff₀ (show 0<6*K by positivity)).mp hrat
      rw [show 6*K/δ^2*(N n/r n)=(6*K*(N n/r n))/δ^2 by ring]
      apply (div_le_iff₀ (sq_pos_of_pos hδ)).mpr
      nlinarith only [ht']
    have hclearA (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(s.obs i ω-a) := by
      have hh : (K/t)/r n < s.obs i ω-a :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < s.obs i ω-a by rwa [div_right_comm])
      linarith only [he]
    have hclearB (i : ℕ) (hi : i∈Finset.range n) : K/r n≤t*(b-s.obs i ω) := by
      have hh : (K/t)/r n < b-s.obs i ω :=
        lt_of_not_ge (fun hh ↦ hgood.2.2.2.2.2.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have he := (div_lt_iff₀ ht0).mp (show K/r n/t < b-s.obs i ω by rwa [div_right_comm])
      linarith only [he]
    have hcritA : |(∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2-ka|≤t :=
      (lt_of_not_ge hgood.2.2.2.1).le
    have hcritB : |(∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2-kb|≤t :=
      (lt_of_not_ge hgood.2.2.2.2.1).le
    have hqA := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1)
      (z:=a-q.1) (fun i hi ↦ (by rw [abs_sub_comm]; exact hBA.trans (hclearA i hi)))
    have hqB := secant_square_bound hr ht0.le ht2 (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1)
      (z:=q.2.1-b) (fun i hi ↦ hBB.trans (hclearB i hi))
    have hcoefA : |(∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2-ka|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((s.obs i ω-a)*(s.obs i ω-a+(a-q.1)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2) ka
      have hq := (abs_le.mp hcritA).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_left ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqA,hcritA,hq']
    have hcoefB : |(∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2-kb|≤t*(2*(M+1)+1) := by
      have hh := abs_sub_le ((∑ i ∈ Finset.range n,((b-s.obs i ω)*(b-s.obs i ω+(q.2.1-b)))⁻¹)/(r n)^2)
        ((∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2) kb
      have hq := (abs_le.mp hcritB).2
      have hq' := mul_le_mul_of_nonneg_left (show (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(r n)^2≤M+1 by
        linarith only [hq,le_max_right ka kb,ht2]) (show 0≤2*t by positivity)
      nlinarith only [hh,hqB,hcritB,hq']
    have hRA : |RA n ω|≤t := (lt_of_not_ge hgood.2.1).le
    have hRB : |RB n ω|≤t := (lt_of_not_ge hgood.2.2.1).le
    have hmulA : |r n*(a-q.1)|≤K := by rw [abs_mul,abs_of_pos hr,abs_sub_comm]; exact hbox.1
    have hmulB : |r n*(q.2.1-b)|≤K := by rw [abs_mul,abs_of_pos hr]; exact hbox.2.1
    have hboundA : |r n*(q.1-a)-(if holdA then 0 else -(1/ka)*LA n ω)|≤ε/4 := by
      have hEqA := heq'.2.1
      split_ifs with hA
      · simp only [hA,if_true] at hEqA
        rw [hEqA,sub_self,mul_zero,sub_zero,abs_zero]
        positivity
      · simp only [hA,if_false] at hEqA
        have hlinA := inverse_linearization_point hr hka (z:=a-q.1) (S:=LA n ω)
          (R0:=∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))
          (R1:=∑ i ∈ Finset.range n,leftRem q (s.obs i ω))
          (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.1])
          (by rw [hEqA]; congr 1; ext i; congr 1; ring)
        have hrawA : |r n*(a-q.1)-LA n ω/ka|≤ε/4 := by
          apply hlinA.trans
          apply (div_le_iff₀ hka).mpr
          have hh := mul_le_mul hmulA hcoefA (abs_nonneg _) hK.le
          have hrm := (div_le_div_of_nonneg_right hrem.1 hr.le).trans hsmallRem
          have hh' := mul_le_mul_of_nonneg_left (min_le_left ka kb) (show 0≤ε/4 by positivity)
          change |((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
            (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/r n + LA n ω|≤t at hRA
          dsimp only [D] at htD
          nlinarith only [hh,hrm,hRA,htD,hh']
        have he : r n*(q.1-a)-(-(1/ka)*LA n ω)= -(r n*(a-q.1)-LA n ω/ka) := by ring
        rw [he,abs_neg]
        exact hrawA
    have hboundB : |r n*(q.2.1-b)-(if holdB then 0 else (1/kb)*LB n ω)|≤ε/4 := by
      have hEqB := heq'.2.2.1
      split_ifs with hB
      · simp only [hB,if_true] at hEqB
        rw [hEqB,sub_self,mul_zero,sub_zero,abs_zero]
        positivity
      · simp only [hB,if_false] at hEqB
        have hlinB := inverse_linearization_point hr hkb (z:=q.2.1-b) (S:=LB n ω)
          (R0:=∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))
          (R1:=∑ i ∈ Finset.range n,rightRem q (s.obs i ω))
          (fun i hi ↦ sub_pos.mpr (heq'.1 i hi).2.1) (fun i hi ↦ by linarith only [(heq'.1 i hi).2.2.2])
          (by rw [hEqB]; congr 1; ext i; congr 1; ring)
        have hrawB : |r n*(q.2.1-b)-LB n ω/kb|≤ε/4 := by
          apply hlinB.trans
          apply (div_le_iff₀ hkb).mpr
          have hh := mul_le_mul hmulB hcoefB (abs_nonneg _) hK.le
          have hrm := (div_le_div_of_nonneg_right hrem.2 hr.le).trans hsmallRem
          have hh' := mul_le_mul_of_nonneg_left (min_le_right ka kb) (show 0≤ε/4 by positivity)
          change |((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
            (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/r n + LB n ω|≤t at hRB
          dsimp only [D] at htD
          nlinarith only [hh,hrm,hRB,htD,hh']
        have he : r n*(q.2.1-b)-(1/kb)*LB n ω=r n*(q.2.1-b)-LB n ω/kb := by ring
        rwa [he]
    have hinc := (not_not.mp hgood.2.2.2.2.2.2.2) q.2.2 hBC
    have hmodeL := mode_linearization_point ha hb hq1 hq2
      (show a≤q.2.2 by linarith only [hnc.1,hδa,hδ])
      (show q.2.2≤b by linarith only [hnc.2,hδb,hδ])
      (N n) hN.le (F:=ecdf s n ω q.2.2) (Fc:=ecdf s n ω c)
      (inc:=ecdfIncrement s n ω c q.2.2) rfl
    have hcount := mul_le_mul_of_nonneg_left heq'.2.2.2 (show 0≤W*N n by positivity)
    have hcount' : W*N n*(n:ℝ)⁻¹=W*(N n)⁻¹ := by rw [← hN2]; field_simp
    rw [hcount'] at hcount
    have hends := mul_le_mul_of_nonneg_left (add_le_add hBA hBB) hN.le
    have hends' : N n*(K/r n+K/r n)=2*K*(N n/r n) := by ring
    rw [hends'] at hends
    have hmodeInc := mul_le_mul_of_nonneg_left hinc hW.le
    have hmodeInc' : W*(ε/(4*W))=ε/4 := by field_simp
    rw [hmodeInc'] at hmodeInc
    have hsq : (q.2.2-c)^2≤(K/N n)^2 := by
      rw [← sq_abs (q.2.2-c)]
      exact pow_le_pow_left₀ (abs_nonneg _) hBC 2
    have hquad := mul_le_mul_of_nonneg_left hsq (show 0≤W*N n*M by positivity)
    have hquad' : W*N n*M*(K/N n)^2=W*M*K^2*(N n)⁻¹ := by field_simp
    rw [hquad'] at hquad
    have hboundC : |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))|<ε := by
      change |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))|≤_ at hmodeL
      nlinarith only [hmodeL,hcount,hends,hmodeInc,hquad,hmode,show 0<ε from hε]
    have haSlope : 2/leftSlope (a,b,c)=1/ka := by unfold leftSlope; dsimp [ka,W]; field_simp
    have hbSlope : 2/rightSlope (a,b,c)=1/kb := by unfold rightSlope; dsimp [kb,W]; field_simp
    change ε≤‖scaledError m (a,b,c) n ω-heldInteriorProject holdA holdB (oracleVector s n ω)-0‖ at hfail
    rw [sub_zero] at hfail
    unfold scaledError heldInteriorProject oracleVector at hfail
    rw [Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs] at hfail
    change ε≤max |r n*(q.1-a)-(if holdA then 0 else -(2/leftSlope (a,b,c))*LA n ω)|
      (max |r n*(q.2.1-b)-(if holdB then 0 else (2/rightSlope (a,b,c))*LB n ω)|
        |N n*(q.2.2-c)-((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω|) at hfail
    rw [haSlope,hbSlope,mode_oracle_identity ha hb s hn0 ω] at hfail
    have hc' : |N n*(q.2.2-c)-(-(b-a)*Real.sqrt (n:ℝ)*(ecdf s n ω c-(law (a,b,c)).real (Iic c)))|=
      |N n*(q.2.2-c)+W*N n*(ecdf s n ω c-(law (a,b,c)).real (Iic c))| := by congr 1; dsimp [W,N]; ring
    rw [hc'] at hfail
    exact not_le_of_gt (max_lt (lt_of_le_of_lt hboundA (by linarith)) (max_lt (lt_of_le_of_lt hboundB (by linarith)) hboundC)) hfail
  apply le_of_lt
  apply (measure_mono_ae hsub).trans_lt
  apply (measure_union_le _ _).trans_lt
  simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad


theorem heldInteriorProject_continuous (holdA holdB : Bool) :
    Continuous (heldInteriorProject holdA holdB) := by
  cases holdA <;> cases holdB <;> unfold heldInteriorProject <;> simp only [Bool.false_eq_true,if_false,if_true] <;> fun_prop

/-- Actual held-coordinate global mixed-rate likelihood limit. Holding an
endpoint deletes only its own critical direction; the surviving endpoint
and mode have the same independent Gaussian laws as in the full model. -/
theorem heldInterior_joint_limit (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    {holdA holdB : Bool} (hm : HeldInteriorFits s m holdA holdB) :
    TendstoInDistribution (scaledError m p) atTop id (fun _ ↦ P)
      ((limitLaw p).map (heldInteriorProject holdA holdB)) := by
  let f := heldInteriorProject holdA holdB
  have hf := heldInteriorProject_continuous holdA holdB
  let Q := (limitLaw p).map f
  let : IsProbabilityMeasure Q :=
    (Measure.isProbabilityMeasure_map_iff hf.measurable.aemeasurable).mpr inferInstance
  have H := (joint_score_limit ha hb s).continuous_comp hf
  have h : TendstoInDistribution (fun n ω ↦ f (oracleVector s n ω))
      atTop id (fun _ ↦ P) Q := by
    refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have hh := H.tendsto
    have he : (⟨(limitLaw p).map (f ∘ id),inferInstance⟩ : ProbabilityMeasure Param)=
        ⟨Q.map id,inferInstance⟩ := Subtype.ext (by simp [Q])
    rw [← he]
    exact hh
  have hc := heldInterior_consistency ha hb s m hm
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    unfold scaledError
    have h := m.measurable_estimate n
    fun_prop
  · exact heldInterior_linearization ha hb s m hm hc (heldInterior_localization ha hb s m hm hc)

/-- Left endpoint held: the remaining upper endpoint is critical, and
the mode is root-n with an independent Gaussian limit. -/
theorem heldLeft_freeMode_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : HeldInteriorFits s m true false) :
    TendstoInDistribution (fun n ω ↦
      (rate n*((m.estimate n ω).2.1-b),
       Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-c)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)*(b-c)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal)) := by
  have H := (heldInterior_joint_limit ha hb s m hm).continuous_comp
    (g:=Prod.snd) continuous_snd
  have hmap : ((limitLaw (a,b,c)).map (heldInteriorProject true false)).map Prod.snd =
      (gaussianReal 0 ((b-a)*(b-c)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal) := by
    rw [Measure.map_map measurable_snd (heldInteriorProject_continuous true false).measurable]
    have he : Prod.snd ∘ heldInteriorProject true false = (Prod.snd : Param→ℝ×ℝ) := rfl
    rw [he]
    unfold limitLaw
    rw [Measure.map_snd_prod,measure_univ,one_smul]
    have h : 2/rightSlope (a,b,c)=(b-a)*(b-c) := by
      unfold rightSlope
      dsimp
      field_simp
    rw [h]
  refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := H.tendsto
  simp only [Function.comp_id] at hh
  have he : (⟨((limitLaw (a,b,c)).map (heldInteriorProject true false)).map Prod.snd,inferInstance⟩ :
    ProbabilityMeasure (ℝ×ℝ))=⟨_,inferInstance⟩ := Subtype.ext hmap
  rw [he] at hh
  simp only [Measure.map_id]
  apply hh.congr
  intro n
  apply Subtype.ext
  rfl

/-- Right endpoint held: the remaining lower endpoint is critical, and
the mode is root-n with an independent Gaussian limit. -/
theorem heldRight_freeMode_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : HeldInteriorFits s m false true) :
    TendstoInDistribution (fun n ω ↦
      (rate n*((m.estimate n ω).1-a),
       Real.sqrt (n:ℝ)*((m.estimate n ω).2.2-c)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 ((b-a)*(c-a)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal)) := by
  let f : Param→ℝ×ℝ := fun z ↦ (z.1,z.2.2)
  have hf : Continuous f := by unfold f; fun_prop
  have H := (heldInterior_joint_limit ha hb s m hm).continuous_comp hf
  have hmap : ((limitLaw (a,b,c)).map (heldInteriorProject false true)).map f =
      (gaussianReal 0 ((b-a)*(c-a)).toNNReal).prod
        (gaussianReal 0 ((c-a)*(b-c)).toNNReal) := by
    rw [Measure.map_map hf.measurable (heldInteriorProject_continuous false true).measurable]
    have he : f ∘ heldInteriorProject false true = Prod.map id Prod.snd := rfl
    rw [he]
    unfold limitLaw
    rw [← Measure.map_prod_map _ _ measurable_id measurable_snd,Measure.map_id,
      Measure.map_snd_prod,measure_univ,one_smul]
    have h : 2/leftSlope (a,b,c)=(b-a)*(c-a) := by
      unfold leftSlope
      dsimp
      field_simp
    rw [h]
  refine ⟨H.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := H.tendsto
  simp only [Function.comp_id] at hh
  have he : (⟨((limitLaw (a,b,c)).map (heldInteriorProject false true)).map f,inferInstance⟩ :
    ProbabilityMeasure (ℝ×ℝ))=⟨_,inferInstance⟩ := Subtype.ext hmap
  rw [he] at hh
  simp only [Measure.map_id]
  apply hh.congr
  intro n
  apply Subtype.ext
  rfl

end Asymptotics.Endpoint.Triang
end
