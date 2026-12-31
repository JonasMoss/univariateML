module

public import Asymptotics.Families.FKMLStrong
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
import all UnivariateML.Family.Endpoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML with both shapes held at one

The closed support convention determines the full maximizing set. One
pair of exponential spacings drives all three physical fits jointly.

## Deviations
The joint law holds both shapes at one. The held-scale result allows free shapes.
With scale held the result describes
the endpoints of the maximizing interval, without imposing a tie rule.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform

def param (m s : ℝ) : Chart := ((m,s),1,1)

variable {m s x : ℝ}

theorem mem (m : ℝ) (hs : 0 < s) : param m s ∈ domain := by
  norm_num [param,domain,hs]

private theorem pos (hs : 0 < s) :
    0 < density x (param m s) ↔ x ∈ Icc (m-s) (m+s) := by
  rw [density_pos_iff (mem m hs)]
  norm_num [param,side,← le_iff_lt_or_eq]
  constructor <;> rintro ⟨h,k⟩ <;> constructor <;> linarith

private theorem value (h : 0 < density x (param m s)) :
    density x (param m s) = (2*s)⁻¹ := by
  unfold density at *
  split
  · norm_num [weight,param,mul_comm]
  split
  · rfl
  rename_i hn hc
  rw [dite_eq_right hn,ite_eq_right hc] at h
  exact (lt_irrefl _ h).elim

theorem law_eq (m : ℝ) (hs : 0 < s) :
    Strong.law (param m s) = uniformLaw (m-s) (m+s) := by
  have he : (fun x ↦ ENNReal.ofReal (density x (param m s))) =ᵐ[volume]
      (Ioo (m-s) (m+s)).indicator (fun _ ↦ (ENNReal.ofReal (2*s))⁻¹) := by
    have hn (a : ℝ) : ∀ᵐ x ∂volume, x ≠ a := by simp [ae_iff]
    filter_upwards [hn (m-s),hn (m+s)] with x hl hu
    by_cases h : x ∈ Ioo (m-s) (m+s)
    · rw [indicator_of_mem h,value ((pos hs).mpr ⟨h.1.le,h.2.le⟩),
        ENNReal.ofReal_inv_of_pos (by positivity)]
    have hz : density x (param m s) = 0 := by
      refine le_antisymm (le_of_not_gt fun hp ↦ h ?_) (density_nonneg (mem m hs) x)
      have hx := (pos hs).mp hp
      exact ⟨hx.1.lt_of_ne hl.symm,hx.2.lt_of_ne hu⟩
    rw [indicator_of_notMem h,hz,ENNReal.ofReal_zero]
  rw [Strong.law,withDensity_congr_ae he,withDensity_indicator measurableSet_Ioo,
    withDensity_const,uniformLaw,show m+s-(m-s) = 2*s by ring]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  (z : IIDSample P ν) {n : ℕ} {w : Ω}

def fits (M S : Option ℝ) (n : ℕ) (w : Ω) (a b : ℝ) : Prop :=
  let K := domain ∩ holds M S (some 1) (some 1)
  param a b ∈ K ∧ IsMaxOn (extendedTotal z logE n w) K (param a b)

private def prodL (n : ℕ) (w : Ω) (q : Chart) :=
  ∏ i : Fin n, density (z.obs i w) q

private theorem cover (hn : 0 < n) (hs : 0 < s) :
    0 < prodL z n w (param m s) ↔
      m-s ≤ sampleMin z n w ∧ sampleMax z n w ≤ m+s := by
  let y := fun i : Fin n ↦ z.obs i w
  rw [sampleMin_eq_fin z hn,sampleMax_eq_fin z hn]
  obtain ⟨hl,i,hi⟩ := UnivariateML.Endpoint.min_spec hn y
  obtain ⟨hu,j,hj⟩ := UnivariateML.Endpoint.max_spec hn y
  constructor
  · intro h
    have h' (k : Fin n) := (density_pos_iff (mem m hs)).mpr
      ((product_pos_iff y (mem m hs)).mp h k)
    exact ⟨hi ▸ ((pos hs).mp (h' i)).1, hj ▸ ((pos hs).mp (h' j)).2⟩
  rintro ⟨ha,hb⟩
  exact Finset.prod_pos fun k _ ↦ (pos hs).mpr ⟨ha.trans (hl k),(hu k).trans hb⟩

private theorem prod_eq (hs : 0 < s) (h : 0 < prodL z n w (param m s)) :
    prodL z n w (param m s) = ((2*s)⁻¹)^n := by
  have hv (i : Fin n) := value ((density_pos_iff (mem m hs)).mpr
    ((product_pos_iff (fun j : Fin n ↦ z.obs j w) (mem m hs)).mp h i))
  simp [prodL,hv]

private theorem optimum {M S : Option ℝ} {c r : ℝ} (hn : 0 < n)
    (hc : c ∈ allowed M) (hr : r ∈ allowed S) (hrp : 0 < r)
    (hl : c - r ≤ sampleMin z n w) (hu : sampleMax z n w ≤ c + r)
    (least : ∀ a ∈ allowed M, ∀ b ∈ allowed S, a - b ≤ sampleMin z n w →
      sampleMax z n w ≤ a + b → r ≤ b) (a b : ℝ) :
    fits z M S n w a b ↔ a ∈ allowed M ∧ b = r ∧
      a-r ≤ sampleMin z n w ∧ sampleMax z n w ≤ a+r := by
  let K := domain ∩ holds M S (some 1) (some 1)
  have hK (u v : ℝ) : param u v ∈ K ↔ 0 < v ∧ u ∈ allowed M ∧ v ∈ allowed S := by
    norm_num [K,domain,holds,param,allowed]
  have ht : 0 < prodL z n w (param c r) := (cover z hn hrp).mpr ⟨hl,hu⟩
  have he (u v : ℝ) (hv : 0 < v) (hp : 0 < prodL z n w (param u v)) :
      r ≤ v → prodL z n w (param u v) ≤ prodL z n w (param c r) := by
    rw [prod_eq z hv hp,prod_eq z hrp ht]
    intro h
    exact pow_le_pow_left₀ (by positivity) (inv_anti₀ (by positivity) (by linarith)) _
  have eqL : extendedTotal z logE n w = fun q ↦ ∑ i : Fin n, logE (z.obs i w) q := by
    funext q
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (z.obs i w) q) n).symm
  have eqM (hk : param a b ∈ K) :
      IsMaxOn (extendedTotal z logE n w) K (param a b) ↔
        IsMaxOn (prodL z n w) K (param a b) := by
    rw [eqL]
    exact max_log_iff inter_subset_left hk (fun i : Fin n ↦ z.obs i w)
  constructor
  · rintro ⟨hk,hm⟩
    obtain ⟨hb,ha,hb'⟩ := (hK a b).mp hk
    have h := isMaxOn_iff.mp ((eqM hk).mp hm) _ ((hK c r).mpr ⟨hrp,hc,hr⟩)
    have hp := ht.trans_le h
    obtain ⟨l,u⟩ := (cover z hn hb).mp hp
    have hbr := least a ha b hb' l u
    have hrev : b ≤ r := by
      by_contra! hlt
      rw [prod_eq z hb hp,prod_eq z hrp ht] at h
      exact h.not_gt (pow_lt_pow_left₀ (inv_strictAnti₀ (by positivity)
        (by linarith : 2*r < 2*b)) (by positivity) hn.ne')
    obtain rfl := hbr.antisymm hrev
    exact ⟨ha,rfl,l,u⟩
  rintro ⟨ha,rfl,l,u⟩
  have hk := (hK a b).mpr ⟨hrp,ha,hr⟩
  refine ⟨hk,(eqM hk).mpr (isMaxOn_iff.mpr ?_)⟩
  rintro ⟨⟨d,t⟩,f,g⟩ hq
  have hf : f = 1 := hq.2.2.1
  have hg : g = 1 := hq.2.2.2
  subst f g
  obtain ⟨htp,hd,ht'⟩ := (hK d t).mp hq
  have hp := (cover z hn hrp (m := a)).mpr ⟨l,u⟩
  rw [prod_eq z hrp hp,← prod_eq z hrp ht]
  by_cases h : 0 < prodL z n w (param d t)
  · obtain ⟨l',u'⟩ := (cover z hn htp).mp h
    exact he d t htp h (least d hd t ht' l' u')
  exact (le_of_not_gt h).trans ht.le

variable [IsProbabilityMeasure P]

/-- Exact maximizing sets for both free, location held, and scale held,
simultaneously for every sample size at least two. -/
theorem argmax (hs : 0 < s) (y : IIDSample P (Strong.law (param m s))) :
    ∀ᵐ w ∂P, ∀ n ≥ 2, ∀ a b : ℝ,
      let l := sampleMin y n w
      let u := sampleMax y n w
      (fits y none none n w a b ↔ a = (l+u)/2 ∧ b = (u-l)/2) ∧
      (fits y (some m) none n w a b ↔ a = m ∧ b = max (m-l) (u-m)) ∧
      (fits y none (some s) n w a b ↔ a ∈ Icc (u-s) (l+s) ∧ b = s) := by
  let := Strong.probability (mem m hs)
  let : NullSingletonClass (Strong.law (param m s)) := by unfold Strong.law; infer_instance
  filter_upwards [distinct_of_atomless y,StrongExcludes.observations y
    (Strong.positive (mem m hs))] with w hw hx n hn a b
  have hn' : 0 < n := by omega
  have hlt : sampleMin y n w < sampleMax y n w := by
    rw [sampleMin_eq_fin y hn',sampleMax_eq_fin y hn',UnivariateML.Endpoint.extrema_lt_iff]
    exact ⟨⟨0,hn'⟩,⟨1,by omega⟩,fun e ↦ Nat.zero_ne_one (hw e)⟩
  have h := (cover y hn' (w := w) (m := m) hs).mp (Finset.prod_pos fun i _ ↦ hx i)
  let l := sampleMin y n w
  let u := sampleMax y n w
  change l < u at hlt
  change m-s ≤ l ∧ u ≤ m+s at h
  dsimp only
  refine ⟨?_,?_,?_⟩
  · rw [optimum y hn' (M := none) (S := none) (c := (l+u)/2) (r := (u-l)/2)
      trivial trivial (by linarith) (by change _ ≤ l; linarith) (by change u ≤ _; linarith)
      (by intros; linarith)]
    change (_ ∧ b = (u-l)/2 ∧ _ ≤ l ∧ u ≤ _) ↔ a = (l+u)/2 ∧ b = (u-l)/2
    constructor
    · rintro ⟨_,e,hl,hu⟩
      exact ⟨by linarith,e⟩
    rintro ⟨e,hb⟩
    exact ⟨trivial,hb,by linarith,by linarith⟩
  · have hl := le_max_left (m-l) (u-m)
    have hu := le_max_right (m-l) (u-m)
    rw [optimum y hn' (M := some m) (S := none) (c := m) (r := max (m-l) (u-m))
      rfl trivial (by linarith) (by change _ ≤ l; linarith) (by change u ≤ _; linarith)
      (by
        intro d hd t _ ht ht'
        change d = m at hd
        change d-t ≤ l at ht
        change u ≤ d+t at ht'
        exact max_le (by linarith) (by linarith))]
    constructor
    · exact fun h ↦ ⟨h.1,h.2.1⟩
    rintro ⟨rfl,hb⟩
    exact ⟨rfl,hb,by change _ ≤ l; linarith,by change u ≤ _; linarith⟩
  · rw [optimum y hn' (M := none) (S := some s) (c := m) (r := s)
      trivial rfl hs h.1 h.2 (fun _ _ _ ht _ _ ↦ le_of_eq (Eq.symm ht))]
    simp only [allowed,mem_univ,true_and,mem_Icc]
    constructor
    · rintro ⟨e,hl,hu⟩
      exact ⟨⟨by linarith,by linarith⟩,e⟩
    rintro ⟨⟨hl,hu⟩,e⟩
    exact ⟨e,by linarith,by linarith⟩

/-- The two free-coordinate errors, the held-center scale shortfall,
and the two signed ends of the held-scale location interval. -/
def errors (m s : ℝ) (n : ℕ) (l u : ℝ) :=
  (((n:ℝ)*((l+u)/2-m), (n:ℝ)*(s-(u-l)/2)),
    (n:ℝ)*(s-max (m-l) (u-m)), (n:ℝ)*(u-s-m), (n:ℝ)*(l+s-m))

def limitMap (e : ℝ × ℝ) :=
  (((e.1-e.2)/2,(e.1+e.2)/2),min e.1 e.2,-e.2,e.1)

private theorem spacings (hs : 0 < s) (hν : ν = Strong.law (param m s)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*s by positivity))
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n:ℝ)*(sampleMin z n w-(m-s)),(n:ℝ)*(m+s-sampleMax z n w)))
      atTop id (fun _ ↦ P)
      ((expMeasure (1/(2*s))).prod (expMeasure (1/(2*s)))) := by
  rw [law_eq m hs] at hν
  subst ν
  have h := uniform_joint_limit (show m-s < m+s by linarith) z
  simpa only [show m+s-(m-s) = 2*s by ring] using h

/-- Joint asymptotic law of the exact fits in `argmax`. -/
theorem joint_limit (hs : 0 < s) (y : IIDSample P (Strong.law (param m s))) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*s by positivity))
    TendstoInDistribution (fun (n : ℕ) w ↦ errors m s n (sampleMin y n w) (sampleMax y n w))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/(2*s))).prod (expMeasure (1/(2*s)))).map limitMap) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*s by positivity))
  have hc : Continuous limitMap := by unfold limitMap; fun_prop
  have h := (spacings y (m := m) hs rfl).continuous_comp hc
  have he (n : ℕ) (l u : ℝ) :
      limitMap ((n:ℝ)*(l-(m-s)),(n:ℝ)*(m+s-u)) = errors m s n l u := by
    simp only [limitMap,errors,Prod.mk.injEq,← mul_min_of_nonneg _ _ (Nat.cast_nonneg n)]
    rcases le_total (m-l) (u-m) with hle|hle
    · rw [max_eq_right hle,min_eq_right (by linarith)]
      exact ⟨⟨by ring,by ring⟩,by ring,by ring,by ring⟩
    rw [max_eq_left hle,min_eq_left (by linarith)]
    exact ⟨⟨by ring,by ring⟩,by ring,by ring,by ring⟩
  have hg := h.congr (fun n ↦ ae_of_all P fun w ↦ he n (sampleMin y n w) (sampleMax y n w))
    (ae_of_all _ fun _ ↦ rfl)
  refine ⟨hg.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id,Function.comp_id] using hg.tendsto

private theorem peak {q : Chart} (hq : q ∈ domain) (x : ℝ) :
    density x q ≤ (2*q.1.2)⁻¹ ∧
    (density x q = (2*q.1.2)⁻¹ → q.2 = (1,1) ∨ contact q x) := by
  have hs := hq.1
  unfold density
  split
  · rename_i h
    let u := h.choose
    have hu : u ∈ Ioo (0:ℝ) 1 := h.choose_spec.1
    have ha := hq.2.1.2
    have hb := hq.2.2.2
    have hl := one_le_rpow_of_pos_of_le_one_of_nonpos hu.1 hu.2.le (sub_nonpos.mpr ha)
    have hr := one_le_rpow_of_pos_of_le_one_of_nonpos (sub_pos.mpr hu.2)
      (by linarith [hu.1]) (sub_nonpos.mpr hb)
    have hj : 2 ≤ u^(q.2.1-1) + (1-u)^(q.2.2-1) := by linarith
    unfold weight
    refine ⟨inv_anti₀ (by positivity) ?_,fun he ↦ Or.inl ?_⟩
    · rw [mul_comm 2]
      exact mul_le_mul_of_nonneg_left hj hs.le
    have he' : u^(q.2.1-1) + (1-u)^(q.2.2-1) = 2 := by
      apply mul_left_cancel₀ hs.ne'
      rw [mul_comm _ (2:ℝ)]
      exact inv_injective he
    apply Prod.ext
    · by_contra hne
      have ht := one_lt_rpow_of_pos_of_lt_one_of_neg hu.1 hu.2
        (sub_neg.mpr (ha.lt_of_ne hne))
      linarith
    · by_contra hne
      have ht := one_lt_rpow_of_pos_of_lt_one_of_neg (sub_pos.mpr hu.2)
        (by linarith [hu.1]) (sub_neg.mpr (hb.lt_of_ne hne))
      linarith
  split
  · rename_i h
    exact ⟨le_rfl,fun _ ↦ Or.inr h⟩
  exact ⟨by positivity,fun h ↦ False.elim ((by positivity : 0 < (2*q.1.2)⁻¹).ne h)⟩

omit [IsProbabilityMeasure P] in
private theorem peak_product {q : Chart} (hq : q ∈ domain) :
    prodL z n w q ≤ ((2*q.1.2)⁻¹)^n := by
  simpa [prodL] using (Finset.prod_le_prod₀ (s := Finset.univ)
    (fun i _ ↦ density_nonneg hq (z.obs (i : Fin n) w))
    (fun i _ ↦ (peak hq (z.obs i w)).1))

omit [IsProbabilityMeasure P] in
private theorem shape_eq {q : Chart} (hq : q ∈ domain) (hn : 2 ≤ n)
    (hw : Function.Injective (fun i ↦ z.obs i w))
    (he : ((2 * q.1.2)⁻¹) ^ n ≤ prodL z n w q) : q.2 = (1,1) := by
  have hs := hq.1
  by_contra hne
  have hc (i : Fin n) : contact q (z.obs i w) := by
    apply ((peak hq (z.obs i w)).2 _).resolve_left hne
    apply (peak hq _).1.eq_of_not_lt
    intro hlt
    have hp : 0 < prodL z n w q := lt_of_lt_of_le (by positivity) he
    have hpos (j : Fin n) := (density_pos_iff hq).mpr
      ((product_pos_iff (fun k : Fin n ↦ z.obs k w) hq).mp hp j)
    apply he.not_gt
    simpa [prodL] using Finset.prod_lt_prod₀ (s := Finset.univ)
      (fun j _ ↦ hpos j) (fun j _ ↦ (peak hq (z.obs j w)).1)
      ⟨i,Finset.mem_univ _,hlt⟩
  rcases hc ⟨0,by omega⟩ with h|h <;> rcases hc ⟨1,by omega⟩ with k|k
  · exact Nat.zero_ne_one (hw (h.2.trans k.2.symm))
  · exact hne (Prod.ext h.1 k.1)
  · exact hne (Prod.ext k.1 h.1)
  · exact Nat.zero_ne_one (hw (h.2.trans k.2.symm))

/-- With scale fixed, freeing either or both shapes leaves the location
interval unchanged. Intersect the interval with the imposed restriction. -/
theorem held_scale (hs : 0 < s) (y : IIDSample P (Strong.law (param m s))) :
    ∀ᵐ w ∂P, ∀ n ≥ 2, ∀ K ⊆ domain, param m s ∈ K → (∀ q ∈ K, q.1.2 = s) →
      ∀ q ∈ K, IsMaxOn (extendedTotal y logE n w) K q ↔
        q.2 = (1,1) ∧ q.1.1 ∈ Icc (sampleMax y n w - s) (sampleMin y n w + s) := by
  let := Strong.probability (mem m hs)
  let : NullSingletonClass (Strong.law (param m s)) := by unfold Strong.law; infer_instance
  filter_upwards [distinct_of_atomless y,StrongExcludes.observations y
    (Strong.positive (mem m hs))] with w hw hx n hn K hK ht hscale q hq
  have hn' : 0 < n := by omega
  have hL : extendedTotal y logE n w = fun r ↦ ∑ i : Fin n, logE (y.obs i w) r := by
    funext r
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) r) n).symm
  rw [hL,max_log_iff hK hq]
  change IsMaxOn (prodL y n w) K q ↔ _
  have he (h : q.2 = (1,1)) : q = param q.1.1 s := by
    exact Prod.ext (Prod.ext rfl (hscale q hq)) h
  constructor
  · intro h
    have ht' : 0 < prodL y n w (param m s) := Finset.prod_pos fun i _ ↦ hx i
    have hv := isMaxOn_iff.mp h _ ht
    have hp := ht'.trans_le hv
    have hshape := shape_eq y (hK hq) hn hw (w := w) (by
      rw [hscale q hq,← prod_eq y hs ht']
      exact hv)
    rw [he hshape] at hp
    obtain ⟨l,u⟩ := (cover y hn' hs).mp hp
    exact ⟨hshape,by linarith,by linarith⟩
  rintro ⟨hshape,l,u⟩
  have hp := (cover y hn' (w := w) (m := q.1.1) hs).mpr ⟨by linarith,by linarith⟩
  apply isMaxOn_iff.mpr
  intro r hr
  rw [he hshape,prod_eq y hs hp]
  simpa only [hscale r hr] using (peak_product y (n := n) (w := w) (hK hr))

end Asymptotics.FKMLGlobal.Uniform
