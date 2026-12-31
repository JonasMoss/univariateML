module

public import Asymptotics.Families.FKMLStrong
public import Asymptotics.Confine.AffinityWindow
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Polynomial likelihood nets with a moving contact

Issue #142. The density comparison may fail on a narrow strip around
the contact of the net centre. The sampled density floor controls the
ratio there and the strip has small mass under the true law.
-/

public section
noncomputable section
open Set Filter Topology Real MeasureTheory
open scoped ENNReal
open Asymptotics.FKMLFractional
open Asymptotics.FKMLGlobal Asymptotics.AffinityWindow

namespace Asymptotics.FKMLContact

variable {p q z : Chart} {n k : ℕ} {S : Set Chart} {R c K : ℝ}

private def strip (n : ℕ) (z : Chart) :=
  let m := z.1.1-z.1.2/z.2.1
  Icc (m-((n:ℝ)^20)⁻¹) (m+((n:ℝ)^20)⁻¹)

private def major (p : Chart) (n : ℕ) (z : Chart) (x : ℝ) :=
  rootRatio density p z x + ((n:ℝ)^5)⁻¹ + (strip n z).indicator (fun _ ↦ (n:ℝ)^5) x

private theorem major_nonneg (p : Chart) (n : ℕ) (z : Chart) (x : ℝ) : 0 ≤ major p n z x :=
  add_nonneg (add_nonneg (sqrt_nonneg _) (by positivity)) (indicator_nonneg (by intros;positivity) _)

private theorem major_ratio {x : ℝ} (hn : 0 < (n:ℝ))
    (ht : ((n:ℝ)^10)⁻¹ ≤ density x p) (hu : density x q ≤ 1) (hz : 0 ≤ density x z)
    (hl : ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| →
      density x q - density x z ≤ ((n:ℝ)^20)⁻¹) :
    √(density x q / density x p) ≤ major p n z x := by
  have hp : 0 < density x p := lt_of_lt_of_le (by positivity) ht
  unfold major
  by_cases hx : x ∈ strip n z
  · rw [indicator_of_mem hx]
    apply le_add_of_nonneg_of_le (add_nonneg (sqrt_nonneg _) (by positivity))
    apply sqrt_le_iff.mpr
    refine ⟨by positivity,(div_le_iff₀ hp).mpr (hu.trans ?_)⟩
    apply le_trans _ (mul_le_mul_of_nonneg_left ht (sq_nonneg _))
    rw [← pow_mul,mul_inv_cancel₀ (by positivity : (n:ℝ)^10 ≠ 0)]
  rw [indicator_of_notMem hx,add_zero]
  have hd : ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| := by
    by_contra! h
    obtain ⟨h₁,h₂⟩ := abs_lt.mp h
    exact hx ⟨by linarith,by linarith⟩
  have hdiff : (density x q - density x z) / density x p ≤ (((n:ℝ)^5)⁻¹)^2 := by
    rw [div_le_iff₀ hp]
    apply (hl hd).trans
    apply le_trans _ (mul_le_mul_of_nonneg_left ht (sq_nonneg _))
    exact le_of_eq (by field_simp)
  rw [sub_div] at hdiff
  unfold rootRatio
  exact sqrt_le_iff.mpr ⟨by positivity, by
    nlinarith only [hdiff,sq_sqrt (div_nonneg hz hp.le),
      mul_nonneg (sqrt_nonneg (density x z / density x p))
        (show 0 ≤ ((n:ℝ)^5)⁻¹ by positivity)]⟩

private theorem strip_mass (hp : p ∈ domain) (hu : ∀ x, density x p ≤ 1) (n : ℕ) (z : Chart) :
    (Strong.law p).real (strip n z) ≤ 2*((n:ℝ)^20)⁻¹ := by
  have hi := (density_integrable hp).restrict (s := strip n z)
  rw [Measure.real,Strong.law,withDensity_apply _ (show MeasurableSet (strip n z) from measurableSet_Icc),
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ (density_nonneg hp)),
    ENNReal.toReal_ofReal (integral_nonneg (density_nonneg hp))]
  apply (integral_mono hi (integrableOn_const (by simp [strip])) hu).trans
  rw [setIntegral_const,smul_eq_mul,Measure.real,strip,Real.volume_Icc,mul_one]
  rw [show ∀ m a : ℝ, m+a-(m-a) = 2*a by intros;ring,ENNReal.toReal_ofReal (by positivity)]

private theorem offset (hn : 2 ≤ (n:ℝ)) :
    ((n:ℝ)^5)⁻¹ + 2*((n:ℝ)^20)⁻¹*(n:ℝ)^5 ≤ ((n:ℝ)^2)⁻¹ := by
  have hn' : 0 < (n:ℝ) := by linarith
  have h : (n:ℝ)^2 ≤ (n:ℝ)^12 :=
    pow_le_pow_right₀ (by linarith : 1 ≤ (n:ℝ)) (by norm_num)
  have h' : 3 ≤ (n:ℝ)^3 := by linarith [pow_le_pow_left₀ (by norm_num) hn 3]
  field_simp
  nlinarith [mul_le_mul_of_nonneg_right h' (show 0 ≤ (n:ℝ)^10 by positivity),
    one_le_pow₀ (by linarith : 1 ≤ (n:ℝ)) (n:=10)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem major_test [IsProbabilityMeasure (Strong.law p)] (s : IIDSample P (Strong.law p))
    {d : ℕ} (hn : 2 ≤ (n:ℝ)) (hp : p ∈ domain) (hu : ∀ x, density x p ≤ 1)
    (hm : Measurable (rootRatio density p z)) (hi : Integrable (rootRatio density p z) (Strong.law p))
    (ha : (∫ x, rootRatio density p z x ∂Strong.law p) ≤ 1 - c * (K * logWindow n)^2)
    (hb : ∀ b : ℝ, 0 ≤ b → b ≤ 1 - c * (K * logWindow n)^2 + ((n : ℝ)^2)⁻¹ →
      b^n ≤ ((n : ℝ)^(d + 1))⁻¹) :
    P {w | exp (-(1 : ℝ) / 2) ≤ ∏ i ∈ Finset.range n, major p n z (s.obs i w)} ≤
      ENNReal.ofReal (exp (1 / 2) * ((n : ℝ) ^ (d + 1))⁻¹) := by
  have hs : MeasurableSet (strip n z) := measurableSet_Icc
  have hm' : Measurable (major p n z) :=
    (hm.add measurable_const).add (measurable_const.indicator hs)
  have h₁ : Integrable (fun x ↦ rootRatio density p z x + ((n:ℝ)^5)⁻¹) (Strong.law p) := hi.add (integrable_const (((n:ℝ)^5)⁻¹))
  have h₂ := (integrable_const (μ:=Strong.law p) ((n:ℝ)^5)).indicator hs
  apply (affinity_test s hm' (h₁.add h₂) (major_nonneg p n z) n).trans
  apply ENNReal.ofReal_le_ofReal
  apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
  apply hb _ (integral_nonneg (major_nonneg p n z))
  unfold major
  rw [integral_add h₁ h₂,integral_add hi (integrable_const _),integral_const,probReal_univ,
    one_smul,integral_indicator hs,setIntegral_const,smul_eq_mul,add_assoc]
  exact add_le_add ha ((add_le_add le_rfl
    (mul_le_mul_of_nonneg_right (strip_mass hp hu n z) (by positivity))).trans (offset hn))

theorem net_restrict (E : ℝ → ℕ → Chart → Prop) (s : IIDSample P (Strong.law p)) (hR : 0 < R)
    (hS : S ⊆ domain ∩ Metric.ball p R) (hp : p ∈ S) (hc : 0 < c)
    (hu : ∀ q ∈ S, ∀ x, density x q ≤ 1)
    (hm : ∀ z ∈ S, Measurable (rootRatio density p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio density p z) (Strong.law p))
    (ha : ∀ K > (0:ℝ), ∀ᶠ n in atTop, ∀ z ∈ S, E K n z →
      (∫ x, rootRatio density p z x ∂Strong.law p) ≤ 1 - c * (K * logWindow n)^2)
    (hlip : ∀ᶠ n : ℕ in atTop, ∀ q ∈ S, ∀ z ∈ S, ‖q-z‖ ≤ ((n:ℝ)^k)⁻¹ →
      ∀ x : ℝ, ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| →
        density x q - density x z ≤ ((n:ℝ)^20)⁻¹)
    (ht : Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) p}) atTop (𝓝 0)) :
    ∃ K > 0, Tendsto (fun n ↦ P {w | ∃ z ∈ S, E K n z ∧
      extendedTotal s logE n w p ≤ extendedTotal s logE n w z + 1}) atTop (𝓝 0) := by
  let := Strong.probability (hS hp).1
  obtain ⟨d,hnet⟩ := polynomial_net (p := p) hR k
  obtain ⟨K,hK,hb⟩ := logWindow_exp_bound hc d
  have hr : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (exp (1 / 2) / (n : ℝ))) atTop (𝓝 0) := by
    simpa only [Function.comp_apply,div_eq_mul_inv,mul_zero,ENNReal.ofReal_zero] using
      ENNReal.tendsto_ofReal ((tendsto_const_nhds (x := exp (1 / 2))).mul
        (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R := ℝ))))
  have hlim := ht.add hr
  rw [zero_add] at hlim
  refine ⟨K,hK,tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [hnet,hb,ha K hK,eventually_gt_atTop (0 : ℕ),
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2:ℝ)),hlip] with n hnet hb ha hn' hC' hl
  let A := {q ∈ S | E K n q}
  obtain ⟨T,hT,hcard,hcov⟩ := hnet A (fun _ h ↦ (hS h.1).2)
  let B (z : Chart) := {w | exp (-(1 : ℝ) / 2) ≤
    ∏ i ∈ Finset.range n, major p n z (s.obs i w)}
  let F := {w | ¬ ∀ i ∈ Finset.range n, ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) p}
  have hUnion : P (⋃ z ∈ T, B z) ≤ ENNReal.ofReal (exp (1 / 2) / (n : ℝ)) := by
    refine net_union hn' hcard ?_
    intro z hz
    have h := hT hz
    exact major_test s hC' (hS hp).1 (hu p hp) (hm z h.1) (hi z h.1) (ha z h.1 h.2) hb
  refine (measure_mono (t := F ∪ ⋃ z ∈ T, B z) ?_).trans
    ((measure_union_le _ _).trans (add_le_add le_rfl hUnion))
  rintro w ⟨q,hq,hd,hfit⟩
  by_cases ht' : ∀ i ∈ Finset.range n, ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) p
  · obtain ⟨z,hz,hnear⟩ := hcov q ⟨hq,hd⟩
    have hz' := (hT hz).1
    apply Or.inr
    refine mem_iUnion₂.mpr ⟨z,hz,?_⟩
    have htrue (i) (hi : i ∈ Finset.range n) : 0 < density (s.obs i w) p :=
      lt_of_lt_of_le (by positivity) (ht' i hi)
    have he : extendedTotal s (logL density) n w p =
        ∑ i ∈ Finset.range n, (log (density (s.obs i w) p) : EReal) :=
      Finset.sum_congr rfl fun i hi ↦ ite_eq_right (htrue i hi).ne'
    change extendedTotal s (logL density) n w p ≤ extendedTotal s (logL density) n w q + 1 at hfit
    rw [he] at hfit
    refine (affinity_product_ge_one (Finset.range n) (f := fun i ↦ density (s.obs i w) q)
      htrue (fun _ _ ↦ density_nonneg (hS hq).1 _) hfit).trans ?_
    exact Finset.prod_le_prod₀ (fun _ _ ↦ sqrt_nonneg _) fun i hi ↦
      major_ratio (by positivity) (ht' i hi) (hu q hq _) (density_nonneg (hS hz').1 _)
        (hl q hq z hz' hnear _)
  · exact Or.inl ht'

theorem net_localize (s : IIDSample P (Strong.law p)) (hR : 0 < R)
    (hS : S ⊆ domain ∩ Metric.ball p R) (hp : p ∈ S) (hc : 0 < c)
    (hu : ∀ q ∈ S, ∀ x, density x q ≤ 1)
    (hm : ∀ z ∈ S, Measurable (rootRatio density p z))
    (hi : ∀ z ∈ S, Integrable (rootRatio density p z) (Strong.law p))
    (ha : ∀ z ∈ S, (∫ x, rootRatio density p z x ∂Strong.law p) ≤ 1 - c * ‖z - p‖ ^ 2)
    (hlip : ∀ᶠ n : ℕ in atTop, ∀ q ∈ S, ∀ z ∈ S, ‖q-z‖ ≤ ((n:ℝ)^k)⁻¹ →
      ∀ x : ℝ, ((n:ℝ)^20)⁻¹ ≤ |x-(z.1.1-z.1.2/z.2.1)| →
        density x q - density x z ≤ ((n:ℝ)^20)⁻¹)
    (ht : Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) p}) atTop (𝓝 0)) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s density p S (K * logWindow n) n)) atTop (𝓝 0) := by
  apply net_restrict (fun K n q ↦ K * logWindow n ≤ ‖q-p‖) s hR hS hp hc hu hm hi _ hlip ht
  intro K hK
  filter_upwards with n z hz h
  have h0 : 0 ≤ K * logWindow n := mul_nonneg hK.le (sqrt_nonneg _)
  exact (ha z hz).trans (sub_le_sub_left (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ h0 h 2) hc.le) _)

end Asymptotics.FKMLContact
