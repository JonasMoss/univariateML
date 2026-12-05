module

public import Asymptotics.Families.BetaBinomialCells2
public import Asymptotics.Families.PairClosureInstances
import all UnivariateML.Family.Discrete4BBinom

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval
open UnivariateML.Discrete4BBinom

namespace Asymptotics.BetaBinomialAtoms

/-- Endpoint masses on the common-concentration ray are no larger than
their limiting Bernoulli weights. -/
theorem endpoint_mass_le {m : ℕ} (hm : 0<m) {p s : ℝ}
    (hp : p∈Ioo 0 1) (hs : 0<s) :
    mass m 0 (p*s) ((1-p)*s)≤1-p ∧ mass m m (p*s) ((1-p)*s)≤p := by
  have hr (q : ℝ) (hq : q∈Icc 0 1) :
      rising (m-1) (1+q*s)≤rising (m-1) (1+s) := by
    unfold rising
    apply Finset.prod_le_prod₀
    · intro i _
      have h := mul_nonneg hq.1 hs.le
      positivity
    · intro i _
      have hh := mul_le_mul_of_nonneg_right hq.2 hs.le
      linarith
  have he : p*s+(1-p)*s=s := by ring
  have hden : 0<rising (m-1) (1+s) := rising_pos _ (by positivity)
  have h0 : mass m 0 (p*s) ((1-p)*s)=(1-p)*rising (m-1) (1+(1-p)*s)/rising (m-1) (1+s) := by
    simp only [mass,Nat.choose_zero_right,Nat.cast_one,one_mul,Nat.sub_zero,he,
      show ∀ b : ℝ, rising 0 b=1 by intro b; simp [rising],rising_first hm s,rising_first hm ((1-p)*s)]
    field_simp [hs.ne',hden.ne']
  have h1 : mass m m (p*s) ((1-p)*s)=p*rising (m-1) (1+p*s)/rising (m-1) (1+s) := by
    simp only [mass,Nat.choose_self,Nat.cast_one,one_mul,Nat.sub_self,he,
      show ∀ b : ℝ, rising 0 b=1 by intro b; simp [rising],rising_first hm s,rising_first hm (p*s),mul_one]
    field_simp [hs.ne',hden.ne']
  constructor
  · rw [h0,div_le_iff₀ hden]
    exact mul_le_mul_of_nonneg_left (hr (1-p) ⟨by linarith [hp.2],by linarith [hp.1]⟩)
      (sub_nonneg.mpr hp.2.le)
  · rw [h1,div_le_iff₀ hden]
    exact mul_le_mul_of_nonneg_left (hr p ⟨hp.1.le,hp.2.le⟩) hp.1.le

/-- Common-concentration collapse realizes every sufficiently small
actual off-endpoint leakage. Conditional mixture drift is O(leakage). -/
theorem endpoint_leakage_chart {m : ℕ} (hm : 2≤m) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ s>0, ∃ ha : 0<(p:ℝ)*s, ∃ hb : 0<(1-(p:ℝ))*s,
      (law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {0}+
        (law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {m}=1-l ∧
      |(law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb : Measure ℕ).real {m}-(1-l)*(p:ℝ)|≤l := by
  let f (s : ℝ) := mass m 0 ((p:ℝ)*s) ((1-(p:ℝ))*s)+mass m m ((p:ℝ)*s) ((1-(p:ℝ))*s)
  have hm0 : 0<m := by omega
  have h0 : Tendsto f (𝓝[>] (0:ℝ)) (𝓝 1) := by
    have h1 := two_point_path hm0 (Nat.zero_le m) hp
    have h2 := two_point_path hm0 le_rfl hp
    simp only [ite_true,hm0.ne',ite_false] at h1 h2
    have h := h1.add h2
    simpa [f] using h
  have hpos (s : ℝ) (hs : 0<s) : f s<1 := by
    let ha := mul_pos hp.1 hs
    let hb := mul_pos (sub_pos.mpr hp.2) hs
    let μ := law m ((p:ℝ)*s) ((1-(p:ℝ))*s) ha hb
    have h := measureReal_le_one (μ:=(μ:Measure ℕ)) (s:=({0}:Set ℕ)∪{m}∪{1})
    rw [measureReal_union (by simp [show 1≠m by omega] : Disjoint (({0}:Set ℕ)∪{m}) {1}) (measurableSet_singleton _),
      measureReal_union (by simp [hm0.ne'.symm] : Disjoint ({0}:Set ℕ) {m}) (measurableSet_singleton _)] at h
    change (law m _ _ ha hb : Measure ℕ).real {0}+(law m _ _ ha hb : Measure ℕ).real {m}+
      (law m _ _ ha hb : Measure ℕ).real {1}≤1 at h
    simp_rw [law_mass] at h
    have hh := mass_pos (show 1≤m by omega) ha hb
    dsimp [f]
    linarith
  refine ⟨1-f 1,sub_pos.mpr (hpos 1 one_pos),?_⟩
  intro l hl
  have hN : ∀ᶠ t : ℝ in 𝓝[>] (0:ℝ), 0<t := self_mem_nhdsWithin
  have hI : ∀ᶠ t : ℝ in 𝓝[>] (0:ℝ), t<1 :=
    nhdsWithin_le_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))
  obtain ⟨t,ht,ht',hf⟩ := (hN.and (hI.and
    (h0.eventually (Ioi_mem_nhds (show 1-l<1 by linarith [hl.1]))))).exists
  have ht0 : 0<t := ht
  have hc : ContinuousOn f (Icc t 1) := by
    intro s hs
    have hsp : 0<s := ht0.trans_le hs.1
    have hcont : ContinuousAt (fun s : ℝ ↦ ((p:ℝ)*s,(1-(p:ℝ))*s)) s := by fun_prop
    have h1 := ContinuousAt.comp (f:=fun s : ℝ ↦ ((p:ℝ)*s,(1-(p:ℝ))*s))
      (mass_continuousAt m 0 (mul_pos hp.1 hsp) (mul_pos (sub_pos.mpr hp.2) hsp)) hcont
    have h2 := ContinuousAt.comp (f:=fun s : ℝ ↦ ((p:ℝ)*s,(1-(p:ℝ))*s))
      (mass_continuousAt m m (mul_pos hp.1 hsp) (mul_pos (sub_pos.mpr hp.2) hsp)) hcont
    exact (h1.add h2).continuousWithinAt
  obtain ⟨s,hs,hval⟩ := intermediate_value_Icc' ht'.le hc
    (show 1-l∈Icc (f 1) (f t) from ⟨by linarith [hl.2],hf.le⟩)
  have hsp : 0<s := ht0.trans_le hs.1
  refine ⟨s,hsp,mul_pos hp.1 hsp,mul_pos (sub_pos.mpr hp.2) hsp,?_ ,?_⟩
  · simp_rw [law_mass]
    exact hval
  · rw [law_mass,abs_le]
    obtain ⟨ha,hb⟩ := endpoint_mass_le hm0 hp hsp
    dsimp [f] at hval
    have h1 : 0≤l*(p:ℝ) := mul_nonneg hl.1.le hp.1.le
    have h2 : l*(p:ℝ)≤l := mul_le_of_le_one_right hl.1.le hp.2.le
    constructor <;> linarith

end Asymptotics.BetaBinomialAtoms
end
