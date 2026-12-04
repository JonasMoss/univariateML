module

public import Asymptotics.Lattice.TwoPoint
public import Asymptotics.Families.BetaBinomialAtoms
public import Asymptotics.Families.DiscreteGammaAtoms
public import Asymptotics.Families.DiscreteNormalAtoms
public import Asymptotics.Families.DiscreteWeibullAtoms
public import Asymptotics.Families.CMBAtoms
import all Asymptotics.Families.CMBAtoms
import all UnivariateML.Family.Discrete3CMB
import all UnivariateML.Family.DiscreteWeibull
import all UnivariateML.Family.Discrete4BBinom

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval

namespace Asymptotics.Lattice

/-- The complete interior endpoint-pair face of a fixed positive beta-binomial size. -/
theorem betaBinomial_endpoint_pair_closure (m : ℕ) (hm : 0 < m) (p : I)
    (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw 0 m p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ a b, ∃ ha : 0 < a, ∃ hb : 0 < b, q = BetaBinomialAtoms.law m a b ha hb} := by
  let C := {q : ProbabilityMeasure ℕ | ∃ a b, ∃ ha : 0 < a, ∃ hb : 0 < b,
    q = BetaBinomialAtoms.law m a b ha hb}
  let ν (t : ℝ) : ProbabilityMeasure ℕ :=
    if ht : 0 < t then BetaBinomialAtoms.law m ((p:ℝ)*t) ((1-(p:ℝ))*t)
      (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht) else pairLaw 0 m p
  apply pair_mem_closure_of_mass_limits (l := 𝓝[>] (0:ℝ)) C 0 m hm.ne p ν
  · filter_upwards [self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0)] with t ht
    change 0 < t at ht
    exact ⟨_,_,mul_pos hp.1 ht,mul_pos (sub_pos.mpr hp.2) ht,by simp [ν,ht]⟩
  · have h := UnivariateML.Discrete4BBinom.two_point_path hm (Nat.zero_le m) hp
    simp only [ite_true] at h
    apply h.congr'
    filter_upwards [self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0)] with t ht
    change 0 < t at ht
    rw [show ν t = BetaBinomialAtoms.law m ((p:ℝ)*t) ((1-(p:ℝ))*t)
      (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht) by simp [ν,ht],
      BetaBinomialAtoms.law_mass]
  · have h := UnivariateML.Discrete4BBinom.two_point_path hm (le_refl m) hp
    simp only [hm.ne',ite_false,ite_true] at h
    apply h.congr'
    filter_upwards [self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0)] with t ht
    change 0 < t at ht
    rw [show ν t = BetaBinomialAtoms.law m ((p:ℝ)*t) ((1-(p:ℝ))*t)
      (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht) by simp [ν,ht],
      BetaBinomialAtoms.law_mass]

/-- All adjacent interior mixtures are actual weak closure laws of the
discretized gamma, not hypothetical two-point models. -/
theorem discreteGamma_adjacent_pair_closure (j : ℕ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw j (j+1) p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ a r, ∃ ha : 0 < a, ∃ hr : 0 < r,
        q = ⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩} := by
  obtain ⟨r,hr,_,ha,hb⟩ := UnivariateML.AllFreeDGamma.adjacent_collapse_path j
    (show 1-(p:ℝ) ∈ Ioo 0 1 from ⟨sub_pos.mpr hp.2,by linarith [hp.1]⟩)
  let C := {q : ProbabilityMeasure ℕ | ∃ a r, ∃ ha : 0 < a, ∃ hr : 0 < r,
    q = ⟨DiscreteGamma.law a r,DiscreteGamma.law_probability ha hr⟩}
  let ν (a : ℝ) : ProbabilityMeasure ℕ :=
    if h : 0 < a ∧ 0 < r a then ⟨DiscreteGamma.law a (r a),DiscreteGamma.law_probability h.1 h.2⟩
    else pairLaw j (j+1) p
  apply pair_mem_closure_of_mass_limits (l := atTop) C j (j+1) (by omega) p ν
  · filter_upwards [eventually_gt_atTop (0:ℝ),hr] with a ha hr
    exact ⟨a,r a,ha,hr,by simp [ν,ha,hr]; rfl⟩
  · apply ha.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ),hr] with a ha hr
    have h : ν a = ⟨DiscreteGamma.law a (r a),DiscreteGamma.law_probability ha hr⟩ := by
      simp [ν,ha,hr]
      rfl
    rw [h]
    exact (DiscreteGamma.law_cell_real ha hr j).symm
  · have hb' : Tendsto (fun a ↦ UnivariateML.Discrete3DGamma.cellProb a (r a) (j+1))
        atTop (𝓝 (p:ℝ)) := by simpa using hb
    apply hb'.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ),hr] with a ha hr
    have h : ν a = ⟨DiscreteGamma.law a (r a),DiscreteGamma.law_probability ha hr⟩ := by
      simp [ν,ha,hr]
      rfl
    rw [h]
    exact (DiscreteGamma.law_cell_real ha hr (j+1)).symm

/-- An arbitrary interior adjacent mixture in the discrete Weibull. -/
theorem discreteWeibull_adjacent_pair_closure (j : ℕ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw j (j+1) p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.DiscreteWeibull.domain,
        q = DiscreteWeibullAtoms.law θ hθ} := by
  let θ (β : ℝ) : ℝ × ℝ := (Real.log (-Real.log (p:ℝ)) -
    β*Real.log ((j+1:ℕ):ℝ),β)
  let C := {q : ProbabilityMeasure ℕ | ∃ θ, ∃ hθ : θ ∈ UnivariateML.DiscreteWeibull.domain,
    q = DiscreteWeibullAtoms.law θ hθ}
  let ν (β : ℝ) : ProbabilityMeasure ℕ := if h : 0 < β then
    DiscreteWeibullAtoms.law (θ β) ⟨mem_univ _,h⟩ else pairLaw j (j+1) p
  have h := UnivariateML.DiscreteWeibull.adjacent_path_mass (m := j) hp.1 hp.2
  apply pair_mem_closure_of_mass_limits (l := atTop) C j (j+1) (by omega) p ν
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with β hb
    exact ⟨θ β,⟨mem_univ _,hb⟩,by simp [ν,hb]⟩
  · have h' : Tendsto (fun β ↦ UnivariateML.DiscreteWeibull.mass j (θ β))
        atTop (𝓝 (1-(p:ℝ))) := h.1
    apply h'.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with β hb
    have hd : θ β ∈ UnivariateML.DiscreteWeibull.domain := ⟨mem_univ _,hb⟩
    rw [show ν β = DiscreteWeibullAtoms.law (θ β) hd by simp [ν,hb]]
    exact (DiscreteWeibullAtoms.law_mass _ hd _).symm
  · have h' : Tendsto (fun β ↦ UnivariateML.DiscreteWeibull.mass (j+1) (θ β))
        atTop (𝓝 (p:ℝ)) := h.2
    apply h'.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with β hb
    have hd : θ β ∈ UnivariateML.DiscreteWeibull.domain := ⟨mem_univ _,hb⟩
    rw [show ν β = DiscreteWeibullAtoms.law (θ β) hd by simp [ν,hb]]
    exact (DiscreteWeibullAtoms.law_mass _ hd _).symm

/-- Every interior adjacent pair is a weak closure law of the rounded
normal, using the normal CDF to select the limiting mixture. -/
theorem discreteNormal_adjacent_pair_closure (j : ℤ) (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw j (j+1) p ∈ closure {q : ProbabilityMeasure ℤ |
      ∃ θ, ∃ hθ : θ ∈ UnivariateML.Discrete3DNorm.workingDomain,
        q = ⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩} := by
  let F := UnivariateML.SkewLSGaussian.Φ
  obtain ⟨lo,hlo⟩ := (UnivariateML.SkewLSGaussian.cdf_atBot.eventually
    (Iio_mem_nhds (show 0 < 1-(p:ℝ) from sub_pos.mpr hp.2))).exists
  obtain ⟨hi,hhi⟩ := (UnivariateML.SkewLSGaussian.cdf_atTop.eventually
    (Ioi_mem_nhds (show 1-(p:ℝ) < 1 by linarith [hp.1]))).exists
  obtain ⟨t,ht⟩ := intermediate_value_univ lo hi UnivariateML.SkewLSGaussian.cdf_continuous
    (show 1-(p:ℝ) ∈ Icc (F lo) (F hi) from ⟨hlo.le,hhi.le⟩)
  let m (B : ℝ) : ℝ := (j:ℝ)+1-t/B
  let θ (B : ℝ) : ℝ × ℝ := (m B*B,B)
  let C := {q : ProbabilityMeasure ℤ | ∃ θ, ∃ hθ : θ ∈ UnivariateML.Discrete3DNorm.workingDomain,
    q = ⟨DiscreteNormal.law θ,DiscreteNormal.law_probability hθ⟩}
  let ν (B : ℝ) : ProbabilityMeasure ℤ := if hB : 0 < B then
    ⟨DiscreteNormal.law (θ B),DiscreteNormal.law_probability ⟨mem_univ _,hB⟩⟩
    else pairLaw j (j+1) p
  apply pair_mem_closure_of_mass_limits (l := atTop) C j (j+1) (by omega) p ν
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    exact ⟨θ B,⟨mem_univ _,hB⟩,by simp [ν,hB]; rfl⟩
  · have h := UnivariateML.Discrete4DNorm.adjacent_path j j t
    simp only [ite_true] at h
    rw [ht] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    have he : ν B = ⟨DiscreteNormal.law (θ B),
        DiscreteNormal.law_probability (show θ B ∈ UnivariateML.Discrete3DNorm.workingDomain from
          ⟨mem_univ _,hB⟩)⟩ := by simp [ν,hB]; rfl
    rw [he]
    exact (DiscreteNormal.law_cell_cdf hB j).symm
  · have h := UnivariateML.Discrete4DNorm.adjacent_path j (j+1) t
    simp only [show j+1 ≠ j by omega,ite_false,ite_true,ht,sub_sub_cancel] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with B hB
    have he : ν B = ⟨DiscreteNormal.law (θ B),
        DiscreteNormal.law_probability (show θ B ∈ UnivariateML.Discrete3DNorm.workingDomain from
          ⟨mem_univ _,hB⟩)⟩ := by simp [ν,hB]; rfl
    rw [he]
    exact (DiscreteNormal.law_cell_cdf hB (j+1)).symm

/-- Any exposed CMB pair admits the whole interior mixture face, by
selecting the base log odds independently of the exposing ray. -/
theorem cmb_exposed_pair_closure (N : ℕ) (l u : Fin (N+1)) (hlu : l.val < u.val)
    (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) (a b c : ℝ)
    (hzero : ∀ k ∈ ({l,u}:Finset (Fin (N+1))), a*k.val+b*UnivariateML.Discrete3CMB.height N k+c = 0)
    (hneg : ∀ k ∉ ({l,u}:Finset (Fin (N+1))), a*k.val+b*UnivariateML.Discrete3CMB.height N k+c < 0) :
    pairLaw l.val u.val p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} := by
  classical
  let δ : ℝ := (u.val:ℝ)-l.val
  have hδ : 0 < δ := sub_pos.mpr (by exact_mod_cast hlu)
  let η := Real.log ((p:ℝ)/(1-p))/δ
  let ν (t : ℝ) : ProbabilityMeasure ℕ := ⟨CMBAtoms.lawNat N (η+t*a) (t*b),inferInstance⟩
  let F : Finset (Fin (N+1)) := {l,u}
  have hlne : l ≠ u := fun h ↦ hlu.ne (congrArg Fin.val h)
  have hW (k : Fin (N+1)) : UnivariateML.Discrete3CMB.weight N η 0 k =
      Real.exp (η*k.val) := by simp [UnivariateML.Discrete3CMB.weight]
  have hE : Real.exp (η*u.val) = Real.exp (η*l.val)*((p:ℝ)/(1-p)) := by
    have h : η*u.val = η*l.val+Real.log ((p:ℝ)/(1-p)) := by
      dsimp [η,δ]
      field_simp [show (u.val:ℝ)-l.val ≠ 0 from hδ.ne']
      ring
    rw [h,Real.exp_add,Real.exp_log (div_pos hp.1 (sub_pos.mpr hp.2))]
  have hden : (∑ k ∈ F, UnivariateML.Discrete3CMB.weight N η 0 k) =
      Real.exp (η*l.val)+Real.exp (η*u.val) := by
    simp [F,Finset.sum_pair hlne,hW]
  have hmassL : UnivariateML.Discrete3CMB.weight N η 0 l /
      (∑ k ∈ F, UnivariateML.Discrete3CMB.weight N η 0 k) = 1-(p:ℝ) := by
    rw [hW,hden,hE]
    field_simp [sub_ne_zero.mpr hp.2.ne', (Real.exp_pos _).ne']
    ring
  have hmassU : UnivariateML.Discrete3CMB.weight N η 0 u /
      (∑ k ∈ F, UnivariateML.Discrete3CMB.weight N η 0 k) = (p:ℝ) := by
    rw [hW,hden,hE]
    field_simp [sub_ne_zero.mpr hp.2.ne', (Real.exp_pos _).ne']
    ring
  apply pair_mem_closure_of_mass_limits (l := atTop)
    {q : ProbabilityMeasure ℕ | ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩}
    l.val u.val hlu.ne p ν
  · exact Eventually.of_forall fun t ↦ ⟨η+t*a,t*b,rfl⟩
  · have h := UnivariateML.Discrete3CMB.face_limit (fun _ : Fin 1 ↦ l) η 0 a b c F
      (fun _ ↦ Finset.mem_insert_self _ _) hzero hneg
    simp only [Fin.prod_univ_one,hmassL,zero_add] at h
    apply h.congr'
    exact Eventually.of_forall fun t ↦ by
      change UnivariateML.Discrete3CMB.likelihood (fun _ : Fin 1 ↦ l) (η+t*a) (t*b) =
        (CMBAtoms.lawNat N (η+t*a) (t*b)).real {l.val}
      rw [CMBAtoms.lawNat_mass]
      simp [UnivariateML.Discrete3CMB.likelihood,CMBAtoms.cellMass]
  · have h := UnivariateML.Discrete3CMB.face_limit (fun _ : Fin 1 ↦ u) η 0 a b c F
      (fun _ ↦ Finset.mem_insert_of_mem (Finset.mem_singleton_self _)) hzero hneg
    simp only [Fin.prod_univ_one,hmassU,zero_add] at h
    apply h.congr'
    exact Eventually.of_forall fun t ↦ by
      change UnivariateML.Discrete3CMB.likelihood (fun _ : Fin 1 ↦ u) (η+t*a) (t*b) =
        (CMBAtoms.lawNat N (η+t*a) (t*b)).real {u.val}
      rw [CMBAtoms.lawNat_mass]
      simp [UnivariateML.Discrete3CMB.likelihood,CMBAtoms.cellMass]

open UnivariateML.Discrete3CMB in
/-- Adjacent exposed CMB cells with the regular parameters both free. -/
theorem cmb_adjacent_pair_closure (N : ℕ) (l u : Fin (N+1)) (hlu : u.val=l.val+1)
    (p : I) (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw l.val u.val p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} := by
  have hl : l.val < N := by have := u.isLt; omega
  apply cmb_exposed_pair_closure N l u (by omega) p hp
    (-edgeSlope N l.val) 1 (edgeSlope N l.val*l.val-Real.log (N.choose l.val:ℝ))
  · intro k hk
    rw [← edgeExposure_affine]
    apply (edgeExposure_sign hl k).2.mpr
    rcases (show k=l ∨ k=u from by simpa using hk) with rfl|rfl
    · exact Or.inl rfl
    · exact Or.inr hlu
  · intro k hk
    rw [← edgeExposure_affine]
    apply edgeExposure_neg hl
    intro h
    apply hk
    rcases h with h|h
    · have h' : k=l := Fin.ext h
      simp [h']
    · have h' : k=u := Fin.ext (h.trans hlu.symm)
      simp [h']

open UnivariateML.Discrete3CMB in
/-- Endpoint exposed CMB cells, including every interior endpoint mixture. -/
theorem cmb_endpoint_pair_closure {N : ℕ} (hN : 0 < N) (p : I)
    (hp : (p:ℝ) ∈ Ioo 0 1) :
    pairLaw 0 N p ∈ closure {q : ProbabilityMeasure ℕ |
      ∃ η ν, q = ⟨CMBAtoms.lawNat N η ν,inferInstance⟩} := by
  have h := cmb_exposed_pair_closure N (0:Fin (N+1)) (Fin.last N)
    (by change 0 < N; exact hN) p hp 0 (-1) 0
  apply h
  · intro k hk
    rcases (show k=0 ∨ k=Fin.last N from by simpa using hk) with rfl|rfl
    · simp [height_endpoint]
    · simp [height_endpoint]
  · intro k hk
    have hk0 : k≠0 := by intro h; exact hk (by simp [h])
    have hkN : k≠Fin.last N := by intro h; exact hk (by simp [h])
    simp only [zero_mul,neg_one_mul,zero_add,add_zero,neg_lt_zero]
    exact height_pos_of_nonendpoint hk0 hkN

end Asymptotics.Lattice
end
