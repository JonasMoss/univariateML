module

public import Asymptotics.Families.RateupSgedSideMean
public import Asymptotics.Families.RateupSgedSideModulus
public import Asymptotics.Families.EmpiricalLinear
public import Asymptotics.Families.RateupAnisotropicPeeling
public import Asymptotics.Families.SgedFixedShapeJoint
public import Asymptotics.Families.SgedFixedReportedLimit
import all Asymptotics.Families.CuspChaining
import all Asymptotics.Families.CuspCriticalShell
import all Asymptotics.Families.CuspCriticalRateTools

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.RateupSgedShell
open Chaining SgedSubunit
open SgedKernel (Parameter law)
variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

theorem absolute_power_shell {q θ : ℝ} (hq : 1<q)
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*|s-t|^q)
    (hobs : ∀ x, Continuous (ℓ x)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ |centeredSum sample (fun x ↦ ℓ x t-ℓ x θ) n w|} ≤ ENNReal.ofReal (B*r^q/a^2) := by
  have hmean := power_mean_continuous (ν:=ν) (by linarith : 0<q) ℓ L hLp hinc
  obtain ⟨C,hC,hbound⟩ := scalar_power_shell_tail hq sample
  refine ⟨C.toReal*L,by positivity,?_⟩
  intro r hr n a ha
  let f : Metric.closedBall (0:ℝ) 1 → X → ℝ :=
    fun t x ↦ ℓ x (θ+r*(t:ℝ))-ℓ x θ
  let M : ℝ≥0 := ⟨L*r^q,by positivity⟩
  have hf (t : Metric.closedBall (0:ℝ) 1) : Measurable (f t) := (hm _).sub (hm _)
  have hF (t : Metric.closedBall (0:ℝ) 1) : MemLp (f t) 2 ν := hLp _
  have hi (s t : Metric.closedBall (0:ℝ) 1) :
      (∫ x, (f s x-f t x)^2 ∂ν) ≤ (M:ℝ)*dist s t^q := by
    have he (x : X) : f s x-f t x=ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)) := by dsimp [f]; ring
    simp_rw [he]
    have h := hinc (θ+r*(s:ℝ)) (θ+r*(t:ℝ))
    rw [show θ+r*(s:ℝ)-(θ+r*(t:ℝ))=r*((s:ℝ)-(t:ℝ)) by ring,abs_mul,
      abs_of_pos hr,mul_rpow hr.le (abs_nonneg _)] at h
    change _ ≤ (L:ℝ)*r^q*dist (s:ℝ) (t:ℝ)^q
    rw [Real.dist_eq]
    simpa [mul_assoc] using h
  have hcont (n : ℕ) (w : Ω) : Continuous (fun t ↦ empiricalProcess sample f n t w) := by
    unfold empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    let g : Metric.closedBall (0:ℝ) 1 → ℝ := fun t ↦ θ+r*(t:ℝ)
    have hg : Continuous g := continuous_const.add (continuous_subtype_val.const_mul r)
    exact (((hobs (sample.obs i w)).comp hg).sub continuous_const).sub (hmean.comp hg)
  have hz (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by simp [f]
  have ht := hbound f M hf hF hi hcont hz n a ha
  refine (measure_mono ?_).trans (ht.trans ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    let u : Metric.closedBall (0:ℝ) 1 := ⟨(t-θ)/r,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hr]
      exact (div_le_one hr).mpr htr⟩
    have hu : θ+r*(u:ℝ)=t := by dsimp [u]; field_simp; ring
    intro hbad
    have hh := hbad u
    have he : empiricalProcess sample f n u w = centeredSum sample (fun x ↦ ℓ x t-ℓ x θ) n w := by
      rw [← centeredSum_empirical]
      simp [f,hu]
    rw [he] at hh
    exact (not_lt_of_ge hwt) hh
  · have hM : (M:ℝ≥0∞)=ENNReal.ofReal (((L:ℝ)*r^q)) := by
      rw [← ENNReal.ofReal_coe_nnreal]
      rfl
    rw [hM,← ENNReal.ofReal_toReal hC.ne,← ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ← ENNReal.ofReal_pow ha.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos ha)]
    apply ENNReal.ofReal_le_ofReal
    rw [ENNReal.toReal_ofReal ENNReal.toReal_nonneg]
    ring_nf; rfl

theorem absolute_critical_shell {θ : ℝ}
    (sample : IIDSample P ν) (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hm : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*Cusp.criticalGauge |s-t|)
    (hobs : ∀ x, Continuous (ℓ x))
    (hmean : Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν)) :
    ∃ B ≥ (0:ℝ), ∀ r>0, r≤1/2 → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-θ|≤r ∧
        a ≤ |centeredSum sample (fun x ↦ ℓ x t-ℓ x θ) n w|} ≤ ENNReal.ofReal (B*Cusp.criticalGauge r/a^2) := by
  obtain ⟨C,hC,hbound⟩ := scalar_power_shell_tail (q:=3/2) (by norm_num) sample
  refine ⟨C.toReal*(4*L),by positivity,?_⟩
  intro r hr hr1 n a ha
  let f : Metric.closedBall (0:ℝ) 1 → X → ℝ :=
    fun t x ↦ ℓ x (θ+r*(t:ℝ))-ℓ x θ
  let M : ℝ≥0 := ⟨4*L*Cusp.criticalGauge r,mul_nonneg (by positivity) (Cusp.criticalGauge_pos hr (by linarith)).le⟩
  have hf (t : Metric.closedBall (0:ℝ) 1) : Measurable (f t) := (hm _).sub (hm _)
  have hF (t : Metric.closedBall (0:ℝ) 1) : MemLp (f t) 2 ν := hLp _
  have hi (s t : Metric.closedBall (0:ℝ) 1) :
      (∫ x, (f s x-f t x)^2 ∂ν) ≤ (M:ℝ)*dist s t^(3/2:ℝ) := by
    by_cases hst : s=t
    · simp [hst]
    have he (x : X) : f s x-f t x=ℓ x (θ+r*(s:ℝ))-ℓ x (θ+r*(t:ℝ)) := by dsimp [f]; ring
    simp_rw [he]
    have hs : |(s:ℝ)|≤1 := by
      have hh : dist (s:ℝ) 0≤1 := s.property
      simpa [Real.dist_eq] using hh
    have ht : |(t:ℝ)|≤1 := by
      have hh : dist (t:ℝ) 0≤1 := t.property
      simpa [Real.dist_eq] using hh
    have hd : |(s:ℝ)-(t:ℝ)|≤2 := (abs_sub _ _).trans (by linarith)
    have hD : |θ+r*(s:ℝ)-(θ+r*(t:ℝ))|=r*|(s:ℝ)-(t:ℝ)| := by
      rw [show θ+r*(s:ℝ)-(θ+r*(t:ℝ))=r*((s:ℝ)-(t:ℝ)) by ring,abs_mul,abs_of_pos hr]
    have hdist : 0 < |(s:ℝ)-(t:ℝ)| := abs_pos.mpr (sub_ne_zero.mpr (Subtype.coe_ne_coe.mpr hst))
    have h := hinc (θ+r*(s:ℝ)) (θ+r*(t:ℝ)) (by rw [hD]; nlinarith [mul_le_mul_of_nonneg_left hd hr.le])
    rw [hD] at h
    refine h.trans ?_
    have hb := Cusp.criticalGauge_shell_bound hr (by linarith) hdist hd
    have hh := mul_le_mul_of_nonneg_left hb L.coe_nonneg
    change _ ≤ 4*(L:ℝ)*Cusp.criticalGauge r*dist (s:ℝ) (t:ℝ)^(3/2:ℝ)
    rw [Real.dist_eq]
    simpa [mul_assoc,mul_comm,mul_left_comm] using hh
  have hcont (n : ℕ) (w : Ω) : Continuous (fun t ↦ empiricalProcess sample f n t w) := by
    unfold empiricalProcess normalizedScore
    simp only [smul_eq_mul]
    apply Continuous.mul continuous_const
    apply continuous_finsetSum
    intro i _
    let g : Metric.closedBall (0:ℝ) 1 → ℝ := fun t ↦ θ+r*(t:ℝ)
    have hg : Continuous g := continuous_const.add (continuous_subtype_val.const_mul r)
    exact (((hobs (sample.obs i w)).comp hg).sub continuous_const).sub (hmean.comp hg)
  have hz (x : X) : f ⟨0,Metric.mem_closedBall_self zero_le_one⟩ x=0 := by simp [f]
  have ht := hbound f M hf hF hi hcont hz n a ha
  refine (measure_mono ?_).trans (ht.trans ?_)
  · intro w hw
    obtain ⟨t,htr,hwt⟩ := hw
    let u : Metric.closedBall (0:ℝ) 1 := ⟨(t-θ)/r,by
      rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hr]
      exact (div_le_one hr).mpr htr⟩
    have hu : θ+r*(u:ℝ)=t := by dsimp [u]; field_simp; ring
    intro hbad
    have hh := hbad u
    have he : empiricalProcess sample f n u w = centeredSum sample (fun x ↦ ℓ x t-ℓ x θ) n w := by
      rw [← centeredSum_empirical]
      simp [f,hu]
    rw [he] at hh
    exact (not_lt_of_ge hwt) hh
  · have hM : (M:ℝ≥0∞)=ENNReal.ofReal (4*(L:ℝ)*Cusp.criticalGauge r) := by
      rw [← ENNReal.ofReal_coe_nnreal]
      rfl
    rw [hM,← ENNReal.ofReal_toReal hC.ne,← ENNReal.ofReal_mul ENNReal.toReal_nonneg,
      ← ENNReal.ofReal_pow ha.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos ha)]
    apply ENNReal.ofReal_le_ofReal
    rw [ENNReal.toReal_ofReal ENNReal.toReal_nonneg]
    ring_nf; rfl

theorem critical_mean_continuous {θ : ℝ} (ℓ : X → ℝ → ℝ) (L : ℝ≥0)
    (hLp : ∀ t, MemLp (fun x ↦ ℓ x t-ℓ x θ) 2 ν)
    (hinc : ∀ s t, |s-t|≤1 → (∫ x, (ℓ x s-ℓ x t)^2 ∂ν) ≤ (L:ℝ)*Cusp.criticalGauge |s-t|) :
    Continuous (fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν) := by
  let F := fun t ↦ ∫ x,ℓ x t-ℓ x θ ∂ν
  have hbound (s t : ℝ) (hst : |s-t|≤1) : |F s-F t| ≤ sqrt ((L:ℝ)*Cusp.criticalGauge |s-t|) := by
    let u := fun x ↦ ℓ x s-ℓ x t
    have he : u = (fun x ↦ ℓ x s-ℓ x θ) - (fun x ↦ ℓ x t-ℓ x θ) := by
      ext x; simp only [u,Pi.sub_apply]; ring
    have hu : MemLp u 2 ν := he.symm ▸ (hLp s).sub (hLp t)
    have hj : (∫ x,u x ∂ν)^2 ≤ ∫ x,u x^2 ∂ν :=
      (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 2) from
        (show Even (2 : ℕ) by decide).convexOn_pow).map_integral_le
        (continuous_pow 2).continuousOn isClosed_univ (by simp)
        (hu.integrable (by norm_num)) (hu.integrable_sq)
    have h := hj.trans (hinc s t hst)
    have hF : F s-F t=∫ x,u x ∂ν := by
      rw [he]
      unfold F
      exact (integral_sub ((hLp s).integrable (by norm_num)) ((hLp t).integrable (by norm_num))).symm
    rw [hF]
    have hs := sqrt_le_sqrt h
    rwa [sqrt_sq_eq_abs] at hs
  apply continuous_iff_continuousAt.mpr
  intro t
  apply Metric.continuousAt_iff.mpr
  intro ε hε
  have ht : Tendsto (fun s : ℝ ↦ sqrt ((L:ℝ)*Cusp.criticalGauge |s-t|)) (𝓝 t) (𝓝 0) := by
    have hc : Continuous (fun s : ℝ ↦ sqrt ((L:ℝ)*Cusp.criticalGauge |s-t|)) :=
      continuous_sqrt.comp ((Cusp.criticalGauge_continuous.comp
        (continuous_id.sub continuous_const).abs).const_mul _)
    simpa [Cusp.criticalGauge_zero] using (hc.continuousAt (x:=t)).tendsto
  obtain ⟨δ,hδ,hδb⟩ := Metric.mem_nhds_iff.mp (ht.eventually (Iio_mem_nhds hε))
  refine ⟨min δ 1,lt_min hδ zero_lt_one,fun s hs ↦ ?_⟩
  rw [Real.dist_eq]
  exact (hbound s t (by rw [← Real.dist_eq]; exact (hs.trans_le (min_le_right δ 1)).le)).trans_lt (hδb (hs.trans_le (min_le_left _ _)))


theorem fixed_cusp_centered_eq {p : Parameter} (hp : p∈SgedSubunit.domain) (hv : p.1≤1)
    (sample : IIDSample P (law p)) (h : EuclideanSpace ℝ (Fin 3)) (n : ℕ) (w : Ω) :
    centeredSum sample (fun x ↦ fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p)) n w =
      (1+h 1)*centeredSum sample (halfDelta p true (h 0)) n w+
      (1+h 2)*centeredSum sample (halfDelta p false (h 0)) n w+
      h 1*centeredSum sample (halfRateScore p true) n w+
      h 2*centeredSum sample (halfRateScore p false) n w := by
  let := SgedSubunit.probability hp
  have hA := (halfDelta_integrable hp hv true (h 0)).const_mul (1+h 1)
  have hB := (halfDelta_integrable hp hv false (h 0)).const_mul (1+h 2)
  have hS := ((halfRateScore_memLp hp true).integrable (by norm_num)).const_mul (h 1)
  have hT := ((halfRateScore_memLp hp false).integrable (by norm_num)).const_mul (h 2)
  have he (x : ℝ) : fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) =
      normalizerResidual p h+(1+h 1)*halfDelta p true (h 0) x+
      (1+h 2)*halfDelta p false (h 0) x+
      h 1*halfRateScore p true x+h 2*halfRateScore p false x := by
    rw [RateupSgedSideMean.fixed_cusp_contrast_eq]; ring
  simp_rw [he]
  have e1 := centeredSum_add sample ((((integrable_const (normalizerResidual p h)).add hA).add hB).add hS) hT n w
  have e2 := centeredSum_add sample (((integrable_const (normalizerResidual p h)).add hA).add hB) hS n w
  have e3 := centeredSum_add sample ((integrable_const (normalizerResidual p h)).add hA) hB n w
  have e4 := centeredSum_add sample (integrable_const (normalizerResidual p h)) hA n w
  simp only [Pi.add_def] at e1 e2 e3 e4
  rw [e1,e2,e3,e4]
  simp only [centeredSum_const,centeredSum_mul,zero_add]

local notation "V" => EuclideanSpace ℝ (Fin 3)

noncomputable def gauge (p : Parameter) (φ : ℝ → ℝ) (u : V) :=
  φ |(u-fixedTruth p) 0|+((u-fixedTruth p) 1)^2+((u-fixedTruth p) 2)^2

theorem fixed_shell_of_sides {p : Parameter} (hp : p∈domain) (hv : p.1≤1)
    (sample : IIDSample P (law p)) (φ : ℝ → ℝ) (hφ0 : φ 0=0)
    (hφc : Continuous φ) {R : ℝ} (hR : 0<R) (hR1 : R≤1/2)
    (hφm : StrictMonoOn φ (Icc 0 R))
    (hsides : ∀ left : Bool, ∃ B≥(0:ℝ), ∀ r>0, r≤R → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-p.2.1|≤r ∧
        a ≤ |centeredSum sample (fun x ↦ halfCriterion p left x t-halfCriterion p left x p.2.1) n w|}
        ≤ ENNReal.ofReal (B*φ r/a^2)) :
    ∃ B≥(0:ℝ), ∀ ρ>0, ∀ n : ℕ, ∀ a>0,
      P {w | ∃ u : V, ‖u-fixedTruth p‖≤R ∧ gauge p φ u≤ρ ∧
        a≤∑ i ∈ Finset.range n, (fixedCriterion p (sample.obs i w) u-fixedCriterion p (sample.obs i w) (fixedTruth p)-
          ∫ x,fixedCriterion p x u-fixedCriterion p x (fixedTruth p) ∂law p)}
        ≤ ENNReal.ofReal (B*(n:ℝ)*ρ/a^2) := by
  let := probability hp
  obtain ⟨L,hL,hleft⟩ := hsides true
  obtain ⟨M,hM,hright⟩ := hsides false
  let S := ∫ x,halfRateScore p true x^2 ∂law p
  let T := ∫ x,halfRateScore p false x^2 ∂law p
  have hS : 0≤S := integral_nonneg fun _ ↦ sq_nonneg _
  have hT : 0≤T := integral_nonneg fun _ ↦ sq_nonneg _
  refine ⟨64*L+64*M+16*S+16*T,by positivity,?_⟩
  intro ρ hρ n a ha
  by_cases hn : n=0
  · subst n; simp [ha.not_ge]
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hφR : 0<φ R := by
    rw [← hφ0]
    exact hφm ⟨le_rfl,hR.le⟩ ⟨hR.le,le_rfl⟩ hR
  obtain ⟨r,hrI,hrφ⟩ := intermediate_value_Icc hR.le hφc.continuousOn
    (show min (φ R) ρ∈Icc (φ 0) (φ R) by rw [hφ0]; exact ⟨le_min hφR.le hρ.le,min_le_left _ _⟩)
  have hr : 0<r := by
    by_contra! h
    have he := le_antisymm h hrI.1
    rw [he,hφ0] at hrφ
    exact (lt_min hφR hρ).ne' hrφ.symm
  let b := a/(8*sqrt (n:ℝ))
  let d := a/(4*sqrt (n:ℝ)*sqrt ρ)
  have hb : 0<b := by dsimp [b]; positivity
  have hd : 0<d := by dsimp [d]; positivity
  let A (left : Bool) := {w | ∃ t : ℝ, |t-p.2.1|≤r ∧
        b≤|centeredSum sample (fun x ↦ halfCriterion p left x t-halfCriterion p left x p.2.1) n w|}
  let C (left : Bool) := {w | d≤|centeredSum sample (halfRateScore p left) n w|}
  have hA : P (A true)≤ENNReal.ofReal (64*L*(n:ℝ)*ρ/a^2) := by
    refine (hleft r hr hrI.2 n b hb).trans (ENNReal.ofReal_le_ofReal ?_)
    rw [show L*φ r/b^2=64*L*(n:ℝ)*φ r/a^2 by
      dsimp [b]; field_simp [ha.ne', (sqrt_pos.2 hn0).ne']; rw [sq_sqrt hn0.le]; ring]
    gcongr
    exact hrφ.le.trans (min_le_right _ _)
  have hB : P (A false)≤ENNReal.ofReal (64*M*(n:ℝ)*ρ/a^2) := by
    refine (hright r hr hrI.2 n b hb).trans (ENNReal.ofReal_le_ofReal ?_)
    rw [show M*φ r/b^2=64*M*(n:ℝ)*φ r/a^2 by
      dsimp [b]; field_simp [ha.ne', (sqrt_pos.2 hn0).ne']; rw [sq_sqrt hn0.le]; ring]
    gcongr
    exact hrφ.le.trans (min_le_right _ _)
  have hC (left : Bool) : P (C left)≤ENNReal.ofReal (16*(∫ x,halfRateScore p left x^2 ∂law p)*(n:ℝ)*ρ/a^2) := by
    have hm : Measurable (halfRateScore p left) := measurable_const.sub (halfPower_measurable p left _)
    refine (centeredSum_tail sample hm (halfRateScore_memLp hp left) n hd).trans ?_
    rw [← ENNReal.ofReal_pow hd.le,← ENNReal.ofReal_div_of_pos (sq_pos_of_pos hd)]
    apply ENNReal.ofReal_le_ofReal
    have he : d^2=a^2/(16*(n:ℝ)*ρ) := by
      dsimp [d]; rw [div_pow,mul_pow,mul_pow,sq_sqrt hn0.le,sq_sqrt hρ.le]; ring
    rw [he]
    field_simp
    ring_nf; rfl
  have hsub : {w | ∃ u : V, ‖u-fixedTruth p‖≤R ∧ gauge p φ u≤ρ ∧
        a≤∑ i ∈ Finset.range n, (fixedCriterion p (sample.obs i w) u-fixedCriterion p (sample.obs i w) (fixedTruth p)-
          ∫ x,fixedCriterion p x u-fixedCriterion p x (fixedTruth p) ∂law p)}
      ⊆ A true ∪ A false ∪ C true ∪ C false := by
    intro w hw
    obtain ⟨u,hu,hg,hsum⟩ := hw
    let h := u-fixedTruth p
    have heu : fixedTruth p+h=u := by dsimp [h]; abel
    have hcoord (i : Fin 3) : |h i|≤R := (by
      rw [← Real.norm_eq_abs]; exact PiLp.norm_apply_le h i : |h i|≤‖h‖).trans hu
    have hφ : 0≤φ |h 0| := by
      rw [← hφ0]
      exact hφm.monotoneOn ⟨le_rfl,hR.le⟩ ⟨abs_nonneg _,hcoord 0⟩ (abs_nonneg _)
    change φ |h 0|+h 1^2+h 2^2≤ρ at hg
    have h0 : |h 0|≤r := by
      by_contra! hh
      have hlt := hφm hrI ⟨abs_nonneg _,hcoord 0⟩ hh
      have hle := hφm.monotoneOn ⟨abs_nonneg _,hcoord 0⟩ ⟨hR.le,le_rfl⟩ (hcoord 0)
      rw [hrφ] at hlt
      have hm : φ |h 0|≤ρ := by nlinarith [sq_nonneg (h 1),sq_nonneg (h 2)]
      exact (not_lt_of_ge (le_min hle hm)) hlt
    have hwidth (i : Fin 3) (hi : i=1 ∨ i=2) : |h i|≤sqrt ρ := by
      rw [← sqrt_sq_eq_abs]
      apply sqrt_le_sqrt
      rcases hi with rfl|rfl <;> nlinarith [sq_nonneg (h 1),sq_nonneg (h 2)]
    by_contra hh
    have hleftbad : w∉A true := fun h ↦ hh (Or.inl (Or.inl (Or.inl h)))
    have hrightbad : w∉A false := fun h ↦ hh (Or.inl (Or.inl (Or.inr h)))
    have hSbad : w∉C true := fun h ↦ hh (Or.inl (Or.inr h))
    have hTbad : w∉C false := fun h ↦ hh (Or.inr h)
    have hside (left : Bool) (hh : w∉A left) :
        |centeredSum sample (halfDelta p left (h 0)) n w|<b := by
      apply not_le.mp
      intro hb'
      apply hh
      refine ⟨p.2.1+h 0,by simpa using h0,?_⟩
      exact hb'
    have h1 (i : Fin 3) (left : Bool) (hh : w∉A left) :
        (1+h i)*centeredSum sample (halfDelta p left (h 0)) n w < 2*b := by
      calc
        _ ≤ |(1+h i)*centeredSum sample (halfDelta p left (h 0)) n w| := le_abs_self _
        _ = |1+h i| *|centeredSum sample (halfDelta p left (h 0)) n w| := abs_mul _ _
        _ ≤ 2*|centeredSum sample (halfDelta p left (h 0)) n w| := by
          apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
          have ht := abs_le.mp (hcoord i)
          apply abs_le.mpr
          constructor <;> linarith [ht.1,ht.2]
        _ < _ := by linarith [hside left hh]
    have h2 (i : Fin 3) (hi : i=1 ∨ i=2) (left : Bool) (hh : w∉C left) :
        h i*centeredSum sample (halfRateScore p left) n w < sqrt ρ*d := by
      calc
        _ ≤ |h i*centeredSum sample (halfRateScore p left) n w| := le_abs_self _
        _ = |h i| *|centeredSum sample (halfRateScore p left) n w| := abs_mul _ _
        _ ≤ sqrt ρ*|centeredSum sample (halfRateScore p left) n w| :=
          mul_le_mul_of_nonneg_right (hwidth i hi) (abs_nonneg _)
        _ < _ := mul_lt_mul_of_pos_left (not_le.mp hh) (sqrt_pos.2 hρ)
    have hsum' : a/sqrt (n:ℝ) ≤ centeredSum sample
        (fun x ↦ fixedCriterion p x u-fixedCriterion p x (fixedTruth p)) n w := by
      unfold centeredSum empiricalProcess normalizedScore
      simp only [smul_eq_mul]
      rw [div_eq_inv_mul]
      exact mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr (sqrt_nonneg _))
    rw [← heu,fixed_cusp_centered_eq hp hv] at hsum'
    have he : 4*b+2*sqrt ρ*d=a/sqrt (n:ℝ) := by dsimp [b,d]; field_simp; ring
    linarith [h1 1 true hleftbad,h1 2 false hrightbad,h2 1 (Or.inl rfl) true hSbad,h2 2 (Or.inr rfl) false hTbad]
  refine (measure_mono hsub).trans ((measure_union_le _ _).trans ?_)
  refine (add_le_add ((measure_union_le _ _).trans (add_le_add ((measure_union_le _ _).trans (add_le_add hA hB)) (hC true))) (hC false)).trans ?_
  change ENNReal.ofReal _+ENNReal.ofReal _+ENNReal.ofReal (16*S*(n:ℝ)*ρ/a^2)+ENNReal.ofReal (16*T*(n:ℝ)*ρ/a^2) ≤ _
  rw [← ENNReal.ofReal_add (by positivity) (by positivity),
    ← ENNReal.ofReal_add (by positivity) (by positivity),
    ← ENNReal.ofReal_add (by positivity) (by positivity)]
  apply ENNReal.ofReal_le_ofReal
  ring_nf; rfl

theorem fixed_gauge_rate {p : Parameter} (hp : p∈domain) (hv : p.1≤1)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆fixedRateDomain)
    (htruth : fixedTruth p∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) D m)
    (φ : ℝ → ℝ) (hφ0 : φ 0=0) (hφc : Continuous φ)
    (hφm : StrictMonoOn φ (Icc 0 1))
    (hdrift : ∃ c>0, ∃ R>0, ∀ h : V, ‖h‖≤R →
      (∫ x,fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) ∂law p)≤
        -c*(φ |h 0|+h 1^2+h 2^2))
    (hsides : ∀ left : Bool, ∃ B≥(0:ℝ), ∀ r>0, r≤1/2 → ∀ n : ℕ, ∀ a>0,
      P {w | ∃ t : ℝ, |t-p.2.1|≤r ∧
        a ≤ |centeredSum sample (fun x ↦ halfCriterion p left x t-halfCriterion p left x p.2.1) n w|}
        ≤ ENNReal.ofReal (B*φ r/a^2)) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge p φ (m.estimate n w)}<η := by
  obtain ⟨c,hc,R,hR,hdr⟩ := hdrift
  let r := min R (1/2)
  have hr : 0<r := lt_min hR (by norm_num)
  have hr1 : r≤1/2 := min_le_right _ _
  let A := D ∩ {u | ‖u-fixedTruth p‖≤r}
  have hA : fixedTruth p∈A := ⟨htruth,by simp [hr.le]⟩
  have hcons := fixed_rate_consistent hp sample hD htruth m hm
  have hnear : Tendsto (fun n ↦ P {w | 1≤gauge p φ (m.estimate n w)}) atTop (𝓝 0) := by
    have hg : Continuous (gauge p φ) := by
      unfold gauge
      have hh (i : Fin 3) : Continuous (fun u : V ↦ (u-fixedTruth p) i) :=
        (PiLp.continuous_apply 2 _ i).comp (continuous_id.sub continuous_const)
      exact ((hφc.comp (hh 0).abs).add ((hh 1).pow 2)).add ((hh 2).pow 2)
    have h := consistent_map hcons hg.continuousAt
    have he : gauge p φ (fixedTruth p)=0 := by simp [gauge,hφ0]
    rw [he] at h
    have ht := tendstoInMeasure_iff_dist.mp h 1 zero_lt_one
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    change 1≤gauge p φ (m.estimate n w) at hw
    change 1≤dist (gauge p φ (m.estimate n w)) 0
    rw [Real.dist_eq,sub_zero]
    exact hw.trans (le_abs_self _)
  have hfit : MaximizesInProbability sample (fixedCriterion p) A m := by
    have hbad := tendstoInMeasure_iff_dist.mp hcons r hr
    have ht := hm.add hbad
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using ht)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t := {w | ¬ (m.estimate n w∈D ∧
      IsMaxOn (sampleLogLikelihood sample (fixedCriterion p) n w) D (m.estimate n w))} ∪
      {w | r≤dist (m.estimate n w) (fixedTruth p)}) ?_).trans (by simpa only [not_and] using (measure_union_le (μ:=P) {w | ¬ (m.estimate n w∈D ∧ IsMaxOn (sampleLogLikelihood sample (fixedCriterion p) n w) D (m.estimate n w))} {w | r≤dist (m.estimate n w) (fixedTruth p)}))
    intro w hw
    by_contra hh
    have hf : m.estimate n w∈D ∧ IsMaxOn (sampleLogLikelihood sample (fixedCriterion p) n w) D (m.estimate n w) :=
      not_not.mp (fun h ↦ hh (Or.inl h))
    have hclose : dist (m.estimate n w) (fixedTruth p)<r := not_le.mp (fun h ↦ hh (Or.inr h))
    exact hw ⟨⟨hf.1,by change ‖m.estimate n w-fixedTruth p‖≤r; rw [← dist_eq_norm]; exact hclose.le⟩,fun u hu ↦ hf.2 hu.1⟩
  obtain ⟨B,hB,htail⟩ := fixed_shell_of_sides hp hv sample φ hφ0 hφc hr hr1
    (hφm.mono (by intro x hx; exact ⟨hx.1,hx.2.trans (by linarith)⟩))
    (fun left ↦ by
      obtain ⟨B,hB,h⟩ := hsides left
      exact ⟨B,hB,fun s hs hs' ↦ h s hs (hs'.trans hr1)⟩)
  apply RateupAnisotropicPeeling.gauge_rate_of_shell_tail hc hB zero_lt_one sample
    (fixedCriterion p) m (fixedTruth p) (gauge p φ) A hA hnear hfit
  · intro u hu _
    have h := hdr (u-fixedTruth p) (hu.2.trans (min_le_left _ _))
    have he : fixedTruth p+(u-fixedTruth p)=u := by abel
    rwa [he] at h
  · intro ρ hρ _ n a ha
    refine (measure_mono ?_).trans (htail ρ hρ n a ha)
    intro w hw
    obtain ⟨u,hu,hg,hs⟩ := hw
    exact ⟨u,hu.2,hg,hs⟩

theorem fixed_subcritical_gauge_rate {p : Parameter} (hp : p∈domain) (hv : p.1<1/2)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆fixedRateDomain)
    (htruth : fixedTruth p∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) D m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge p (fun t ↦ t^(2*p.1+1)) (m.estimate n w)}<η := by
  let := probability hp
  have hq : 1<2*p.1+1 := by linarith [hp.1]
  apply fixed_gauge_rate hp (by linarith) sample hD htruth m hm (fun t ↦ t^(2*p.1+1)) (zero_rpow (by linarith))
    (continuous_rpow_const (by linarith)) (by intro x hx y hy hxy; exact rpow_lt_rpow hx.1 hxy (by linarith)) (RateupSgedSideMean.fixed_subcritical_drift hp hv)
  · intro left
    obtain ⟨L,hL,hi⟩ := RateupSgedSideModulus.subcritical_half_increment hp hv left
    obtain ⟨B,hB,h⟩ := absolute_power_shell hq sample (halfCriterion p left) ⟨L,hL⟩
      (RateupSgedSideModulus.halfCriterion_measurable hp left)
      (half_contrast_memLp hp (by linarith) left) hi (halfCriterion_continuous hp left)
    exact ⟨B,hB,fun r hr _ ↦ h r hr⟩

theorem fixed_critical_gauge_rate {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    (sample : IIDSample P (law p)) {D : Set V} (hD : D⊆fixedRateDomain)
    (htruth : fixedTruth p∈D) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (fixedCriterion p) D m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge p Cusp.criticalGauge (m.estimate n w)}<η := by
  let := probability hp
  apply fixed_gauge_rate hp (by linarith) sample hD htruth m hm _
    Cusp.criticalGauge_zero Cusp.criticalGauge_continuous Cusp.criticalGauge_strictMono
    (RateupSgedSideMean.fixed_critical_drift hp hv)
  intro left
  obtain ⟨L,hL,hi⟩ := RateupSgedSideModulus.critical_half_increment hp hv left
  have hLp := half_contrast_memLp hp (by linarith) left
  exact absolute_critical_shell sample (halfCriterion p left) ⟨L,hL⟩
    (RateupSgedSideModulus.halfCriterion_measurable hp left) hLp hi
    (halfCriterion_continuous hp left) (critical_mean_continuous _ ⟨L,hL⟩ hLp hi)

section Reported
local notation "U" => SgedRegular.V
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The actual held-coordinate MLE, without treating a reported scale or skew
as if it were an independent side-width nuisance. The gauge is evaluated
on the exact nonlinear reported-to-kernel chart. -/
theorem held_reported_gauge_rate {p : U} (hp : p∈reportedDomain) (hv : p 2≤1/2)
    (e : Fin k ↪ Fin 4) (hν : (2:Fin 4)∉range e) (t : F)
    (sample : IIDSample P (SgedRegular.law p)) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ SgedRegular.logDensity x (Held.chart (Held.includeCoordinates e) p t z))
      (reportedSlice p hp e t).domain m) :
    ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*gauge (SgedRegular.chart p)
        (if p 2=1/2 then Cusp.criticalGauge else fun r ↦ r^(2*p 2+1))
        (reportedToRate p e t (m.estimate n w))}<η := by
  let q := SgedRegular.chart p
  let θ := reportedSlice p hp e t
  let f := reportedToRate p e t
  let D := f '' θ.domain
  let m' : EstimatorSequence Ω V :=
    ⟨fun n ↦ f ∘ m.estimate n,fun n ↦ (reportedToRate_measurable p e t).comp (m.measurable_estimate n)⟩
  have hq := chart_mem hp
  have hD : D⊆fixedRateDomain := by
    rintro u ⟨z,hz,rfl⟩
    exact reportedToRate_mem hp e hν t z hz
  have ht : fixedTruth q∈D := ⟨t,θ.truth_mem,reportedToRate_truth p hp e t⟩
  have hfit : MaximizesInProbability sample (fixedCriterion q) D m' := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hb hg
    apply hb
    refine ⟨⟨m.estimate n w,hg.1,rfl⟩,?_⟩
    rintro u ⟨z,hz,rfl⟩
    have he (v : F) (hV : v∈θ.domain) :
        sampleLogLikelihood sample (fixedCriterion q) n w (f v) =
        sampleLogLikelihood sample (fun x z ↦ SgedRegular.logDensity x
          (Held.chart (Held.includeCoordinates e) p t z)) n w v :=
      Finset.sum_congr rfl fun i _ ↦ reportedCriterion_eq hp e hν t v hV _
    change sampleLogLikelihood sample (fixedCriterion q) n w (f z)≤
      sampleLogLikelihood sample (fixedCriterion q) n w (f (m.estimate n w))
    rw [he _ hz,he _ hg.1]
    exact hg.2 hz
  by_cases hc : p 2=1/2
  · simp only [hc,ite_true]
    exact fixed_critical_gauge_rate hq (show q.1=1/2 from hc) sample hD ht m' hfit
  · simp only [hc,ite_false]
    exact fixed_subcritical_gauge_rate hq (show q.1<1/2 from lt_of_le_of_ne hv hc) sample hD ht m' hfit
end Reported

end Asymptotics.RateupSgedShell
end
