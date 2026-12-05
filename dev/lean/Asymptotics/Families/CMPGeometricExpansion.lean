module

public import Asymptotics.Families.CMPGeometricMoments
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Held.CoordinateGeneral
import all Asymptotics.Families.FaceHessianCommon
import all UnivariateML.Family.Base8CMP
import all UnivariateML.Family.CMP
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

/-! # One-sided partition estimates at the CMP geometric seam -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.CMPGeometric
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
open UnivariateML.CMP

theorem domain_convex : Convex ℝ domain := by
  intro p hp q hq a b ha hb hab
  change (0 < p 1 ∨ p 1 = 0 ∧ p 0 < 0) at hp
  change (0 < q 1 ∨ q 1 = 0 ∧ q 0 < 0) at hq
  change 0 < (a • p + b • q) 1 ∨
    (a • p + b • q) 1 = 0 ∧ (a • p + b • q) 0 < 0
  simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
  rcases eq_or_lt_of_le ha with rfl | ha'
  · have : b=1 := by linarith
    simpa [this] using hq
  rcases eq_or_lt_of_le hb with rfl | hb'
  · have : a=1 := by linarith
    simpa [this] using hp
  rcases hp with hp|⟨hp,hp'⟩ <;> rcases hq with hq|⟨hq,hq'⟩
  · exact Or.inl (add_pos (mul_pos ha' hp) (mul_pos hb' hq))
  · exact Or.inl (by rw [hq,mul_zero,add_zero]; exact mul_pos ha' hp)
  · exact Or.inl (by rw [hp,mul_zero,zero_add]; exact mul_pos hb' hq)
  · exact Or.inr ⟨by simp [hp,hq],add_neg (mul_neg_of_pos_of_neg ha' hp') (mul_neg_of_pos_of_neg hb' hq')⟩

theorem partition_convex : ConvexOn ℝ domain (fun p ↦ Real.log (Z p)) := by
  refine ⟨domain_convex,?_⟩
  intro p hp q hq a b ha hb hab
  let z := a • p + b • q
  have hz := domain_convex hp hq ha hb hab
  let c := Real.log (Z z)-(a*Real.log (Z p)+b*Real.log (Z q))
  have hpt (k : ℕ) : Real.exp c * mass z k ≤ a*mass p k+b*mass q k := by
    rw [← exp_logDensity hz,← exp_logDensity hp,← exp_logDensity hq,← Real.exp_add]
    have he : c + logDensity k z = a*logDensity k p+b*logDensity k q := by
      simp only [c,z,logDensity,inner_add_right,real_inner_smul_right]
      ring
    rw [he]
    exact convexOn_exp.2 (mem_univ _) (mem_univ _) ha hb hab
  have h1 := (mass_normalized hz).mul_left (Real.exp c)
  have h2 := ((mass_normalized hp).mul_left a).add ((mass_normalized hq).mul_left b)
  have hh := h1.tsum_eq ▸ h2.tsum_eq ▸ h1.summable.tsum_le_tsum hpt h2.summable
  simp only [mul_one,hab] at hh
  have hc := Real.exp_le_one_iff.mp hh
  change Real.log (Z z) ≤ a*Real.log (Z p)+b*Real.log (Z q)
  linarith [show c = _ from rfl]

theorem logDensity_concave (k : ℕ) : ConcaveOn ℝ domain (logDensity k) := by
  refine ⟨domain_convex,?_⟩
  intro p hp q hq a b ha hb hab
  have hh := partition_convex.2 hp hq ha hb hab
  change Real.log (Z (a • p+b • q)) ≤ a*Real.log (Z p)+b*Real.log (Z q) at hh
  simp only [logDensity,inner_add_right,real_inner_smul_right,smul_eq_mul]
  linarith

theorem exp_remainder (u : ℝ) :
    |Real.exp u-1-u-u^2/2| ≤ |u|^3*Real.exp (max u 0) := by
  let f := fun t : ℝ ↦ Real.exp (u*t)
  have hf : ContDiff ℝ 3 f := by unfold f; fun_prop
  have hd (n : ℕ) (t : ℝ) : iteratedDeriv n f t = u^n*Real.exp (u*t) := by
    rw [show f = fun t ↦ Real.exp (u*t) from rfl,iteratedDeriv_exp_const_mul]
  have hw (n : ℕ) (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      iteratedDerivWithin n f (Icc 0 1) t = iteratedDeriv n f t := by
    exact iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc (by norm_num))
      (by unfold f; fun_prop) ht
  have ht := taylor_mean_remainder_bound (n:=2) (a:=0) (b:=1) (x:=1)
    (C:=|u|^3*Real.exp (max u 0)) hf.contDiffOn (by norm_num) (by
      intro y hy
      rw [hw 3 y hy,hd,Real.norm_eq_abs,abs_mul,abs_pow,abs_of_pos (Real.exp_pos _)]
      gcongr
      rcases le_total u 0 with hu|hu
      · exact (mul_nonpos_of_nonpos_of_nonneg hu hy.1).trans (le_max_right _ _)
      · exact (mul_le_of_le_one_right hu hy.2).trans (le_max_left _ _))
  rw [taylorWithinEval_succ f 1, taylorWithinEval_succ f 0,taylor_within_zero_eval] at ht
  rw [hw 1 0 (by norm_num),hw 2 0 (by norm_num),hd,hd] at ht
  norm_num [f,Real.norm_eq_abs] at ht
  have he : |Real.exp u-1-u-u^2/2| = |Real.exp u-(1+u+u^2/2)| := by congr 1; ring
  rw [he]
  have h : 0 ≤ |u|^3*Real.exp (max u 0) := by positivity
  have ht' : |Real.exp u-(1+u+u^2/2)| ≤ |u|^3*Real.exp (max u 0)/2 := by
    convert ht using 1 <;> ring
  exact ht'.trans (by linarith)


theorem stat_inner (v : V) (k : ℕ) :
    ⟪statistic k,v⟫_ℝ = (k:ℝ)*v 0-logFactorial k*v 1 := by
  simp [statistic,PiLp.inner_apply,Fin.sum_univ_two]
  ring

theorem stat_bound (v : V) (k : ℕ) :
    |⟪statistic k,v⟫_ℝ| ≤ 2*(k:ℝ)^2*‖v‖ := by
  rw [stat_inner]
  have hk : (k:ℝ) ≤ (k:ℝ)^2 := by
    rcases Nat.eq_zero_or_pos k with rfl|hk
    · norm_num
    · have hh : (1:ℝ)≤k := by exact_mod_cast hk
      nlinarith
  have hl := UnivariateML.Base8CMP.logFactorial_bounds k
  calc
    _ ≤ |(k:ℝ)*v 0|+|logFactorial k*v 1| := abs_sub _ _
    _ ≤ (k:ℝ)^2*‖v‖+(k:ℝ)^2*‖v‖ := by
      rw [abs_mul,abs_mul,abs_of_nonneg (Nat.cast_nonneg k),abs_of_nonneg hl.1]
      exact add_le_add (mul_le_mul hk (PiLp.norm_apply_le v 0) (abs_nonneg _) (by positivity))
        (mul_le_mul hl.2 (PiLp.norm_apply_le v 1) (abs_nonneg _) (by positivity))
    _ = _ := by ring

theorem stat_upper {v : V} (hv : 0≤v 1) (k : ℕ) :
    max ⟪statistic k,v⟫_ℝ 0 ≤ ‖v‖*(k:ℝ) := by
  rw [stat_inner]
  apply max_le _ (by positivity)
  have ht : 0≤logFactorial k*v 1 := mul_nonneg (UnivariateML.Base8CMP.logFactorial_bounds k).1 hv
  have hh := (le_abs_self (v 0)).trans (PiLp.norm_apply_le v 0)
  linarith [mul_le_mul_of_nonneg_left hh (Nat.cast_nonneg k : (0:ℝ)≤k)]

theorem stat_memLp {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    MemLp (fun k ↦ ⟪statistic k,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (statistic_memLp hp hz i).mul_const (v i)

theorem stat_mean {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    (∫ k,⟪statistic k,v⟫_ℝ ∂law p) = ⟪mean p,v⟫_ℝ := by
  simp only [PiLp.inner_apply,Real.inner_apply,mean]
  rw [integral_finsetSum _ (fun i _ ↦ ((statistic_memLp hp hz i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const]

theorem ratio_integral {p v : V} (hp : p∈domain) (hq : p+v∈domain)
    (hi : Integrable (fun k ↦ Real.exp ⟪statistic k,v⟫_ℝ) (law p)) :
    (∫ k,Real.exp ⟪statistic k,v⟫_ℝ ∂law p) = Z (p+v)/Z p := by
  have h := DiscreteCommon.hasSum_integral_mass (mass p) (singleton hp) hi
  have hh := (summable_weight (η:=(p+v) 0) (ν:=(p+v) 1) hq).hasSum.div_const (Z p)
  change HasSum (fun k ↦ weight ((p+v) 0) ((p+v) 1) k/Z p) (Z (p+v)/Z p) at hh
  apply h.unique
  convert hh using 1
  funext k
  rw [mass,weight,div_mul_eq_mul_div,← Real.exp_add,stat_inner,weight]
  congr 2
  simp [PiLp.add_apply]
  ring

theorem ratio_remainder {p : V} (hp : p 0<0) (hz : p 1=0) {r : ℝ}
    (hr : p 0+r<0) :
    ∃ C : ℝ, 0≤C ∧ ∀ v : V, 0≤v 1 → ‖v‖≤r → p+v∈domain →
    |Z (p+v)/Z p-1-⟪mean p,v⟫_ℝ-(∫ k,⟪statistic k,v⟫_ℝ^2 ∂law p)/2| ≤ C*‖v‖^3 := by
  let B := fun k : ℕ ↦ 8*(k:ℝ)^6*Real.exp (r*k)
  have hB : Integrable B (law p) := by
    convert (tilted_moment hp hz hr 6).const_mul 8 using 1
    funext k
    simp [B]; ring
  refine ⟨∫ k,B k ∂law p,integral_nonneg (fun k ↦ by unfold B; positivity),?_⟩
  intro v hv hvr hq
  let u := fun k ↦ ⟪statistic k,v⟫_ℝ
  have he : Integrable (fun k ↦ Real.exp (u k)) (law p) :=
    (show Integrable (fun k : ℕ ↦ Real.exp (r*k)) (law p) by simpa using tilted_moment hp hz hr 0).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun k ↦ by
        rw [Real.norm_of_nonneg (Real.exp_pos _).le]
        apply Real.exp_le_exp.mpr
        exact (le_max_left _ _).trans ((stat_upper hv k).trans (mul_le_mul_of_nonneg_right hvr (Nat.cast_nonneg _))))
  have h1 := (stat_memLp hp hz v).integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mp (stat_memLp hp hz v)
  have hbound (k : ℕ) : |Real.exp (u k)-1-u k-(u k)^2/2| ≤ B k*‖v‖^3 := by
    calc
      _ ≤ |u k|^3*Real.exp (max (u k) 0) := exp_remainder _
      _ ≤ (2*(k:ℝ)^2*‖v‖)^3*Real.exp (r*k) := by
        gcongr
        · exact stat_bound v k
        · exact (stat_upper hv k).trans (mul_le_mul_of_nonneg_right hvr (Nat.cast_nonneg _))
      _ = _ := by unfold B; ring
  have hh := integral_mono_of_nonneg (f:=fun k ↦ |Real.exp (u k)-1-u k-(u k)^2/2|)
    (ae_of_all _ fun _ ↦ abs_nonneg _) (hB.mul_const (‖v‖^3)) (ae_of_all _ hbound)
  have hnorm := norm_integral_le_integral_norm (μ:=law p) (f:=fun k ↦ Real.exp (u k)-1-u k-(u k)^2/2)
  simp only [Real.norm_eq_abs] at hnorm
  have hlast := hnorm.trans hh
  rw [integral_sub (f:=fun k ↦ Real.exp (u k)-1-u k) (g:=fun k ↦ (u k)^2/2) ((he.sub (integrable_const 1)).sub h1) (h2.div_const 2),
    integral_sub (f:=fun k ↦ Real.exp (u k)-1) (g:=u) (he.sub (integrable_const 1)) h1,integral_sub (f:=fun k ↦ Real.exp (u k)) (g:=fun _ ↦ (1:ℝ)) he (integrable_const 1),
    integral_div,integral_const,integral_mul_const] at hlast
  simpa [u,ratio_integral (truth_mem hp hz) hq he,stat_mean hp hz v] using hlast

theorem log_remainder {x : ℝ} (hx : |x|≤1/2) :
    |Real.log (1+x)-x+x^2/2|≤2*|x|^3 := by
  have h := Real.abs_log_sub_add_sum_range_le (x := -x) (by rw [abs_neg]; linarith) 2
  norm_num [Finset.sum_range_succ] at h
  have hh : |Real.log (1+x)-x+x^2/2| ≤ |x|^3/(1-|x|) := by
    convert h using 1 <;> ring_nf
  exact hh.trans ((div_le_iff₀ (by linarith)).mpr (by
    have hn := abs_nonneg x
    nlinarith [mul_nonneg (show 0≤|x|^3 by positivity) (show 0≤1-2*|x| by linarith)]))

theorem stat_second_bound {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    0≤ (∫ k,⟪statistic k,v⟫_ℝ^2 ∂law p)/2 ∧
    (∫ k,⟪statistic k,v⟫_ℝ^2 ∂law p)/2 ≤
      (2*∫ k,(k:ℝ)^4 ∂law p)*‖v‖^2 := by
  refine ⟨div_nonneg (integral_nonneg (fun _ ↦ sq_nonneg _)) (by norm_num),?_⟩
  have h := integral_mono_of_nonneg (μ:=law p) (f:=fun k ↦ ⟪statistic k,v⟫_ℝ^2)
    (ae_of_all _ fun _ ↦ sq_nonneg _) ((count_power hp hz 4).mul_const (4*‖v‖^2))
    (ae_of_all _ fun k ↦ by
      calc
        _ = |⟪statistic k,v⟫_ℝ|^2 := (sq_abs _).symm
        _ ≤ (2*(k:ℝ)^2*‖v‖)^2 := pow_le_pow_left₀ (abs_nonneg _) (stat_bound v k) 2
        _ = _ := by ring)
  rw [integral_mul_const] at h
  linarith

theorem stat_variance {p : V} (hp : p 0<0) (hz : p 1=0) (v : V) :
    (∫ k,⟪statistic k,v⟫_ℝ^2 ∂law p) - ⟪mean p,v⟫_ℝ^2 =
      ⟪op (information p) v,v⟫_ℝ := by
  rw [← score_projection_variance hp hz,
    variance_eq_sub (score_projection_memLp hp hz v),score_projection_mean hp hz]
  have hi := (stat_memLp hp hz v).integrable (by norm_num)
  have h2 := (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mp (stat_memLp hp hz v)
  have he (k : ℕ) : ⟪score p k,v⟫_ℝ^2 =
      ⟪statistic k,v⟫_ℝ^2-⟪statistic k,v⟫_ℝ*(2*⟪mean p,v⟫_ℝ)+⟪mean p,v⟫_ℝ^2 := by
    rw [score,inner_sub_left]; ring
  simp only [Pi.pow_apply,zero_pow (by decide : 2 ≠ 0),sub_zero]
  simp_rw [he]
  rw [integral_add (f:=fun k ↦ ⟪statistic k,v⟫_ℝ^2-⟪statistic k,v⟫_ℝ*(2*⟪mean p,v⟫_ℝ)) (g:=fun _ ↦ ⟪mean p,v⟫_ℝ^2) (h2.sub (hi.mul_const _)) (integrable_const _),
    integral_sub (f:=fun k ↦ ⟪statistic k,v⟫_ℝ^2) (g:=fun k ↦ ⟪statistic k,v⟫_ℝ*(2*⟪mean p,v⟫_ℝ)) h2 (hi.mul_const _),integral_mul_const,integral_const,stat_mean hp hz]
  simp
  ring

set_option maxHeartbeats 800000 in
theorem log_partition_remainder {p : V} (hp : p 0<0) (hz : p 1=0) :
    ∃ r C : ℝ, 0<r ∧ 0≤C ∧ ∀ v : V, 0≤v 1 → ‖v‖≤r → p+v∈domain →
      |Real.log (Z (p+v))-Real.log (Z p)-⟪mean p,v⟫_ℝ-
        ⟪op (information p) v,v⟫_ℝ/2| ≤ C*‖v‖^3 := by
  let r0 := -p 0/2
  obtain ⟨C,hC,hR⟩ := ratio_remainder hp hz (r:=r0) (by dsimp [r0]; linarith)
  let A := ‖mean p‖
  let B := 2*∫ k,(k:ℝ)^4 ∂law p
  let K := A+B+C+1
  have hA : 0≤A := norm_nonneg _
  have hB : 0≤B := mul_nonneg (by norm_num) (integral_nonneg (fun _ ↦ by positivity))
  have hK : 0<K := by dsimp [K]; linarith
  let r := min r0 (min 1 (1/(2*K)))
  have hr : 0<r := lt_min (by dsimp [r0]; linarith) (lt_min (by norm_num) (by positivity))
  refine ⟨r,C+2*K^3+(B+C)*(K+A)/2,hr,by positivity,?_⟩
  intro v hv hvr hq
  let t := ‖v‖
  let m := ⟪mean p,v⟫_ℝ
  let b := (∫ k,⟪statistic k,v⟫_ℝ^2 ∂law p)/2
  let e := Z (p+v)/Z p-1
  have ht : 0≤t := norm_nonneg _
  have ht1 : t≤1 := hvr.trans ((min_le_right _ _).trans (min_le_left _ _))
  have htr : t≤r0 := hvr.trans (min_le_left _ _)
  have hm : |m|≤A*t := abs_real_inner_le_norm _ _
  have ⟨hb,hbt⟩ := stat_second_bound hp hz v
  have he : |e-m-b|≤C*t^3 := hR v hv htr hq
  have ht3 : t^3≤t^2 := by nlinarith [mul_nonneg (sq_nonneg t) (sub_nonneg.mpr ht1)]
  have ht2 : t^2≤t := by nlinarith [mul_nonneg ht (sub_nonneg.mpr ht1)]
  have hem : |e-m|≤(B+C)*t^2 := by
    calc
      _ = |(e-m-b)+b| := by congr 1; ring
      _ ≤ |e-m-b|+|b| := abs_add_le _ _
      _ ≤ _ := by
        rw [abs_of_nonneg hb]
        nlinarith [mul_le_mul_of_nonneg_left ht3 hC]
  have het : |e|≤K*t := by
    calc
      _ = |(e-m)+m| := by congr 1; ring
      _ ≤ |e-m|+|m| := abs_add_le _ _
      _ ≤ _ := by
        dsimp [K]
        nlinarith [mul_le_mul_of_nonneg_left ht2 (add_nonneg hB hC)]
  have hehalf : |e|≤1/2 := het.trans (by
    have h := hvr.trans ((min_le_right _ _).trans (min_le_right _ _))
    change t≤1/(2*K) at h
    have h' := (le_div_iff₀ (show 0<2*K by positivity)).mp h
    nlinarith)
  have hsum : |e+m|≤(K+A)*t := (abs_add_le _ _).trans (by linarith)
  have hsq : |e^2-m^2|≤(B+C)*(K+A)*t^3 := by
    rw [show e^2-m^2=(e-m)*(e+m) by ring,abs_mul]
    calc
      _ ≤ ((B+C)*t^2)*((K+A)*t) := mul_le_mul hem hsum (abs_nonneg _) (by positivity)
      _ = _ := by ring
  have hlog := log_remainder hehalf
  have hlog' : |Real.log (1+e)-e+e^2/2|≤2*K^3*t^3 := by
    apply hlog.trans
    calc
      _ ≤ 2*(K*t)^3 := by gcongr
      _ = _ := by ring
  have hid : Real.log (Z (p+v))-Real.log (Z p)=Real.log (1+e) := by
    rw [← Real.log_div (Z_pos hq).ne' (Z_pos (truth_mem hp hz)).ne']
    congr 1
    dsimp [e]; ring
  have hvar : ⟪op (information p) v,v⟫_ℝ/2=b-m^2/2 := by
    dsimp [b,m]
    linarith [stat_variance hp hz v]
  rw [hid,hvar]
  calc
    _ = |(Real.log (1+e)-e+e^2/2)+(e-m-b)-(e^2-m^2)/2| := by congr 1; ring
    _ ≤ |Real.log (1+e)-e+e^2/2|+|e-m-b|+|(e^2-m^2)/2| :=
      (abs_sub _ _).trans (add_le_add (abs_add_le _ _) le_rfl)
    _ ≤ _ := by rw [abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]; nlinarith

open Face

theorem domain_nonneg {p : V} (hp : p∈domain) : 0≤p 1 := by
  rcases hp with h|⟨h,_⟩
  · exact h.le
  · exact h.ge

theorem partition_measurable : Measurable (fun p : V ↦ Real.log (Z p)) := by
  apply Measurable.log
  unfold Z
  apply Measurable.tsum
  intro k
  unfold weight
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem sample_measurable {p : V} (s : IIDSample P (law p)) {f : Ω → V}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s logDensity n ω (f ω)) P := by
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hi : Continuous (fun z : V × V ↦ ⟪z.1,z.2⟫_ℝ) := by fun_prop
  have hm : Measurable statistic := Measurable.of_discrete
  exact (hi.measurable.comp_aemeasurable
    ((hm.comp_aemeasurable (s.law i).aemeasurable).prodMk hf)).sub
      (partition_measurable.comp_aemeasurable hf)

theorem contrast_eq {p : V} (s : IIDSample P (law p)) (n : ℕ) (hn : 0<n) (ω : Ω) (h : V) :
    contrast s logDensity p n ω h -
      criterion (op (information p)) (normalizedScore s (score p) n ω) h =
    (n:ℝ)*(Real.log (Z (localMap p n h))-Real.log (Z p)-
      ⟪mean p,(scale n)⁻¹ • h⟫_ℝ-
      ⟪op (information p) ((scale n)⁻¹ • h),(scale n)⁻¹ • h⟫_ℝ/2) := by
  have hs : scale n ^ 2 = n := by rw [scale_eq hn,Real.sq_sqrt (by positivity)]
  have hn0 := (scale_pos n).ne'
  unfold contrast criterion normalizedScore sampleLogLikelihood score logDensity
  simp only [localMap_apply,inner_add_right,real_inner_smul_right,real_inner_smul_left,
    map_smul,← scale_eq hn, sum_inner,inner_sub_left]
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul]
  field_simp
  ring_nf
  rw [hs]

theorem uniform_expansion {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (law p)) {D : Set V} (hD : D⊆domain) :
    UniformExpansion P (localDomain D p) (contrast s logDensity p)
      (op (information p)) (normalizedScore s (score p)) := by
  obtain ⟨r,C,hr,hC,hR⟩ := log_partition_remainder hp hz
  intro R ε hε
  have hroot : Tendsto scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  have he : ∀ᶠ n in atTop, P {ω | ∃ h ∈ localDomain D p n, ‖h‖ ≤ R ∧
      ε ≤ |contrast s logDensity p n ω h -
        criterion (op (information p)) (normalizedScore s (score p) n ω) h|} = 0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ),
      hroot.eventually (eventually_gt_atTop (max (R/r) (C*R^3/ε)))] with n hn hnlarge
    have hs := scale_pos n
    have hs2 : scale n^2 = n := by rw [scale_eq hn,Real.sq_sqrt (by positivity)]
    have hset : {ω | ∃ h ∈ localDomain D p n, ‖h‖ ≤ R ∧
        ε ≤ |contrast s logDensity p n ω h -
          criterion (op (information p)) (normalizedScore s (score p) n ω) h|} = ∅ := by
      apply Set.eq_empty_iff_forall_notMem.mpr
      intro ω
      rintro ⟨h,hh,hRh,herr⟩
      have hRn : 0≤R := (norm_nonneg h).trans hRh
      let v := (scale n)⁻¹ • h
      have hq : p+v ∈ domain := hD hh
      have hv : 0≤v 1 := by
        have h := domain_nonneg hq
        simpa [PiLp.add_apply,hz] using h
      have hvnorm : ‖v‖ = ‖h‖/scale n := by
        rw [show v=(scale n)⁻¹ • h from rfl,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hs.le)]
        ring
      have hvr : ‖v‖≤r := by
        rw [hvnorm,div_le_iff₀ hs]
        have ht := (div_lt_iff₀ hr).mp ((le_max_left _ _).trans_lt hnlarge)
        linarith
      have hb := hR v hv hvr hq
      rw [contrast_eq s n hn ω h,abs_mul,abs_of_nonneg (Nat.cast_nonneg _)] at herr
      change ε ≤ (n:ℝ)*|Real.log (Z (p+v))-Real.log (Z p)-⟪mean p,v⟫_ℝ-
        ⟪op (information p) v,v⟫_ℝ/2| at herr
      have ht := herr.trans (mul_le_mul_of_nonneg_left hb (Nat.cast_nonneg n))
      rw [hvnorm,← hs2] at ht
      have hbound : scale n^2*(C*(‖h‖/scale n)^3) ≤ C*R^3/scale n := by
        calc
          _ ≤ scale n^2*(C*(R/scale n)^3) := by gcongr
          _ = _ := by field_simp
      have hlt : C*R^3/scale n<ε := by
        apply (div_lt_iff₀ hs).mpr
        have ht := (div_lt_iff₀ hε).mp ((le_max_right _ _).trans_lt hnlarge)
        linarith
      exact (not_lt_of_ge (ht.trans hbound)) hlt
    rw [hset,measure_empty]
  exact tendsto_const_nhds.congr' (he.mono fun _ hn ↦ hn.symm)

def nullDomain : Set V := domain ∩ {p | p 1=0}

theorem null_convex : Convex ℝ nullDomain :=
  domain_convex.inter (FaceHessianCommon.coordinateNull_convex 1)

theorem truth_null {p : V} (hp : p 0<0) (hz : p 1=0) : p∈nullDomain :=
  ⟨truth_mem hp hz,hz⟩

theorem eventual_rate {p h : V} (hp : p 0<0) :
    ∀ᶠ n in atTop, localMap p n h 0<0 := by
  have hs : Tendsto (fun n : ℕ ↦ (scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [scale_eq hn]; rfl
  have hlim : Tendsto (fun n : ℕ ↦ p 0+(scale n)⁻¹*h 0) atTop (𝓝 (p 0)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h 0))
  exact hlim.eventually (Iio_mem_nhds hp)

theorem domain_tangent {p : V} (hp : p 0<0) (hz : p 1=0) :
    tangent domain p = {h | 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ} := by
  have hc : IsClosed {h : V | 0≤h 1} := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)
  have he : tangent domain p = {h : V | 0≤h 1} := by
    apply le_antisymm
    · apply closure_minimal _ hc
      intro h hh
      obtain ⟨n,hn⟩ := mem_iUnion.mp hh
      have hq := domain_nonneg (show localMap p n h∈domain from hn)
      change 0≤p 1+(scale n)⁻¹*h 1 at hq
      rw [hz,zero_add,mul_nonneg_iff_of_pos_left (inv_pos.mpr (scale_pos n))] at hq
      exact hq
    · intro h hh
      obtain ⟨n,hn⟩ := (eventual_rate (h:=h) hp).exists
      apply subset_closure (mem_iUnion.mpr ⟨n,?_⟩)
      change 0<localMap p n h 1 ∨ localMap p n h 1=0 ∧ localMap p n h 0<0
      change 0≤h 1 at hh
      rcases hh.lt_or_eq with hpos|hzero
      · exact Or.inl (by change 0<p 1+(scale n)⁻¹*h 1; rw [hz,zero_add]; exact mul_pos (inv_pos.mpr (scale_pos n)) hpos)
      · exact Or.inr ⟨by change p 1+(scale n)⁻¹*h 1=0; rw [hz,← hzero,mul_zero,zero_add],hn⟩
  rw [he]
  ext h
  change 0≤h 1 ↔ 0≤⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ
  rw [EuclideanSpace.basisFun_inner]

theorem null_tangent {p : V} (hp : p 0<0) (hz : p 1=0) :
    tangent nullDomain p = {h | ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0} := by
  have hc : IsClosed {h : V | h 1=0} := isClosed_eq (PiLp.continuous_apply 2 _ 1) continuous_const
  have he : tangent nullDomain p = {h : V | h 1=0} := by
    apply le_antisymm
    · apply closure_minimal _ hc
      intro h hh
      obtain ⟨n,hn⟩ := mem_iUnion.mp hh
      have hq := (show localMap p n h∈nullDomain from hn).2
      change p 1+(scale n)⁻¹*h 1=0 at hq
      rw [hz,zero_add,mul_eq_zero] at hq
      exact hq.resolve_left (inv_ne_zero (scale_pos n).ne')
    · intro h hh
      obtain ⟨n,hn⟩ := (eventual_rate (h:=h) hp).exists
      have hzero : localMap p n h 1=0 := by
        change p 1+(scale n)⁻¹*h 1=0
        rw [hz,show h 1=0 from hh,mul_zero,zero_add]
      exact subset_closure (mem_iUnion.mpr ⟨n,show localMap p n h∈nullDomain from
        ⟨truth_mem hn hzero,hzero⟩⟩)
  rw [he]
  ext h
  change h 1=0 ↔ ⟪EuclideanSpace.basisFun (Fin 2) ℝ 1,h⟫_ℝ=0
  rw [EuclideanSpace.basisFun_inner]

open FaceHessianCommon (score_clt chiBarLaw)

theorem mle_limit_restricted {p : V} (hp : p 0<0) (hz : p 1=0)
    {D : Set V} (hD : D⊆domain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := Face.concave_mle_limit hd ht (matrixInformation (scoreMoments hp hz).posDef)
    (score_clt (g:=fun x p ↦ score p x) (scoreMoments hp hz) s)
    (uniform_expansion hp hz s hD) (fun k ↦ (logDensity_concave k).subset hD hd) m hm
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))
  exact ⟨h.1,h.2.1⟩

theorem mle_limit_face {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity domain m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent domain p) isClosed_closure (zero_mem_tangent _ _ (truth_mem hp hz)) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hp hz Subset.rfl domain_convex (truth_mem hp hz) s m hm

theorem profile_lr {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (law p)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity domain m)
    (hf : MaximizesInProbability s logDensity nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood s logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let M := information p
  let S := scoreMoments hp hz
  let I := matrixInformation S.posDef
  let v := EuclideanSpace.basisFun (Fin 2) ℝ 1
  have hv : v ≠ 0 := by
    intro h
    have hh := congrArg (fun q : V ↦ q 1) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hpD := truth_mem hp hz
  have hpF := truth_null hp hz
  have hD := (mle_limit_face hp hz s m hm).2
  have hF := (mle_limit_restricted hp hz inter_subset_left null_convex hpF s f hf).2
  have hl := Face.likelihood_ratio_limit domain_convex null_convex hpD hpF I
    (score_clt (g:=fun x p ↦ score p x) S s) (uniform_expansion hp hz s Subset.rfl)
    (uniform_expansion hp hz s inter_subset_left) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))
  let w := op M⁻¹ v
  have hmid (x : V) : op M (op M⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp S.posDef.isUnit),map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op M⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr S.posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr S.posDef).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ domain_convex hpD) (tangent_convex _ _ null_convex hpF)
    (zero_mem_tangent _ _ hpD) (zero_mem_tangent _ _ hpF)
    I (domain_tangent hp hz) (null_tangent hp hz) (fun z : V ↦ (rfl : op M z=op M z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:V) M⁻¹).map
      (fun z ↦ 2 * (criterion (op M) (op M z)
        (argmax (C:=tangent nullDomain p) isClosed_closure (zero_mem_tangent _ _ hpF) I (op M z)) -
        criterion (op M) (op M z)
        (argmax (C:=tangent domain p) isClosed_closure (zero_mem_tangent _ _ hpD) I (op M z)))) = chiBarLaw :=
    by
      unfold chiBarLaw
      convert hLaw.map_eq using 1
      simp only [M]
      congr 1
  simp only [M] at he
  simpa only [Measure.map_id,he] using hl.tendsto

end
end Asymptotics.CMPGeometric

namespace Asymptotics.CMPGeometricHeld
noncomputable section

open Face FaceHessianCommon
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

def e : Fin 1 ↪ Fin 2 := Fin.succEmb 1
def A : U →L[ℝ] V := Held.includeCoordinates e
def chart (p : V) (z : U) : V := p+A z
def L (p : V) (k : ℕ) (z : U) : ℝ := CMPGeometric.logDensity k (chart p z)
def M (p : V) : Matrix (Fin 1) (Fin 1) ℝ := Held.information A (CMPGeometric.information p)
def G (p : V) (k : ℕ) : U := A.adjoint (CMPGeometric.score p k)
def fitDomain : Set U := coordinateDomain 0
def nullDomain : Set U := coordinateNull 0

theorem A_isometry : Isometry A := Held.includeCoordinates_isometry e

theorem chart_zero (p : V) : chart p 0=p := by simp [chart]

theorem chart_rate (p : V) (z : U) : chart p z 0=p 0 := by
  unfold chart A
  rw [PiLp.add_apply,Held.includeCoordinates_held e z (by
    rintro ⟨i,hi⟩
    fin_cases i
    simp [e,Fin.succEmb] at hi),add_zero]

theorem chart_shape (p : V) (z : U) : chart p z 1=p 1+z 0 := by
  unfold chart
  rw [PiLp.add_apply]
  exact congrArg (p 1 + ·) (Held.includeCoordinates_free e z 0)

theorem chart_mem {p : V} (hp : p 0<0) (hz : p 1=0) {z : U} (h : z∈fitDomain) :
    chart p z∈CMPGeometric.domain := by
  change 0< chart p z 1 ∨ chart p z 1=0 ∧ chart p z 0<0
  rw [chart_shape,chart_rate,hz,zero_add]
  change 0≤z 0 at h
  rcases h.lt_or_eq with h|h
  · exact Or.inl h
  · exact Or.inr ⟨h.symm,hp⟩

theorem M_eq_submatrix (p : V) : M p=(CMPGeometric.information p).submatrix e e :=
  Held.includeCoordinates_information e _

theorem scoreMoments {p : V} (hp : p 0<0) (hz : p 1=0) :
    ScoreMoments (CMPGeometric.law p) (G p) (M p) :=
  Held.scoreMoments_restrict (CMPGeometric.scoreMoments hp hz) A A_isometry.injective

theorem fit_convex : Convex ℝ fitDomain := coordinateDomain_convex 0
theorem null_convex : Convex ℝ nullDomain := coordinateNull_convex 0

theorem fit_truth : (0:U)∈fitDomain := by change 0≤(0:U) 0; simp
theorem null_truth : (0:U)∈nullDomain := by change (0:U) 0=0; simp
theorem null_subset : nullDomain⊆fitDomain := by
  intro q h
  change q 0=0 at h
  change 0≤q 0
  rw [h]

theorem logDensity_concave {p : V} (hp : p 0<0) (hz : p 1=0) (k : ℕ) :
    ConcaveOn ℝ fitDomain (L p k) := by
  refine ⟨fit_convex,?_⟩
  intro x hx y hy a b ha hb hab
  have h := (CMPGeometric.logDensity_concave k).2 (chart_mem hp hz hx) (chart_mem hp hz hy) ha hb hab
  have he : chart p (a • x+b • y)=a • chart p x+b • chart p y := by
    unfold chart
    simp only [map_add,map_smul,smul_add]
    calc
      p+(a • A x+b • A y) = (a+b) • p+(a • A x+b • A y) := by rw [hab,one_smul]
      _ = _ := by rw [add_smul]; abel
  simpa only [L,he] using h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem sample_measurable {p : V} (s : IIDSample P (CMPGeometric.law p)) {f : Ω→U}
    (hf : AEMeasurable f P) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood s (L p) n ω (f ω)) P := by
  have hc : Continuous (chart p) := by unfold chart; fun_prop
  exact CMPGeometric.sample_measurable s (hc.measurable.comp_aemeasurable hf) n

theorem uniform_expansion {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (CMPGeometric.law p)) {D : Set U} (hD : D⊆fitDomain) :
    UniformExpansion P (localDomain D 0) (contrast s (L p) 0)
      (op (M p)) (normalizedScore s (G p)) := by
  have H := CMPGeometric.uniform_expansion hp hz s (D:=CMPGeometric.domain) Subset.rfl
  intro R ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (H R ε hε)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω
  rintro ⟨h,hh,hR,he⟩
  have hchart : chart p (localMap 0 n h)=localMap p n (A h) := by
    simp [chart,localMap_apply,map_smul]
  have hpD : A h∈localDomain CMPGeometric.domain p n := by
    change localMap p n (A h)∈CMPGeometric.domain
    rw [← hchart]
    exact chart_mem hp hz (hD hh)
  have hnorm : ‖A h‖=‖h‖ := by
    simpa [dist_eq_norm] using A_isometry.dist_eq h 0
  refine ⟨A h,hpD,by rwa [hnorm],?_⟩
  have hcontrast : contrast s (L p) 0 n ω h =
      contrast s CMPGeometric.logDensity p n ω (A h) := by
    simp only [contrast,sampleLogLikelihood,L,chart_zero,hchart]
  have hscore : normalizedScore s (G p) n ω =
      A.adjoint (normalizedScore s (CMPGeometric.score p) n ω) := by
    simp [normalizedScore,G,map_sum,map_smul]
  have hcriterion : criterion (op (M p)) (normalizedScore s (G p) n ω) h =
      criterion (op (CMPGeometric.information p)) (normalizedScore s (CMPGeometric.score p) n ω) (A h) := by
    rw [criterion,criterion,M,Held.information_quadratic,hscore,ContinuousLinearMap.adjoint_inner_left]
  rwa [hcontrast,hcriterion] at he

theorem mle_limit_restricted {p : V} (hp : p 0<0) (hz : p 1=0)
    {D : Set U} (hD : D⊆fitDomain) (hd : Convex ℝ D) (ht : (0:U)∈D)
    (s : IIDSample P (CMPGeometric.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) D m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent D 0) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹) := by
  have h := Face.concave_mle_limit hd ht (matrixInformation (scoreMoments hp hz).posDef)
    (score_clt (g:=fun k (_:U) ↦ G p k) (p:=0) (scoreMoments hp hz) s)
    (uniform_expansion hp hz s hD) (fun k ↦ (logDensity_concave hp hz k).subset hD hd) m hm
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s aemeasurable_const n))
  exact ⟨h.1,h.2.1⟩

theorem mle_limit_face {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (CMPGeometric.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m) :
    let I := matrixInformation (scoreMoments hp hz).posDef
    let b := argmax (C:=tangent fitDomain 0) isClosed_closure (zero_mem_tangent _ _ fit_truth) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (op (M p) : U → U)) (fun _ ↦ P) (multivariateGaussian 0 (M p)⁻¹) :=
  mle_limit_restricted hp hz Subset.rfl fit_convex fit_truth s m hm

theorem profile_lr {p : V} (hp : p 0<0) (hz : p 1=0)
    (s : IIDSample P (CMPGeometric.law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (L p) fitDomain m)
    (hf : MaximizesInProbability s (L p) nullDomain f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (L p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (L p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let J := M p
  let S := scoreMoments hp hz
  let I := matrixInformation S.posDef
  let v := EuclideanSpace.basisFun (Fin 1) ℝ 0
  have hv : v ≠ 0 := by
    intro h
    have hh := congrArg (fun q : U ↦ q 0) h
    simp [v,EuclideanSpace.basisFun_apply] at hh
  have hD := (mle_limit_face hp hz s m hm).2
  have hF := (mle_limit_restricted hp hz null_subset null_convex null_truth s f hf).2
  have hl := Face.likelihood_ratio_limit fit_convex null_convex fit_truth null_truth I
    (score_clt (g:=fun k (_:U) ↦ G p k) (p:=0) S s) (uniform_expansion hp hz s Subset.rfl)
    (uniform_expansion hp hz s null_subset) m f hm hf
    (boundedInProbability_of_limit hD) (boundedInProbability_of_limit hF)
    (fun n ↦ (sample_measurable s (m.measurable_estimate n).aemeasurable n).sub
      (sample_measurable s (f.measurable_estimate n).aemeasurable n))
  let w := op J⁻¹ v
  have hmid (x : U) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp S.posDef.isUnit),map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op J⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr S.posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr S.posDef).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ fit_convex fit_truth) (tangent_convex _ _ null_convex null_truth)
    (zero_mem_tangent _ _ fit_truth) (zero_mem_tangent _ _ null_truth)
    I (coordinateDomain_tangent 0 rfl) (coordinateNull_tangent 0 rfl)
    (fun z : U ↦ (rfl : op J z=op J z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:U) J⁻¹).map
      (fun z ↦ 2 * (criterion (op J) (op J z)
        (argmax (C:=tangent nullDomain 0) isClosed_closure (zero_mem_tangent _ _ null_truth) I (op J z)) -
        criterion (op J) (op J z)
        (argmax (C:=tangent fitDomain 0) isClosed_closure (zero_mem_tangent _ _ fit_truth) I (op J z)))) = chiBarLaw := by
    unfold chiBarLaw
    convert hLaw.map_eq using 1
    simp only [J]
    congr 1
  simp only [J] at he
  simpa only [Measure.map_id,he] using hl.tendsto

end
end Asymptotics.CMPGeometricHeld
end
