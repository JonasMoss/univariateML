module
public import Asymptotics.Families.Twopiece2NormalConfine
public import Asymptotics.Families.Twopiece3NormalStandardLip
public import Asymptotics.Chaining.NonsmoothFaceLimit
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ContDiff ENNReal NNReal
namespace Asymptotics.Twopiece3NormalDirect
open SkewStudentNormalCDF Twopiece2NormalSeam Twopiece3StudentMills
open Singular.SkewNormal (directDomain directLogDensity)
abbrev V := EuclideanSpace ℝ (Fin 4)
abbrev N := SkewNormalInterior.V

noncomputable def truth (p : N) : V := WithLp.toLp 2 ![p 0,p 1,p 2,0]
def domain : Set V := {q | 0<q 1 ∧ q 3∈Icc (0:ℝ) 1}

noncomputable def chart (q : V) := shapeChart (q 0) (log (q 1)) (q 2) (q 3)

noncomputable def z (x : ℝ) (q : V) := (x-q 0)/q 1
noncomputable def arg (x : ℝ) (q : V) := (q 3,(q 2,z x q))

def valid : Set (ℝ×V) := {r | 0<r.2 1 ∧ arg r.1 r.2∈Twopiece2NormalSeam.domain}

theorem valid_open : IsOpen valid := by
  let K : Set (ℝ×V) := {r | 0<r.2 1}
  have hK : IsOpen K := isOpen_lt continuous_const
    ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).comp continuous_snd)
  have hC : ContinuousOn (fun r : ℝ×V ↦ arg r.1 r.2) K := by
    unfold arg z
    have h0 : ContinuousOn (fun r : ℝ×V ↦ r.2 0) K := by fun_prop
    have h1 : ContinuousOn (fun r : ℝ×V ↦ r.2 1) K := by fun_prop
    have h2 : ContinuousOn (fun r : ℝ×V ↦ r.2 2) K := by fun_prop
    have h3 : ContinuousOn (fun r : ℝ×V ↦ r.2 3) K := by fun_prop
    exact h3.prodMk (h2.prodMk ((continuous_fst.continuousOn.sub h0).div h1
      (fun r hr ↦ (show 0<r.2 1 from hr).ne')))
  exact hC.isOpen_inter_preimage hK Twopiece2NormalSeam.domain_open

theorem valid_of_domain {q : V} (hq : q∈domain) (x : ℝ) : (x,q)∈valid := by
  have ht : 0≤q 3 := hq.2.1
  let t := q 3
  let u := z x q
  let a := q 2
  have hB : (t,(a,u))∈baseDomain := ⟨by linarith,by linarith [mul_nonneg ht (sq_nonneg u)]⟩
  have hs : t/(1+t)∈Icc (0:ℝ) 1 := ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩
  have hK : Twopiece2NormalSeam.arg (t,(a,u))∈kernelDomain := by
    change -1<t/(1+t)∧ -1< t/(1+t)*(movingArg a u t)^2
    constructor <;> linarith [hs.1,mul_nonneg hs.1 (sq_nonneg (movingArg a u t))]
  have hC : 0<movingCDFExt a u t := (mills_linear hs _).1
  exact ⟨hq.1,⟨⟨hB,hK⟩,hC⟩⟩

/-- A globally measurable criterion with a C1 extension locally at
every normal-face observation. Outside the open extension domain
the arbitrary sentinel is never used by a feasible fit. -/
noncomputable def ell (x : ℝ) (q : V) : ℝ := by
  classical
  exact if (x,q)∈valid then -log (q 1)+extension (arg x q) else 0

theorem ell_continuousOn : ContinuousOn (fun r : ℝ×V ↦ -log (r.2 1)+extension (arg r.1 r.2)) valid := by
  have h1 : ContinuousOn (fun r : ℝ×V ↦ r.2 1) valid := by fun_prop
  have hz : ContinuousOn (fun r : ℝ×V ↦ z r.1 r.2) valid := by
    unfold z
    exact (continuous_fst.continuousOn.sub (by fun_prop)).div h1 (fun r hr ↦ hr.1.ne')
  have harg : ContinuousOn (fun r : ℝ×V ↦ arg r.1 r.2) valid := by
    unfold arg
    exact (show ContinuousOn (fun r : ℝ×V ↦ r.2 3) valid by fun_prop).prodMk
      ((show ContinuousOn (fun r : ℝ×V ↦ r.2 2) valid by fun_prop).prodMk hz)
  exact (h1.log (fun r hr ↦ hr.1.ne')).neg.add
    (extension_smooth.continuousOn.comp harg (fun r hr ↦ hr.2))

theorem ell_joint_measurable : Measurable (fun r : ℝ×V ↦ ell r.1 r.2) := by
  classical
  apply measurable_of_restrict_of_restrict_compl valid_open.measurableSet
  · have h := ell_continuousOn.domRestrict.measurable
    convert h using 1
    ext r
    simp [ell,r.property]
  · convert (measurable_const (a := (0:ℝ)) : Measurable (fun _ : (validᶜ : Set (ℝ×V)) ↦ (0:ℝ))) using 1
    ext r
    exact if_neg r.property

theorem ell_measurable (q : V) : Measurable (fun x ↦ ell x q) :=
  ell_joint_measurable.comp (measurable_id.prodMk (measurable_const (a:=q)))

theorem ell_eq {q : V} (hq : q∈domain) (x : ℝ) :
    ell x q=SkewStudentCDF.chartLog x (chart q) := by
  classical
  rw [ell,ite_eq_left (valid_of_domain hq x)]
  have he : (x-q 0)*exp (-log (q 1))=z x q := by rw [exp_neg,exp_log hq.1]; exact (div_eq_mul_inv _ _).symm
  rw [chart,Twopiece2NormalSeam.log_chart_eq _ _ _ _ _ hq.2 (by rw [he]; exact (valid_of_domain hq x).2),he]
  rfl

theorem truth_mem {p : N} (hp : p∈directDomain) : truth p∈domain := ⟨hp,by change (0:ℝ) ∈ Icc 0 1; simp⟩

theorem chart_truth (p : N) : chart (truth p)=Twopiece2NormalConfine.truth p := rfl

theorem ell_at_truth {p : N} (hp : p∈directDomain) (x : ℝ) :
    ell x (truth p)=directLogDensity x p := by
  rw [ell_eq (truth_mem hp),chart_truth,SkewStudentCDF.chartLog,Twopiece2NormalConfine.truth_density hp]
  rfl

theorem ell_C1 {p : N} (hp : p∈directDomain) (x : ℝ) :
    ContDiffAt ℝ 1 (ell x) (truth p) := by
  let q := truth p
  have hq : (x,q)∈valid := valid_of_domain (truth_mem hp) x
  have hvalid : ∀ᶠ r : V in 𝓝 q,(x,r)∈valid :=
    (show ContinuousAt (fun r : V ↦ (x,r)) q by fun_prop).tendsto.eventually
      (valid_open.mem_nhds hq)
  have h1 : ContDiffAt ℝ 1 (fun r : V ↦ r 1) q := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 1).contDiff.contDiffAt
  have h0 : ContDiffAt ℝ 1 (fun r : V ↦ r 0) q := (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 0).contDiff.contDiffAt
  have hz : ContDiffAt ℝ 1 (z x) q := (contDiffAt_const.sub h0).div h1 hq.1.ne'
  have ha : ContDiffAt ℝ 1 (arg x) q := by
    unfold arg
    exact (show ContDiffAt ℝ 1 (fun r : V ↦ r 3) q from (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3).contDiff.contDiffAt).prodMk
      ((show ContDiffAt ℝ 1 (fun r : V ↦ r 2) q from (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 2).contDiff.contDiffAt).prodMk hz)
  have he := (extension_smooth.contDiffAt (domain_open.mem_nhds hq.2)).comp q ha
  have h := (h1.log hq.1.ne').neg.add he
  apply h.congr_of_eventuallyEq
  filter_upwards [hvalid] with r hr
  simp [ell,hr]

#print axioms ell_joint_measurable
#print axioms ell_at_truth
#print axioms ell_C1

end Asymptotics.Twopiece3NormalDirect
