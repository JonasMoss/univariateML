module

public import Asymptotics.Families.CMBHeldPairs2
public import Asymptotics.Lattice.UniformCells
public import Asymptotics.Lattice.JointPair3
import all Asymptotics.Families.CMBAtoms
import all UnivariateML.Family.Discrete3CMB
import all Asymptotics.Lattice.Leakage

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped unitInterval NNReal
open UnivariateML.Discrete3CMB

namespace Asymptotics.CMBAtoms

private theorem log_mass_ratio {M : ℕ} (a b : Fin (M+1)) (η ν : ℝ) :
    log ((lawNat M η ν).real {b.val})-log ((lawNat M η ν).real {a.val}) =
      η*((b.val:ℝ)-a.val)+ν*(height M b-height M a) := by
  rw [lawNat_mass,lawNat_mass]
  unfold cellMass
  have hz : 0<∑ j : Fin (M+1),weight M η ν j :=
    Finset.sum_pos (fun j _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩
  rw [log_div (by unfold weight; positivity) hz.ne',log_div (by unfold weight; positivity) hz.ne']
  unfold weight
  rw [log_exp,log_exp]
  ring

private theorem adjacent_log_ratio {M c : ℕ} (hc : c<M) (η ν : ℝ) :
    log ((lawNat M η ν).real {c+1})-log ((lawNat M η ν).real {c}) =
      η+ν*log (((M-c:ℕ):ℝ)/((c:ℝ)+1)) := by
  let a : Fin (M+1) := ⟨c,by omega⟩
  let b : Fin (M+1) := ⟨c+1,by omega⟩
  have h := log_mass_ratio a b η ν
  dsimp [a,b] at h
  rw [h]
  have h1 : (M.choose (c+1):ℝ)/(M.choose c:ℝ)=((M-c:ℕ):ℝ)/((c:ℝ)+1) := by
    have hh := congrArg (fun n : ℕ ↦ (n:ℝ)) (Nat.choose_succ_right_eq M c)
    push_cast at hh
    apply (div_eq_div_iff (by exact_mod_cast (Nat.choose_pos hc.le).ne') (by positivity)).2
    linarith
  unfold height
  rw [← log_div (by exact_mod_cast (Nat.choose_pos (show c+1≤M by omega)).ne')
    (by exact_mod_cast (Nat.choose_pos hc.le).ne'),h1]
  push_cast
  ring

/-- At held log odds a noncentral adjacent face cannot be approached
by a different size: matching the two masses bounds dispersion above,
and the preceding cell must then carry a positive mass. -/
theorem heldCenter_wrong_size_gap (c : ℕ) (hc : 0<c) (η : ℝ) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ δ>0, ∀ M : ℕ, M≠2*c+1 → ∀ ν : ℝ,
      δ≤|(lawNat M η ν).real {c}-(1-(p:ℝ))| ∨
      δ≤|(lawNat M η ν).real {c+1}-(p:ℝ)| := by
  let a := min (p:ℝ) (1-(p:ℝ))/2
  have ha : 0<a := div_pos (lt_min hp.1 (sub_pos.mpr hp.2)) (by norm_num)
  have ha1 : a<1 := by dsimp [a]; linarith [min_le_left (p:ℝ) (1-(p:ℝ)),hp.2]
  let γ := min (log (((c:ℝ)+2)/(c+1))) (-log ((c:ℝ)/(c+1)))
  have hcR : 0<(c:ℝ) := by exact_mod_cast hc
  have hγ : 0<γ := by
    apply lt_min
    · apply log_pos
      exact (one_lt_div (by positivity)).2 (by linarith)
    · apply neg_pos.mpr
      apply log_neg (by positivity)
      exact (div_lt_one (by positivity)).2 (by linarith)
  let D := (|η|-log a)/γ
  have hD : 0≤D := div_nonneg (by linarith [abs_nonneg η,log_neg ha ha1]) hγ.le
  let C := min 1 ((1/4:ℝ)^D)
  have hC : 0<C := lt_min one_pos (rpow_pos_of_pos (by norm_num) _)
  let δ := min a (C*a^2/4)
  have hδ : 0<δ := lt_min ha (by positivity)
  refine ⟨δ,hδ,?_⟩
  intro M hM ν
  by_contra! h
  let Q := lawNat M η ν
  have hδa : δ≤a := min_le_left _ _
  have hδC : δ≤C*a^2/4 := min_le_right _ _
  have hmin1 : a≤(p:ℝ)/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
  have hmin2 : a≤(1-(p:ℝ))/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  have hq0 : a<Q.real {c} := by
    have hh := (abs_lt.mp h.1).1
    change -δ<Q.real {c}-(1-(p:ℝ)) at hh
    linarith
  have hq1 : a<Q.real {c+1} := by
    have hh := (abs_lt.mp h.2).1
    change -δ<Q.real {c+1}-(p:ℝ) at hh
    linarith
  have hcM : c<M := by
    by_contra! hh
    have he := lawNat_mass_zero (show M<c+1 by omega) η ν
    change Q.real {c+1}=0 at he
    linarith
  let r := ((M-c:ℕ):ℝ)/((c:ℝ)+1)
  have hr : 0<r := div_pos (by exact_mod_cast (show 0<M-c by omega)) (by positivity)
  have hlog : γ≤|log r| := by
    by_cases hh : M<2*c+1
    · have hr' : r≤(c:ℝ)/(c+1) := by
        apply div_le_div_of_nonneg_right _ (by positivity)
        exact_mod_cast (show M-c≤c by omega)
      have hlt := log_le_log hr hr'
      have hneg := log_neg (by positivity : 0<(c:ℝ)/(c+1)) ((div_lt_one (by positivity)).2 (show (c:ℝ) < (c:ℝ)+1 by linarith))
      rw [abs_of_nonpos (hlt.trans hneg.le)]
      exact (min_le_right _ _).trans (neg_le_neg hlt)
    · have hr' : ((c:ℝ)+2)/(c+1)≤r := by
        apply div_le_div_of_nonneg_right _ (by positivity)
        exact_mod_cast (show c+2≤M-c by omega)
      have hlt := log_le_log (by positivity : 0<((c:ℝ)+2)/(c+1)) hr'
      have hpos := log_pos ((one_lt_div (by positivity : 0<(c:ℝ)+1)).2 (show (c:ℝ)+1 < (c:ℝ)+2 by linarith))
      rw [abs_of_nonneg (hpos.le.trans hlt)]
      exact (min_le_left _ _).trans hlt
  have hrel := adjacent_log_ratio hcM η ν
  change log (Q.real {c+1})-log (Q.real {c})=η+ν*log r at hrel
  have hlogs (k : ℕ) (hk : a<Q.real {k}) :
      log a≤log (Q.real {k}) ∧ log (Q.real {k})≤0 :=
    ⟨log_le_log ha hk.le,log_nonpos (ha.le.trans hk.le) measureReal_le_one⟩
  have hνabs : |ν| * |log r|≤|η|-log a := by
    rw [← abs_mul,abs_le]
    obtain ⟨h0,h0'⟩ := hlogs c hq0
    obtain ⟨h1,h1'⟩ := hlogs (c+1) hq1
    constructor <;> linarith [le_abs_self η,neg_le_abs η]
  have hν : ν≤D := by
    have hh := mul_le_mul_of_nonneg_left hlog (abs_nonneg ν)
    have hh' : |ν|≤D := (le_div_iff₀ hγ).2 (hh.trans hνabs)
    exact (le_abs_self ν).trans hh'
  have hscale : C≤min 1 ((1/4:ℝ)^ν) := by
    apply min_le_min le_rfl
    exact rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num) hν
  have htail := heldNu_tail_bound hc hcM η ν
  change min 1 ((1/4:ℝ)^ν)*(Q.real {c})^2≤Q.real {c-1}*Q.real {c+1} at htail
  have hprev : C*a^2≤Q.real {c-1} := by
    calc
      _ ≤ C*(Q.real {c})^2 := mul_le_mul_of_nonneg_left (by nlinarith [mul_pos (sub_pos.mpr hq0) (add_pos ha (ha.trans hq0))]) hC.le
      _ ≤ _ := mul_le_mul_of_nonneg_right hscale (sq_nonneg _)
      _ ≤ _ := htail
      _ ≤ _ := mul_le_of_le_one_right measureReal_nonneg measureReal_le_one
  have hs : Q.real {c}+Q.real {c+1}+Q.real {c-1}≤1 := by
    have h := measureReal_le_one (μ:=Q) (s:=({c}:Set ℕ)∪{c+1}∪{c-1})
    rw [measureReal_union (by simp [show c-1≠c by omega,show c-1≠c+1 by omega]) (measurableSet_singleton _),
      measureReal_union (by simp) (measurableSet_singleton _)] at h
    exact h
  have hh0 := (abs_lt.mp h.1).1
  have hh1 := (abs_lt.mp h.2).1
  change -δ<Q.real {c}-(1-(p:ℝ)) at hh0
  change -δ<Q.real {c+1}-(p:ℝ) at hh1
  linarith

private theorem choose_ge_size {M k : ℕ} (hk : 0<k) (hM : k<M) : M≤M.choose k := by
  induction M with
  | zero => omega
  | succ M ih =>
    by_cases h : k=M
    · subst k
      rw [← Nat.choose_symm (show M≤M+1 by omega),show M+1-M=1 by omega,Nat.choose_one_right]
    · have hlt : k<M := by omega
      obtain ⟨j,rfl⟩ := Nat.exists_eq_succ_of_ne_zero hk.ne'
      rw [Nat.choose_succ_succ]
      have h1 := ih (by omega)
      have h2 := Nat.choose_pos (show j≤M by omega)
      omega

/-- At held log odds, the two endpoints of a size >=2 face cannot be
matched by any different size. An intermediate mass is uniformly
positive even when the dispersion has either sign. -/
theorem heldEndpoint_wrong_size_gap {N : ℕ} (hN : 2≤N) (η : ℝ) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ δ>0, ∀ M : ℕ, M≠N → ∀ ν : ℝ,
      δ≤|(lawNat M η ν).real {0}-(1-(p:ℝ))| ∨
      δ≤|(lawNat M η ν).real {N}-(p:ℝ)| := by
  let a := min (p:ℝ) (1-(p:ℝ))/2
  have ha : 0<a := div_pos (lt_min hp.1 (sub_pos.mpr hp.2)) (by norm_num)
  let C := min (exp η) (exp (η-η*(N:ℝ)))
  have hC : 0<C := lt_min (exp_pos _) (exp_pos _)
  let δ := min a (C*a/4)
  have hδ : 0<δ := lt_min ha (by positivity)
  refine ⟨δ,hδ,?_⟩
  intro M hM ν
  by_contra! h
  let Q := lawNat M η ν
  have hδa : δ≤a := min_le_left _ _
  have hδC : δ≤C*a/4 := min_le_right _ _
  have hmin1 : a≤(p:ℝ)/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
  have hmin2 : a≤(1-(p:ℝ))/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  have hh0 := (abs_lt.mp h.1).1
  have hh1 := (abs_lt.mp h.2).1
  change -δ<Q.real {0}-(1-(p:ℝ)) at hh0
  change -δ<Q.real {N}-(p:ℝ) at hh1
  have hq0 : a<Q.real {0} := by linarith
  have hqN : a<Q.real {N} := by linarith
  have hNM : N<M := by
    by_contra! hh
    have he := lawNat_mass_zero (show M<N by omega) η ν
    change Q.real {N}=0 at he
    linarith
  let a0 : Fin (M+1) := ⟨0,by omega⟩
  let a1 : Fin (M+1) := ⟨1,by omega⟩
  let aN : Fin (M+1) := ⟨N,by omega⟩
  have hrel1 := log_mass_ratio a0 a1 η ν
  have hrelN := log_mass_ratio a0 aN η ν
  simp [a0,a1,aN,height] at hrel1 hrelN
  have h1 : log (Q.real {1})-log (Q.real {0})=η+ν*log (M:ℝ) := by
    change log ((lawNat M η ν).real {1})-log ((lawNat M η ν).real {0})=_
    simpa using hrel1
  have hN' : log (Q.real {N})-log (Q.real {0})=η*(N:ℝ)+ν*log (M.choose N:ℝ) := by
    exact hrelN
  have hq1 : 0<Q.real {1} := by
    change 0<(lawNat M η ν).real {a1.val}
    rw [lawNat_mass]
    exact cellMass_pos _ _ _ _
  have hMpos : 0<(M:ℝ) := by exact_mod_cast (show 0<M by omega)
  have hchoose : log (M:ℝ)≤log (M.choose N:ℝ) :=
    log_le_log hMpos (by exact_mod_cast choose_ge_size (by omega : 0<N) hNM)
  have hspill : C*a≤Q.real {1} := by
    by_cases hν : 0≤ν
    · have hlog : η+log (Q.real {0})≤log (Q.real {1}) := by
        have hh := mul_nonneg hν (log_nonneg (show 1≤(M:ℝ) by exact_mod_cast (show 1≤M by omega)))
        linarith
      have he := exp_le_exp.mpr hlog
      rw [exp_add,exp_log (ha.trans hq0),exp_log hq1] at he
      exact (mul_le_mul (min_le_left _ _) hq0.le ha.le (exp_pos η).le).trans he
    · have hlog : η-η*(N:ℝ)+log (Q.real {N})≤log (Q.real {1}) := by
        have hh := mul_le_mul_of_nonpos_left hchoose (le_of_not_ge hν)
        linarith
      have he := exp_le_exp.mpr hlog
      rw [exp_add,exp_log (ha.trans hqN),exp_log hq1] at he
      exact (mul_le_mul (min_le_right _ _) hqN.le ha.le (exp_pos _).le).trans he
  have hs : Q.real {0}+Q.real {N}+Q.real {1}≤1 := by
    have h := measureReal_le_one (μ:=Q) (s:=({0}:Set ℕ)∪{N}∪{1})
    rw [measureReal_union (by simp [show 1≠N by omega]) (measurableSet_singleton _),
      measureReal_union (by simp [show 0≠N by omega]) (measurableSet_singleton _)] at h
    exact h
  linarith

private theorem singleton_cont (k : ℕ) :
    Continuous (fun q : ProbabilityMeasure ℕ ↦ (q:Measure ℕ).real {k}) := by
  apply continuous_iff_continuousAt.mpr
  intro q
  exact NNReal.continuous_coe.continuousAt.tendsto.comp
    (ProbabilityMeasure.tendsto_measure_of_isClopen_of_tendsto (μ:=q) tendsto_id
      (⟨isClosed_singleton,isOpen_discrete _⟩ : IsClopen ({k}:Set ℕ)))

/-- Uniform separation of the wrong-size law closure, plus the exact
fixed-size closure maximizer, gives the eventual global closure fit. -/
theorem heldPair_sizeFree_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (N a b : ℕ) (hab : a≠b) (η : ℝ) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (Lattice.pairLaw a b p : Measure ℕ))
    (hgap : ∃ δ>0, ∀ M : ℕ, M≠N → ∀ ν : ℝ,
      δ≤|(lawNat M η ν).real {a}-(1-(p:ℝ))| ∨
      δ≤|(lawNat M η ν).real {b}-(p:ℝ)|)
    (hfixed : let C : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ (⟨lawNat N η ν,inferInstance⟩:ProbabilityMeasure ℕ)
      Lattice.pairLaw a b p∈closure C ∧
      (∀ {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) (hx : ∀ i, x i=a∨x i=b),
        ∀ q∈closure C, IsMaxOn (Lattice.massLikelihood x) (closure C) q ↔ q=Lattice.pairLaw a b p)) :
    let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C,
      IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q ↔
        q=Lattice.pairLaw a b p := by
  classical
  intro C
  let A : Set (ProbabilityMeasure ℕ) := range fun ν : ℝ ↦ (⟨lawNat N η ν,inferInstance⟩:ProbabilityMeasure ℕ)
  let B := {q : ProbabilityMeasure ℕ | ∃ M≠N, ∃ ν, q=⟨lawNat M η ν,inferInstance⟩}
  let μ := Lattice.pairLaw a b p
  let F : Finset ℕ := {a,b}
  have hF : (μ : Measure ℕ).real F=1 := by
    rw [← sum_measureReal_singleton]
    change ∑ k∈F, (Lattice.pairLaw a b p : Measure ℕ).real {k}=1
    rw [show F={a,b} from rfl,Finset.sum_insert (by simp [hab]),Finset.sum_singleton,
      Lattice.pairLaw_mass_a a b hab,Lattice.pairLaw_mass_b a b hab]
    ring
  have hpos : ∀ k∈F,0<(μ:Measure ℕ).real {k} := by
    intro k hk
    rcases (show k=a∨k=b from by simpa [F] using hk) with he|he
    · rw [he,show μ=Lattice.pairLaw a b p from rfl,Lattice.pairLaw_mass_a a b hab]
      exact sub_pos.mpr hp.2
    · rw [he,show μ=Lattice.pairLaw a b p from rfl,Lattice.pairLaw_mass_b a b hab]
      exact hp.1
  obtain ⟨δ,hδ,hgap⟩ := hgap
  have hclosed : IsClosed {q : ProbabilityMeasure ℕ |
      δ≤|(q:Measure ℕ).real {a}-(1-(p:ℝ))| ∨
      δ≤|(q:Measure ℕ).real {b}-(p:ℝ)|} := by
    change IsClosed ({q : ProbabilityMeasure ℕ | δ≤|(q:Measure ℕ).real {a}-(1-(p:ℝ))|} ∪
      {q : ProbabilityMeasure ℕ | δ≤|(q:Measure ℕ).real {b}-(p:ℝ)|})
    apply IsClosed.union
    · exact isClosed_le continuous_const ((singleton_cont a).sub continuous_const).abs
    · exact isClosed_le continuous_const ((singleton_cont b).sub continuous_const).abs
  have hgb : ∀ q∈closure B, ∃ k∈F, δ≤|(q:Measure ℕ).real {k}-(μ:Measure ℕ).real {k}| := by
    intro q hq
    have h : q∈{q : ProbabilityMeasure ℕ |
        δ≤|(q:Measure ℕ).real {a}-(1-(p:ℝ))| ∨ δ≤|(q:Measure ℕ).real {b}-(p:ℝ)|} :=
      closure_minimal (by rintro q ⟨M,hM,ν,rfl⟩; exact hgap M hM ν) hclosed hq
    rcases h with h|h
    · exact ⟨a,by simp [F],by rwa [show (μ:Measure ℕ).real {a}=1-(p:ℝ) from Lattice.pairLaw_mass_a a b hab p]⟩
    · exact ⟨b,by simp [F],by rwa [show (μ:Measure ℕ).real {b}=(p:ℝ) from Lattice.pairLaw_mass_b a b hab p]⟩
  have hrec := Lattice.uniform_finite_support_recovery μ s F hpos hF (closure B) δ hδ hgb
  have hstay : ∀ᵐ ω ∂P, ∀ i, s.obs i ω∈F := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff Measurable.of_discrete).2
    rw [ae_iff]
    change (μ:Measure ℕ) (↑F : Set ℕ)ᶜ=0
    have hh := probReal_compl_eq_one_sub (μ:=(μ:Measure ℕ)) F.measurableSet
    rw [hF,sub_self] at hh
    exact (measureReal_eq_zero_iff (measure_ne_top _ _)).mp hh
  have hC : C=A∪B := by
    ext q
    constructor
    · rintro ⟨M,ν,rfl⟩
      by_cases h : M=N
      · subst M
        exact Or.inl ⟨ν,rfl⟩
      · exact Or.inr ⟨M,h,ν,rfl⟩
    · rintro (h|h)
      · obtain ⟨ν,rfl⟩ := h
        exact ⟨N,ν,rfl⟩
      · obtain ⟨M,_,ν,rfl⟩ := h
        exact ⟨M,ν,rfl⟩
  have hC' : closure C=closure A∪closure B := by rw [hC,closure_union]
  have hμA : μ∈closure A := hfixed.1
  filter_upwards [hrec,hstay] with ω hw hω
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn0
  let x : Fin n→ℕ := fun i ↦ s.obs i ω
  have hx (i : Fin n) : x i=a∨x i=b := by simpa [x,F] using hω i.val
  have hfit := hfixed.2 hn0 x hx
  have hm : μ∈closure C := by rw [hC']; exact Or.inl hμA
  intro q hq
  constructor
  · intro hmax
    rw [hC'] at hq
    rcases hq with hqa|hqb
    · apply (hfit q hqa).1
      intro z hz
      apply hmax
      rw [hC']
      exact Or.inl hz
    · exact False.elim ((hn q hqb).not_ge (hmax hm))
  · rintro rfl z hz
    rw [hC'] at hz
    rcases hz with hza|hzb
    · exact ((hfit μ hμA).2 rfl) hza
    · exact (hn z hzb).le

theorem heldCenter_sizeFree_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (c : ℕ) (hc : 0<c) (η : ℝ) :
    let p : I := ⟨exp (η*(c+1:ℕ))/(exp (η*c)+exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [exp_pos (η*c)])⟩⟩
    ∀ s : IIDSample P (Lattice.pairLaw c (c+1) p : Measure ℕ),
      let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C,
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q ↔
          q=Lattice.pairLaw c (c+1) p := by
  intro p s
  have hp : (p:ℝ)∈Ioo 0 1 :=
    ⟨by dsimp [p]; positivity,(div_lt_one (by positivity)).2 (by linarith [exp_pos (η*c)])⟩
  exact heldPair_sizeFree_fit (2*c+1) c (c+1) (by omega) η p hp s
    (heldCenter_wrong_size_gap c hc η p hp) (heldCenter_closure_fit rfl hc η)

theorem heldEndpoint_sizeFree_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {N : ℕ} (hN : 2≤N) (η : ℝ) :
    let p : I := ⟨exp (η*N)/(1+exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    ∀ s : IIDSample P (Lattice.pairLaw 0 N p : Measure ℕ),
      let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈closure C,
        IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) q ↔
          q=Lattice.pairLaw 0 N p := by
  intro p s
  have hp : (p:ℝ)∈Ioo 0 1 :=
    ⟨by dsimp [p]; positivity,(div_lt_one (by positivity)).2 (by linarith)⟩
  exact heldPair_sizeFree_fit N 0 N (by omega) η p hp s
    (heldEndpoint_wrong_size_gap hN η p hp) (heldEndpoint_closure_fit hN η)

/-- At held log odds the central mixture weight is fixed. There is still
an ordinary Gaussian count fluctuation, independent of rare escape
counts, but no free mixture coefficient. -/
theorem heldCenter_sizeFree_experiment (c : ℕ) (hc : 0<c) (η : ℝ) (h : ℝ≥0) (hh : 0<h) :
    let p : I := ⟨exp (η*(c+1:ℕ))/(exp (η*c)+exp (η*(c+1:ℕ))),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith [exp_pos (η*c)])⟩⟩
    let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ↦ Lattice.jointPairCount c (c+1) p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))) := by
  intro p C
  apply Lattice.joint_pair_chart_experiment C c (c+1) (by omega) p h hh
  obtain ⟨ε,hε,hchart⟩ := heldCenter_chart (N:=2*c+1) rfl hc η
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨ν,ha,hb⟩ := hchart l hl
  exact ⟨_,⟨2*c+1,ν,rfl⟩,ha,hb⟩

theorem heldEndpoint_sizeFree_experiment {N : ℕ} (hN : 2≤N) (η : ℝ) (h : ℝ≥0) (hh : 0<h) :
    let p : I := ⟨exp (η*N)/(1+exp (η*N)),
      ⟨by positivity,(div_le_one (by positivity)).2 (by linarith)⟩⟩
    let C := {q : ProbabilityMeasure ℕ | ∃ M ν, q=⟨lawNat M η ν,inferInstance⟩}
    ∃ μ : ℕ→ProbabilityMeasure ℕ, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ↦ Lattice.jointPairCount 0 N p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))) := by
  intro p C
  apply Lattice.joint_pair_chart_experiment C 0 N (by omega) p h hh
  obtain ⟨ε,hε,hchart⟩ := heldEndpoint_chart hN η
  refine ⟨ε,hε,?_⟩
  intro l hl
  obtain ⟨ν,ha,hb⟩ := hchart l hl
  exact ⟨_,⟨N,ν,rfl⟩,ha,hb⟩

end Asymptotics.CMBAtoms
end
