module

public import Asymptotics.Families.BhattLocal

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML.SkewLSGaussian
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Bhatt

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "R1" => InnerProductSpace.rankOne ℝ
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem norm_e0 : ‖e0‖=1 := by
  apply (sq_eq_sq₀ (norm_nonneg _) zero_le_one).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  norm_num [e0]

theorem norm_e2 : ‖e2‖=1 := by
  apply (sq_eq_sq₀ (norm_nonneg _) zero_le_one).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
  norm_num [e2]

theorem norm_dir_bound {p : V} (hp : p ∈ interior) (c x : ℝ) (hc : |c|≤1) :
    ‖dir c x p‖ ≤ (p 2)⁻¹*(2+|arg c x p|) := by
  have hb : ‖(!₂[c,-1,0] : V)‖≤2 := by
    apply (sq_le_sq₀ (norm_nonneg _) (by norm_num : 0≤(2:ℝ))).mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
    have H := pow_le_pow_left₀ (abs_nonneg c) hc 2
    rw [sq_abs] at H
    simp
    linarith
  rw [dir,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hp.2.le)]
  apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr hp.2.le)
  refine (norm_sub_le _ _).trans ?_
  rw [norm_smul,norm_e2,Real.norm_eq_abs,mul_one]
  linarith

theorem norm_dirDerivative_bound {p : V} (hp : p ∈ interior) (c x : ℝ) :
    ‖dirDerivative c x p‖ ≤ 2*(p 2)⁻¹*‖dir c x p‖ := by
  rw [dirDerivative,norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (inv_nonneg.mpr hp.2.le)]
  have h := norm_add_le (R1 (dir c x p) e2) (R1 e2 (dir c x p))
  simp only [InnerProductSpace.norm_rankOne,norm_e2,mul_one,one_mul] at h
  have H := mul_le_mul_of_nonneg_left h (inv_nonneg.mpr hp.2.le)
  nlinarith

theorem R_bound {p : V} (hp : p ∈ interior) (x d : ℝ)
    (hd : 0<d) (hdu : d≤arg 1 x p-arg (-1) x p) :
    R 1 x p ≤ Real.exp 2*(d⁻¹+1+|arg 1 x p|) ∧
    R (-1) x p ≤ Real.exp 2*(d⁻¹+1+|arg (-1) x p|) :=
  ⟨right_ratio_bound hd hdu,left_ratio_bound hd hdu⟩

set_option maxHeartbeats 300000 in
/-- Common polynomial bounds on any box bounded away from both
positive scales. A fourth-power envelope is more than sufficient
under the verified Gaussian tails. -/
theorem growth_box {m M : ℝ} (hm : 0<m) (hM : 0<M) :
    ∃ C>0, ∀ p : V, m≤p 0 → m≤p 2 → p 0≤M → p 2≤M → |p 1|≤M →
      ∀ x : ℝ, ‖score x p‖≤C*(1+|x|)^4 ∧ ‖H x p‖≤C*(1+|x|)^4 := by
  let A := (1+2*M)/m
  let B := Real.exp 2*((2*m/M)⁻¹+1+A)
  let D := (2+A)/m
  let E := 2*D/m
  let F := 2*B*D
  let C := (F+m⁻¹) + (2*B*(E+A*D^2)+F^2+m⁻¹^2)+1
  have hA : 0<A := by dsimp [A]; positivity
  have hB : 0<B := by dsimp [B]; positivity
  have hD : 0<D := by dsimp [D]; positivity
  have hE : 0<E := by dsimp [E]; positivity
  have hF : 0<F := by dsimp [F]; positivity
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,?_⟩
  intro p ha hs haM hsM hμ x
  have hp : p ∈ interior := ⟨hm.trans_le ha,hm.trans_le hs⟩
  let T := 1+|x|
  have hT : 1≤T := by dsimp [T]; linarith [abs_nonneg x]
  have hT0 : 0≤T := zero_le_one.trans hT
  have hT2 : T≤T^2 := by nlinarith [mul_nonneg hT0 (sub_nonneg.mpr hT)]
  have hT3 : T≤T^3 := by nlinarith [mul_nonneg (sq_nonneg T) (sub_nonneg.mpr hT)]
  have hT4 : T^2≤T^4 := by nlinarith [mul_nonneg (sq_nonneg T) (sub_nonneg.mpr (show 1≤T^2 by nlinarith))]
  have hinva := (inv_le_inv₀ hp.1 hm).mpr ha
  have hinvs := (inv_le_inv₀ hp.2 hm).mpr hs
  have harg (c : ℝ) (hc : |c|≤1) : |arg c x p|≤A*T := by
    rw [arg,abs_div,abs_of_pos hp.2]
    have h1 : |c*p 0|≤M := by
      rw [abs_mul,abs_of_pos hp.1]
      exact (mul_le_of_le_one_left hp.1.le hc).trans haM
    have h2 : |x-p 1+c*p 0|≤|x|+2*M := by
      have h := abs_add_le (x-p 1) (c*p 0)
      linarith [abs_sub x (p 1)]
    have ht : |x|+2*M≤(1+2*M)*T := by dsimp [T]; nlinarith [abs_nonneg x]
    calc
      _ ≤ (|x|+2*M)/p 2 := (div_le_div_iff_of_pos_right hp.2).mpr h2
      _ ≤ (|x|+2*M)/m := div_le_div_of_nonneg_left (by positivity) hm hs
      _ ≤ A*T := by dsimp [A]; rw [div_mul_eq_mul_div]; exact (div_le_div_iff_of_pos_right hm).mpr ht
  have hd : 0<2*m/M := by positivity
  have hgap : 2*m/M≤arg 1 x p-arg (-1) x p := by
    have he : arg 1 x p-arg (-1) x p=2*p 0/p 2 := by unfold arg; ring
    rw [he]
    calc
      _ ≤ 2*p 0/M := (div_le_div_iff_of_pos_right hM).mpr (by linarith)
      _ ≤ _ := div_le_div_of_nonneg_left (by positivity [hp.1]) hp.2 hsM
  have hR0 := R_bound hp x _ hd hgap
  have hR (c : ℝ) (hc : c=1 ∨ c= -1) : R c x p≤B*T := by
    have hr : R c x p≤Real.exp 2*((2*m/M)⁻¹+1+|arg c x p|) := by
      rcases hc with h|h
      · rw [h]; exact hR0.1
      · rw [h]; exact hR0.2
    have hc' : |c|≤1 := by rcases hc with h|h <;> rw [h] <;> norm_num
    have ht := harg c hc'
    have hconst := mul_le_mul_of_nonneg_left hT (show 0≤(2*m/M)⁻¹+1 by positivity)
    apply hr.trans
    dsimp [B]
    rw [mul_assoc]
    exact mul_le_mul_of_nonneg_left (by linarith) (Real.exp_pos _).le
  have hdir (c : ℝ) (hc : |c|≤1) : ‖dir c x p‖≤D*T := by
    have ht := harg c hc
    have h := norm_dir_bound hp c x hc
    have h2 : 2+|arg c x p|≤(2+A)*T := by linarith
    apply h.trans
    have H := mul_le_mul hinvs h2 (by positivity) (inv_nonneg.mpr hm.le)
    exact H.trans_eq (by dsimp [D]; ring)
  have hdd (c : ℝ) (hc : |c|≤1) : ‖dirDerivative c x p‖≤E*T := by
    have h := norm_dirDerivative_bound hp c x
    have hh := mul_le_mul (show 2*(p 2)⁻¹≤2*m⁻¹ by linarith) (hdir c hc)
      (norm_nonneg _) (by positivity : 0≤2*m⁻¹)
    exact h.trans (hh.trans_eq (by dsimp [E]; ring))
  have hW : ‖W x p‖≤F*T^2 := by
    unfold W
    refine (norm_sub_le _ _).trans ?_
    simp only [norm_smul,Real.norm_eq_abs,abs_of_pos (R_pos hp _ _)]
    have h0 := mul_le_mul (hR 1 (Or.inl rfl)) (hdir 1 (by norm_num)) (norm_nonneg _) (by positivity : 0≤B*T)
    have h1 := mul_le_mul (hR (-1) (Or.inr rfl)) (hdir (-1) (by norm_num)) (norm_nonneg _) (by positivity : 0≤B*T)
    dsimp [F]
    nlinarith only [h0,h1]
  have hscore : ‖score x p‖≤(F+m⁻¹)*T^2 := by
    unfold score
    refine (norm_sub_le _ _).trans ?_
    rw [norm_smul,norm_e0,Real.norm_of_nonneg (inv_nonneg.mpr hp.1.le),mul_one]
    have h := mul_le_mul_of_nonneg_left (show 1≤T^2 by nlinarith) (inv_nonneg.mpr hm.le)
    linarith
  have hterm (c : ℝ) (hc : c=1 ∨ c= -1) :
      ‖R c x p • (dirDerivative c x p-arg c x p • R1 (dir c x p) (dir c x p))‖
      ≤ B*(E+A*D^2)*T^4 := by
    have hc' : |c|≤1 := by rcases hc with h|h <;> rw [h] <;> norm_num
    have h1 : ‖arg c x p • R1 (dir c x p) (dir c x p)‖≤(A*D^2)*T^3 := by
      rw [norm_smul,Real.norm_eq_abs,InnerProductSpace.norm_rankOne,← pow_two]
      have hd2 := pow_le_pow_left₀ (norm_nonneg _) (hdir c hc') 2
      have H := mul_le_mul (harg c hc') hd2 (sq_nonneg _) (by positivity : 0≤A*T)
      exact H.trans_eq (by ring)
    have h2 : ‖dirDerivative c x p-arg c x p • R1 (dir c x p) (dir c x p)‖≤(E+A*D^2)*T^3 :=
      (norm_sub_le _ _).trans (by linarith [hdd c hc',h1,mul_le_mul_of_nonneg_left hT3 hE.le])
    rw [norm_smul,Real.norm_of_nonneg (R_pos hp c x).le]
    exact (mul_le_mul (hR c hc) h2 (norm_nonneg _) (by positivity)).trans_eq (by ring)
  have hH : ‖H x p‖≤(2*B*(E+A*D^2)+F^2+m⁻¹^2)*T^4 := by
    unfold H
    refine (norm_add_le _ _).trans (add_le_add ((norm_sub_le _ _).trans
      (add_le_add (norm_sub_le _ _) le_rfl)) le_rfl) |>.trans ?_
    have he : ‖(p 0)⁻¹^2 • R1 e0 e0‖=(p 0)⁻¹^2 := by
      rw [norm_smul,InnerProductSpace.norm_rankOne,norm_e0,mul_one,mul_one,
        Real.norm_of_nonneg (sq_nonneg _)]
    rw [InnerProductSpace.norm_rankOne,he,← pow_two]
    have h0 := hterm 1 (Or.inl rfl)
    have h1 := hterm (-1) (Or.inr rfl)
    have hW2 := pow_le_pow_left₀ (norm_nonneg _) hW 2
    have hA2 := pow_le_pow_left₀ (inv_nonneg.mpr hp.1.le) hinva 2
    have hA4 := mul_le_mul_of_nonneg_left ((hT.trans hT2).trans hT4) (sq_nonneg m⁻¹)
    nlinarith only [h0,h1,hW2,hA2,hA4]
  have hscore' : ‖score x p‖≤(F+m⁻¹)*T^4 := hscore.trans (mul_le_mul_of_nonneg_left hT4 (by positivity))
  change ‖score x p‖≤C*T^4 ∧ ‖H x p‖≤C*T^4
  constructor
  · exact hscore'.trans (mul_le_mul_of_nonneg_right (by dsimp [C]; linarith [show 0≤2*B*(E+A*D^2)+F^2+m⁻¹^2 by positivity]) (pow_nonneg hT0 _))
  · exact hH.trans (mul_le_mul_of_nonneg_right (by dsimp [C]; linarith [show 0≤F+m⁻¹ by positivity]) (pow_nonneg hT0 _))

theorem score_continuous {p : V} (hp : p ∈ interior) :
    Continuous (fun x ↦ score x p) := by
  have hc (c : ℝ) : Continuous (fun x ↦ arg c x p) := by unfold arg; fun_prop
  have hd (c : ℝ) : Continuous (fun x ↦ dir c x p) := by
    unfold dir
    fun_prop
  have hm : Continuous (fun x ↦ mass x p) :=
    (cdf_continuous.comp (hc 1)).sub (cdf_continuous.comp (hc (-1)))
  have hr (c : ℝ) : Continuous (fun x ↦ R c x p) :=
    (phi_cont.comp (hc c)).div hm (fun x ↦ (mass_pos hp x).ne')
  unfold score W
  fun_prop

theorem H_continuous {p : V} (hp : p ∈ interior) : Continuous (fun x ↦ H x p) := by
  have hc (c : ℝ) : Continuous (fun x ↦ arg c x p) := by unfold arg; fun_prop
  have hd (c : ℝ) : Continuous (fun x ↦ dir c x p) := by unfold dir; fun_prop
  have hm : Continuous (fun x ↦ mass x p) :=
    (cdf_continuous.comp (hc 1)).sub (cdf_continuous.comp (hc (-1)))
  have hr (c : ℝ) : Continuous (fun x ↦ R c x p) :=
    (phi_cont.comp (hc c)).div hm (fun x ↦ (mass_pos hp x).ne')
  have hdd (c : ℝ) : Continuous (fun x ↦ dirDerivative c x p) := by
    unfold dirDerivative
    fun_prop
  have hw : Continuous (fun x ↦ W x p) := by unfold W; fun_prop
  have ho (c : ℝ) : Continuous (fun x ↦ R1 (dir c x p) (dir c x p)) :=
    ((R1).continuous.comp (hd c)).clm_apply (hd c)
  have how : Continuous (fun x ↦ R1 (W x p) (W x p)) :=
    ((R1).continuous.comp hw).clm_apply hw
  unfold H
  fun_prop

theorem H_continuousOn (x : ℝ) : ContinuousOn (H x) interior := by
  intro p hp
  have ha (c : ℝ) : ContinuousAt (arg c x) p := (arg_deriv hp c x).continuousAt
  have hd (c : ℝ) : ContinuousAt (dir c x) p := (dir_deriv hp c x).continuousAt
  have hr (c : ℝ) : ContinuousAt (R c x) p := (R_deriv hp c x).continuousAt
  have hs : ContinuousAt (fun q : V ↦ (q 2)⁻¹) p :=
    (PiLp.continuous_apply 2 _ 2).continuousAt.inv₀ hp.2.ne'
  have h0 : ContinuousAt (fun q : V ↦ (q 0)⁻¹) p :=
    (PiLp.continuous_apply 2 _ 0).continuousAt.inv₀ hp.1.ne'
  have hdd (c : ℝ) : ContinuousAt (dirDerivative c x) p := by unfold dirDerivative; fun_prop
  have hw : ContinuousAt (W x) p := by unfold W; fun_prop
  have ho (c : ℝ) : ContinuousAt (fun q ↦ R1 (dir c x q) (dir c x q)) p :=
    ((R1).continuous.continuousAt.comp (hd c)).clm_apply (hd c)
  have how : ContinuousAt (fun q ↦ R1 (W x q) (W x q)) p :=
    ((R1).continuous.continuousAt.comp hw).clm_apply hw
  apply ContinuousAt.continuousWithinAt
  unfold H
  fun_prop

theorem profile_integrable {p : V} (hp : p ∈ interior) (j : ℕ) :
    Integrable (fun x : ℝ ↦ (1+|x|)^j) (law (physical p)) := by
  let := law_probability (interior_subset hp)
  have hi := ((integrable_const (1:ℝ)).add (power_integrable (interior_subset hp) j)).const_mul (2^j:ℝ)
  refine hi.mono' (by fun_prop) (ae_of_all _ fun x ↦ ?_)
  rw [Real.norm_of_nonneg (pow_nonneg (by positivity) _)]
  change (1+|x|)^j≤(2:ℝ)^j*(1+|x|^j)
  rcases le_total |x| 1 with hx|hx
  · have h := pow_le_pow_left₀ (show 0≤1+|x| by positivity) (show 1+|x|≤2 by linarith) j
    exact h.trans (le_mul_of_one_le_right (by positivity) (by linarith [pow_nonneg (abs_nonneg x) j]))
  · have h := pow_le_pow_left₀ (show 0≤1+|x| by positivity) (show 1+|x|≤2*|x| by linarith) j
    rw [mul_pow] at h
    exact h.trans (mul_le_mul_of_nonneg_left (by linarith) (by positivity))

theorem exists_ball_box {p : V} (hp : p ∈ interior) :
    ∃ ρ>0, ∃ m>0, ∃ M>0, ∀ q ∈ Metric.closedBall p ρ,
      m≤q 0 ∧ m≤q 2 ∧ q 0≤M ∧ q 2≤M ∧ |q 1|≤M := by
  let ρ := min (p 0) (p 2)/2
  have hr : 0<ρ := by dsimp [ρ]; have := hp.1; have := hp.2; positivity
  let M := |p 0|+|p 1|+|p 2|+ρ+1
  have hM : 0<M := by dsimp [M]; positivity
  refine ⟨ρ,hr,ρ,hr,M,hM,?_⟩
  intro q hq
  have hcoord (i : Fin 3) : |q i-p i|≤ρ := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have h0 : 2*ρ≤p 0 := by dsimp [ρ]; linarith [min_le_left (p 0) (p 2)]
  have h2 : 2*ρ≤p 2 := by dsimp [ρ]; linarith [min_le_right (p 0) (p 2)]
  refine ⟨by linarith [(abs_le.mp (hcoord 0)).1],by linarith [(abs_le.mp (hcoord 2)).1],?_,?_,?_⟩
  · dsimp [M]; linarith [(abs_le.mp (hcoord 0)).2,abs_nonneg (p 1),abs_nonneg (p 2),le_abs_self (p 0)]
  · dsimp [M]; linarith [(abs_le.mp (hcoord 2)).2,abs_nonneg (p 0),abs_nonneg (p 1),le_abs_self (p 2)]
  · have ht : |q 1|≤|q 1-p 1|+|p 1| := by simpa using abs_add_le (q 1-p 1) (p 1)
    dsimp [M]
    linarith [ht,hcoord 1,abs_nonneg (p 0),abs_nonneg (p 2)]

@[expose] def point (p : V) (hp : p ∈ interior) : InteriorPoint V where
  truth := p
  domain := interior
  truth_mem := hp
  isOpen_domain := (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem localLikelihood_nonempty {p : V} (hp : p ∈ interior) :
    Nonempty (LocalLikelihood (ν:=law (physical p)) (point p hp) L score H) := by
  obtain ⟨r,hr,m,hm,M,hM,hbox⟩ := exists_ball_box hp
  obtain ⟨C,hC,hg⟩ := growth_box hm hM
  have hsub : Metric.closedBall p r ⊆ interior := fun q hq ↦
    ⟨hm.trans_le (hbox q hq).1,hm.trans_le (hbox q hq).2.1⟩
  exact ⟨{
          radius := r
          radius_pos := hr
          ball_subset := hsub
          deriv_log := fun x q hq ↦ log_deriv (hsub hq) x
          deriv_gradient := fun x q hq ↦ score_deriv (hsub hq) x
          continuous_hessian := fun x ↦ (H_continuousOn x).mono hsub
          measurable_hessian := fun q hq ↦ (H_continuous (hsub hq)).measurable
          envelope := fun x ↦ C*(1+|x|)^4
          integrable_envelope := (profile_integrable hp 4).const_mul C
          bound := fun x q hq ↦
            (hg q (hbox q hq).1 (hbox q hq).2.1 (hbox q hq).2.2.1
              (hbox q hq).2.2.2.1 (hbox q hq).2.2.2.2 x).2 }⟩

noncomputable def localLikelihood {p : V} (hp : p ∈ interior) :
    LocalLikelihood (ν:=law (physical p)) (point p hp) L score H :=
  Classical.choice (localLikelihood_nonempty hp)

end Asymptotics.Bhatt

end
