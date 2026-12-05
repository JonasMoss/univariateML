module

public import Asymptotics.Families.BetaBinomialAtoms
public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage
import all UnivariateML.Family.Discrete4BBinom

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval NNReal

namespace Asymptotics.BetaBinomialAtoms
open UnivariateML.Discrete4BBinom

/-- The first-order interior-cell leakage per unit total concentration. -/
noncomputable def leakageCoefficient (m k : ℕ) (p : ℝ) : ℝ :=
  (m.choose k:ℝ)*p*(1-p)*rising (k-1) 1*rising (m-k-1) 1/rising (m-1) 1

theorem interior_cell_leakage_slope {m k : ℕ} (hk : 0<k) (hkm : k<m)
    {p : ℝ} (hp : p∈Ioo 0 1) :
    Tendsto (fun t : ℝ ↦ mass m k (p*t) ((1-p)*t)/t) (𝓝[>] 0)
      (𝓝 (leakageCoefficient m k p)) := by
  have hm : 0<m := hk.trans hkm
  have hr (j : ℕ) (a : ℝ) :
      Tendsto (fun t : ℝ ↦ rising j (1+a*t)) (𝓝[>] 0) (𝓝 (rising j 1)) := by
    have hc : Continuous (fun t : ℝ ↦ rising j (1+a*t)) :=
      (rising_cont j).comp (by fun_prop)
    have h : Tendsto (fun t : ℝ ↦ rising j (1+a*t)) (𝓝[>] 0) (𝓝 (rising j (1+a*0))) :=
      hc.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
    simpa only [mul_zero,add_zero] using h
  have h := (((hr (k-1) p).mul (hr (m-k-1) (1-p))).const_mul ((m.choose k:ℝ)*p*(1-p)))
    |>.div (hr (m-1) 1) (rising_pos _ one_pos).ne'
  change Tendsto _ _ (𝓝 (((m.choose k:ℝ)*p*(1-p))*(rising (k-1) 1*rising (m-k-1) 1)/rising (m-1) 1)) at h
  have he : ((m.choose k:ℝ)*p*(1-p))*(rising (k-1) 1*rising (m-k-1) 1)/rising (m-1) 1=
      leakageCoefficient m k p := by unfold leakageCoefficient; ring
  rw [he] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (a:=(0:ℝ)) (s:=Ioi 0)] with t ht
  have ht' : 0<t := ht
  have hD := (rising_pos (m-1) (show 0<1+t by positivity)).ne'
  have hsum : p*t+(1-p)*t=t := by ring
  simp only [Pi.div_apply,one_mul,mass,hsum,rising_first hm t,rising_first hk (p*t),
    rising_first (show 0<m-k by omega) ((1-p)*t)]
  field_simp [ht'.ne',hD]

def interiorCells (m : ℕ) : Finset ℕ := ((Finset.range (m+1)).erase 0).erase m

theorem interiorCells_spec {m k : ℕ} :
    k∈interiorCells m ↔ 0<k ∧ k<m := by
  simp [interiorCells]
  omega

noncomputable def leakageSlope (m : ℕ) (p : ℝ) :=
  ∑ k∈interiorCells m, leakageCoefficient m k p

theorem leakageSlope_pos {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : p∈Ioo 0 1) :
    0<leakageSlope m p := by
  have hpos (k : ℕ) (hk : k∈interiorCells m) : 0<leakageCoefficient m k p := by
    obtain ⟨hk0,hkm⟩ := interiorCells_spec.mp hk
    unfold leakageCoefficient
    exact div_pos (mul_pos (mul_pos (mul_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos hkm.le))
      hp.1) (sub_pos.mpr hp.2)) (rising_pos _ one_pos)) (rising_pos _ one_pos))
      (rising_pos _ one_pos)
  exact Finset.sum_pos hpos ⟨1,interiorCells_spec.mpr ⟨by omega,by omega⟩⟩

theorem leakage_mass_eq {m : ℕ} (hm : 0<m) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    1-mass m 0 a b-mass m m a b =
      ∑ k∈interiorCells m,mass m k a b := by
  have h0 : 0∈Finset.range (m+1) := by simp
  have hM : m∈(Finset.range (m+1)).erase 0 := by simp [hm.ne']
  have h1 := Finset.sum_erase_add (s:=Finset.range (m+1)) (f:=fun k ↦ mass m k a b) h0
  have h2 := Finset.sum_erase_add (s:=(Finset.range (m+1)).erase 0)
    (f:=fun k ↦ mass m k a b) hM
  rw [mass_sum m ha hb] at h1
  unfold interiorCells
  linarith

/-- On the fixed-mean concentration ray the leakage is linear,
with strictly positive explicit coefficient for size at least two. -/
theorem total_leakage_slope {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : p∈Ioo 0 1) :
    Tendsto (fun t : ℝ ↦ (1-mass m 0 (p*t) ((1-p)*t)-mass m m (p*t) ((1-p)*t))/t)
      (𝓝[>] 0) (𝓝 (leakageSlope m p)) := by
  have h := tendsto_finsetSum (interiorCells m) (fun k hk ↦
    interior_cell_leakage_slope (interiorCells_spec.mp hk).1 (interiorCells_spec.mp hk).2 hp)
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (a:=(0:ℝ)) (s:=Ioi 0)] with t ht
  rw [leakage_mass_eq (show 0<m by omega) (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht),
    Finset.sum_div]

/-- A physical concentration sequence with the prescribed Poisson
leakage intensity; all models have the same positive fixed size. -/
theorem pair_local_poisson {m : ℕ} (hm : 2≤m) {p : ℝ} (hp : p∈Ioo 0 1)
    (h : ℝ≥0) (hh : 0<h) :
    ∃ μ : ℕ→ProbabilityMeasure ℕ,
      (∀ n, ∃ t, ∃ ht : 0<t, μ n=law m (p*t) ((1-p)*t) (mul_pos hp.1 ht) (mul_pos (sub_pos.mpr hp.2) ht)) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure ℕ)),
        TendstoInDistribution (fun n ω ↦ ∑ i∈Finset.range n,
          Lattice.escapeMark ({0,m}:Set ℕ) ((s n).obs i ω))
          atTop id P (poissonMeasure h)) := by
  let C := leakageSlope m p
  have hC : 0<C := leakageSlope_pos hm hp
  let t (n : ℕ) := (h:ℝ)/C/((n:ℝ)+1)
  have ht (n : ℕ) : 0<t n := by dsimp [t]; positivity
  let μ n := law m (p*t n) ((1-p)*t n) (mul_pos hp.1 (ht n)) (mul_pos (sub_pos.mpr hp.2) (ht n))
  refine ⟨μ,fun n ↦ ⟨t n,ht n,rfl⟩,?_⟩
  intro Ω _ P _ s
  apply Lattice.escapeCount_limit s (by simp : MeasurableSet ({0,m}:Set ℕ)) h
  have ht0 : Tendsto t atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within
    · exact tendsto_const_nhds.div_atTop
        (tendsto_atTop_add_const_right atTop 1 tendsto_natCast_atTop_atTop)
    · exact Eventually.of_forall ht
  have hnt : Tendsto (fun n : ℕ ↦ (n:ℝ)*t n) atTop (𝓝 ((h:ℝ)/C)) := by
    have he : Tendsto (fun n : ℕ ↦ (n:ℝ)/(1+(n:ℝ))) atTop (𝓝 1) := by
      simpa using tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) 1 1 one_ne_zero
    have h' := he.const_mul ((h:ℝ)/C)
    simpa [t,mul_comm,div_eq_mul_inv,mul_assoc,add_comm] using h'
  have hℓ := (total_leakage_slope hm hp).comp ht0
  have hres := hnt.mul hℓ
  have hcancel : (h:ℝ)/C*leakageSlope m p=h := div_mul_cancel₀ _ hC.ne'
  rw [hcancel] at hres
  apply hres.congr
  intro n
  have he : (Lattice.leakage (μ n:Measure ℕ) ({0,m}:Set ℕ) : ℝ) =
      1-mass m 0 (p*t n) ((1-p)*t n)-mass m m (p*t n) ((1-p)*t n) := by
    unfold Lattice.leakage
    change (μ n:Measure ℕ).real ({0,m}:Set ℕ)ᶜ=_
    rw [probReal_compl_eq_one_sub (by simp),show ({0,m}:Set ℕ)={0}∪{m} by ext x; simp [or_comm],
      measureReal_union (by simp [show (0:ℕ)≠m by omega]) (measurableSet_singleton _)
        (measure_ne_top _ _) (measure_ne_top _ _)]
    dsimp [μ]
    rw [law_mass,law_mass]
    ring
  rw [he]
  dsimp [Function.comp_def]
  field_simp [(ht n).ne']

end Asymptotics.BetaBinomialAtoms
end
