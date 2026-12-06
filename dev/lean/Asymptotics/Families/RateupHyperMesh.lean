module

public import Asymptotics.Families.HyperRationalMesh
import all Asymptotics.Families.HyperRationalMesh
import Mathlib.Topology.Instances.AddCircle.DenseSubgroup
public import Mathlib.NumberTheory.Real.Irrational
import Mathlib.Data.Int.GCD

set_option linter.style.header false
public section
open Real Set Filter Topology Metric
namespace Asymptotics.RateupHyperMesh

/-- Scaled chart of the known-draw-count urn family and its binomial
closure component. Integer populations include all admissible margins. -/
def feasible (m : ℕ) (p s : ℝ) : Set (ℝ×ℝ) :=
  {z | (z.2=0 ∧ ∃ a ∈ Icc (0:ℝ) 1,z.1=s*(a-p)) ∨
    ∃ N K : ℕ, m≤N ∧ 0<N ∧ K≤N ∧
      z=(s*((K:ℝ)/N-p),s/N)}

def halfPlane : Set (ℝ×ℝ) := {z | 0≤z.2}

theorem feasible_subset_halfPlane {m : ℕ} {p s : ℝ} (hs : 0≤s) :
    feasible m p s ⊆ halfPlane := by
  intro z hz
  rcases hz with h|⟨N,K,hN,hN0,hK,rfl⟩
  · exact h.1.symm.le
  · exact div_nonneg hs (Nat.cast_nonneg _)

theorem feasible_subset_fan {m a q : ℕ} {s : ℝ} (hq : 0<q) (hs : 0<s) :
    feasible m ((a:ℝ)/q) s ⊆ HyperRationalMesh.raySet q := by
  intro z hz
  rcases hz with h|⟨N,K,hN,hN0,hK,rfl⟩
  · exact Or.inl h.1
  · exact HyperRationalMesh.finite_mem hq hN0 hs

theorem axis_recovery (m : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (u : ℝ) :
    ∀ᶠ s : ℝ in atTop, (u,0)∈feasible m p s := by
  filter_upwards [eventually_gt_atTop (|u|/min p (1-p)+1)] with s hs
  have hm : 0<min p (1-p) := lt_min hp (by linarith)
  have hs0 : 0<s := by linarith [div_nonneg (abs_nonneg u) hm.le]
  have h : |u|/s<min p (1-p) := by
    apply (div_lt_iff₀ hs0).mpr
    have H := (div_lt_iff₀ hm).mp (show |u|/min p (1-p)<s by linarith)
    simpa [mul_comm] using H
  have hi : p+u/s∈Icc (0:ℝ) 1 := by
    rw [← abs_of_pos hs0,← abs_div] at h
    have h' := abs_lt.mp h
    constructor <;> linarith [min_le_left p (1-p),min_le_right p (1-p)]
  refine Or.inl ⟨rfl,p+u/s,hi,?_⟩
  field_simp [hs0.ne'] <;> ring

/-- An irrational slope provides arbitrarily small positive integer
linear combinations. -/
theorem irrational_small_step {p : ℝ} (hp : Irrational p) {ε : ℝ} (hε : 0<ε) :
    ∃ k n : ℤ, 0<(k:ℝ)-p*n ∧ (k:ℝ)-p*n<ε := by
  have hd : Dense (AddSubgroup.closure ({p,1} : Set ℝ) : Set ℝ) :=
    dense_addSubgroupClosure_pair_iff.mpr (by simpa using hp)
  obtain ⟨x,hx,hx'⟩ := hd.exists_mem_open (isOpen_Ioo : IsOpen (Ioo (0:ℝ) ε))
    ⟨ε/2,by constructor <;> linarith⟩
  obtain ⟨j,k,h⟩ := AddSubgroup.mem_closure_pair.mp hx
  refine ⟨k,-j,?_⟩
  have he : (k:ℝ)-p*((-j:ℤ):ℝ)=x := by
    rw [← h]
    simp [zsmul_eq_mul]
    ring
  rw [he]
  exact hx'

/-- Bounded integer corrections are enough to approximate a prescribed
residual for every base population (uniformly, not just on a
subsequence of population sizes). -/
theorem irrational_bounded_residual {p : ℝ} (hp : Irrational p) {ε : ℝ} (hε : 0<ε) :
    ∃ C≥0, ∀ y ∈ Icc (0:ℝ) 1, ∃ k n : ℤ,
      |(n:ℝ)|≤C ∧ |((k:ℝ)-p*n)-y|<ε := by
  obtain ⟨k,n,hδ,hδε⟩ := irrational_small_step hp hε
  let δ := (k:ℝ)-p*n
  refine ⟨(1/δ+1)*|(n:ℝ)|,by positivity,?_⟩
  intro y hy
  let j : ℤ := ⌊y/δ⌋
  have hj : 0≤j := Int.floor_nonneg.mpr (div_nonneg hy.1 hδ.le)
  have hj' : (j:ℝ)≤y/δ := Int.floor_le _
  have hj'' : y/δ<(j:ℝ)+1 := Int.lt_floor_add_one _
  refine ⟨j*k,j*n,?_ ,?_⟩
  · push_cast
    rw [abs_mul,abs_of_nonneg (by exact_mod_cast hj)]
    apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
    exact hj'.trans ((div_le_div_of_nonneg_right hy.2 hδ.le).trans (by linarith))
  · have he : ((j*k:ℤ):ℝ)-p*((j*n:ℤ):ℝ)=(j:ℝ)*δ := by push_cast; unfold δ; ring
    rw [he,abs_of_nonpos (sub_nonpos.mpr ((le_div_iff₀ hδ).mp hj'))]
    have h := (div_lt_iff₀ hδ).mp hj''
    linarith

/-- For a positive target inverse-population coordinate, bounded
population errors and a small residual error give the desired scaled
chart approximation. -/
theorem bounded_chart_recovery (m : ℕ) {p u v : ℝ}
    (hp : 0<p) (hp1 : p<1) (hv : 0<v) {ε : ℝ} (hε : 0<ε)
    {C : ℝ} (hC : 0≤C)
    (h : ∀ s : ℝ, ∃ N K : ℤ, |(N:ℝ)-s/v|≤C ∧ |((K:ℝ)-p*N)-u/v|<ε/(4*(v+1))) :
    ∀ᶠ s : ℝ in atTop, ∃ z∈feasible m p s, dist z (u,v)<ε := by
  let D := |u/v|+ε/(4*(v+1))
  have hD : 0≤D := by positivity
  have hsN : Tendsto (fun s : ℝ ↦ s/v-C) atTop atTop :=
    tendsto_atTop_add_const_right _ (-C) (tendsto_id.atTop_div_const hv)
  have hsV : Tendsto (fun s : ℝ ↦ v*C/(s/v-C)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop hsN
  have hsU : Tendsto (fun s : ℝ ↦ (|u/v|+1)*(v*C/(s/v-C))) atTop (𝓝 0) := by
    simpa using hsV.const_mul (|u/v|+1)
  filter_upwards [hsN.eventually (eventually_gt_atTop (max (m:ℝ) (max 1 (max (D/p) (D/(1-p)))))),
    hsV.eventually (Iio_mem_nhds (show 0<min 1 (ε/2) by positivity)),
    hsU.eventually (Iio_mem_nhds (half_pos hε))] with s hs hs' hs''
  obtain ⟨N,K,hN,hK⟩ := h s
  have hNlow : s/v-C≤(N:ℝ) := by linarith [(abs_le.mp hN).1]
  have hs0 : 0<s/v-C := by
    exact (show 0≤max (m:ℝ) (max 1 (max (D/p) (D/(1-p)))) by positivity).trans_lt hs
  have hNp : 0<(N:ℝ) := hs0.trans_le hNlow
  have hNbound : (m:ℝ)<N := (lt_of_le_of_lt (le_max_left _ _) hs).trans_le hNlow
  have hN1 : D/p<N := (lt_of_le_of_lt ((le_max_left (D/p) (D/(1-p))).trans ((le_max_right (1:ℝ) _).trans (le_max_right (m:ℝ) _))) hs).trans_le hNlow
  have hN2 : D/(1-p)<N := (lt_of_le_of_lt ((le_max_right (D/p) (D/(1-p))).trans ((le_max_right (1:ℝ) _).trans (le_max_right (m:ℝ) _))) hs).trans_le hNlow
  have hres : |(K:ℝ)-p*N|≤D := by
    have H := abs_sub_le ((K:ℝ)-p*N) (u/v) 0
    simp only [sub_zero] at H
    dsimp [D]
    linarith [hK.le]
  have hKp : 0≤(K:ℝ) := by
    have h1 := (div_lt_iff₀ hp).mp hN1
    linarith [(abs_le.mp hres).1]
  have hKN : (K:ℝ)≤N := by
    have h2 := (div_lt_iff₀ (sub_pos.mpr hp1)).mp hN2
    linarith [(abs_le.mp hres).2]
  have hNint : 0≤N := by exact_mod_cast hNp.le
  have hKint : 0≤K := by exact_mod_cast hKp
  let z : ℝ×ℝ := (s*((K:ℝ)/N-p),s/N)
  have hz : z∈feasible m p s := by
    refine Or.inr ⟨N.toNat,K.toNat,?_,?_,?_,?_⟩
    · exact_mod_cast (show (m:ℤ)≤N.toNat by rw [Int.toNat_of_nonneg hNint]; exact_mod_cast hNbound.le)
    · exact_mod_cast (show (0:ℤ)<N.toNat by rw [Int.toNat_of_nonneg hNint]; exact_mod_cast hNp)
    · exact_mod_cast (show (K.toNat:ℤ)≤N.toNat by rw [Int.toNat_of_nonneg hKint,Int.toNat_of_nonneg hNint]; exact_mod_cast hKN)
    · have hNcast : (N.toNat:ℝ)=(N:ℝ) := by exact_mod_cast Int.toNat_of_nonneg hNint
      have hKcast : (K.toNat:ℝ)=(K:ℝ) := by exact_mod_cast Int.toNat_of_nonneg hKint
      simp [z,hNcast,hKcast]
  have hV : |s/N-v|≤v*C/(s/v-C) := by
    have he : s/N-v= -v*((N:ℝ)-s/v)/N := by field_simp [hNp.ne',hv.ne']; ring
    rw [he,abs_div,abs_mul,abs_neg,abs_of_pos hv,abs_of_pos hNp]
    exact (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hN hv.le) hNp.le).trans
      (div_le_div_of_nonneg_left (by positivity) hs0 hNlow)
  have hV' : |s/N-v|<min 1 (ε/2) := hV.trans_lt hs'
  have hS : |s/N|≤v+1 := by linarith [abs_sub_abs_le_abs_sub (s/N) v,abs_of_pos hv,min_le_left (1:ℝ) (ε/2)]
  have hU : |z.1-u|<ε := by
    have he : z.1-u=(s/N)*(((K:ℝ)-p*N)-u/v)+(u/v)*(s/N-v) := by
      dsimp [z]; field_simp [hNp.ne',hv.ne']; ring
    rw [he]
    refine (abs_add_le _ _).trans_lt ?_
    rw [abs_mul,abs_mul]
    have h1 : |s/N| * |(K:ℝ)-p*N-u/v|<ε/4 := by
      refine (mul_le_mul_of_nonneg_right hS (abs_nonneg _)).trans_lt ?_
      calc
        _ < (v+1)*(ε/(4*(v+1))) := mul_lt_mul_of_pos_left hK (by positivity)
        _ = _ := by field_simp
    have h2 : |u/v| * |s/N-v|<ε/2 :=
      ((mul_le_mul_of_nonneg_left hV (abs_nonneg _)).trans
        (mul_le_mul_of_nonneg_right (show |u/v|≤|u/v|+1 by linarith) (by positivity))).trans_lt hs''
    linarith
  refine ⟨z,hz,?_⟩
  rw [Prod.dist_eq,max_lt_iff,Real.dist_eq,Real.dist_eq]
  exact ⟨hU,hV'.trans_le ((min_le_right _ _).trans (by linarith))⟩

theorem irrational_recovery (m : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (hirr : Irrational p)
    {z : ℝ×ℝ} (hz : z∈halfPlane) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ s : ℝ in atTop, ∃ y∈feasible m p s, dist y z<ε := by
  by_cases h0 : z.2=0
  · filter_upwards [axis_recovery m hp hp1 z.1] with s hs
    have he : z=(z.1,0) := Prod.ext rfl h0
    exact ⟨z,he ▸ hs,by simpa using hε⟩
  have hv : 0<z.2 := lt_of_le_of_ne hz (Ne.symm h0)
  obtain ⟨C,hC,h⟩ := irrational_bounded_residual hirr (show 0<ε/(4*(z.2+1)) by positivity)
  apply bounded_chart_recovery m hp hp1 hv hε (show 0≤C+1 by linarith)
  intro s
  let N₀ : ℤ := ⌊s/z.2⌋
  let K₀ : ℤ := ⌊p*(N₀:ℝ)+z.1/z.2⌋
  let y := p*(N₀:ℝ)+z.1/z.2-(K₀:ℝ)
  have hy : y∈Icc (0:ℝ) 1 := ⟨sub_nonneg.mpr (Int.floor_le _),by linarith [Int.lt_floor_add_one (p*(N₀:ℝ)+z.1/z.2)]⟩
  obtain ⟨k,n,hn,hk⟩ := h y hy
  refine ⟨N₀+n,K₀+k,?_ ,?_⟩
  · push_cast
    have hN : |(N₀:ℝ)-s/z.2|≤1 := by
      rw [abs_of_nonpos (sub_nonpos.mpr (Int.floor_le _))]
      linarith [Int.lt_floor_add_one (s/z.2)]
    calc
      _ = |((N₀:ℝ)-s/z.2)+(n:ℝ)| := by ring_nf
      _ ≤ _ := (abs_add_le _ _).trans (by linarith)
  · push_cast
    have he : (K₀:ℝ)+(k:ℝ)-p*((N₀:ℝ)+(n:ℝ))-z.1/z.2=(k:ℝ)-p*n-y := by unfold y; ring
    rwa [he]

/-- The denominator of a reduced rational imposes an actual fan.
Every ray point is recoverable at every sufficiently large scaling,
not just along a special subsequence. -/
theorem rational_recovery (m a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q)
    {z : ℝ×ℝ} (hz : z∈HyperRationalMesh.raySet q) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ s : ℝ in atTop, ∃ y∈feasible m ((a:ℝ)/q) s, dist y z<ε := by
  have hq : 0<q := by omega
  have hqR : 0<(q:ℝ) := by exact_mod_cast hq
  have hpa : 0<(a:ℝ)/q := div_pos (by exact_mod_cast ha) hqR
  have hp1 : (a:ℝ)/q<1 := (div_lt_one hqR).mpr (by exact_mod_cast haq)
  rcases hz with hz|⟨hv,j,hj⟩
  · filter_upwards [axis_recovery m hpa hp1 z.1] with s hs
    have he : z=(z.1,0) := Prod.ext rfl hz
    exact ⟨z,he ▸ hs,by simpa using hε⟩
  let N₀ : ℤ := -(Nat.gcdB q a)*j
  let K₀ : ℤ := Nat.gcdA q a*j
  have hbez := Nat.gcd_eq_gcd_ab q a
  have hc' : q.gcd a=1 := hc.symm
  rw [hc'] at hbez
  have he : (q:ℤ)*K₀-(a:ℤ)*N₀=j := by
    unfold K₀ N₀
    linear_combination -j*hbez
  apply bounded_chart_recovery m hpa hp1 hv hε (show 0≤|(N₀:ℝ)|+(q:ℝ) by positivity)
  intro s
  let l : ℤ := ⌊s/(z.2*(q:ℝ))⌋
  refine ⟨N₀+(q:ℤ)*l,K₀+(a:ℤ)*l,?_ ,?_⟩
  · push_cast
    have hl : (l:ℝ)≤s/(z.2*(q:ℝ)) := Int.floor_le _
    have hl' : s/(z.2*(q:ℝ))<(l:ℝ)+1 := Int.lt_floor_add_one _
    have h1 : (q:ℝ)*(l:ℝ)≤s/z.2 := by
      have hh := mul_le_mul_of_nonneg_left hl hqR.le
      have he : (q:ℝ)*(s/(z.2*q))=s/z.2 := by field_simp [hqR.ne',hv.ne']
      rwa [he] at hh
    have h2 : s/z.2<(q:ℝ)*(l:ℝ)+q := by
      have hh := mul_lt_mul_of_pos_left hl' hqR
      have he : (q:ℝ)*(s/(z.2*q))=s/z.2 := by field_simp [hqR.ne',hv.ne']
      rw [he,mul_add,mul_one] at hh
      exact hh
    calc
      _ = |(N₀:ℝ)+((q:ℝ)*(l:ℝ)-s/z.2)| := by ring_nf
      _ ≤ _ := (abs_add_le _ _).trans (by rw [abs_of_nonpos (sub_nonpos.mpr h1)]; linarith)
  · push_cast
    have hres : (q:ℝ)*(K₀:ℝ)-(a:ℝ)*(N₀:ℝ)=j := by exact_mod_cast he
    have hratio : z.1/z.2=(j:ℝ)/q := by
      apply (div_eq_iff hv.ne').mpr
      field_simp [hqR.ne']
      linarith [hj]
    rw [hratio]
    have hEq : ((K₀:ℝ)+(a:ℝ)*(l:ℝ))-(a:ℝ)/q*((N₀:ℝ)+(q:ℝ)*(l:ℝ))-(j:ℝ)/q=0 := by
      field_simp [hqR.ne']
      linarith [hres]
    rw [hEq,abs_zero]
    positivity

/-- Both inner and outer local feasible-set convergence conditions.
The outer part is stronger than a sequential upper limit: each
positive-scale grid already lies in the limiting closed set. -/
theorem irrational_mesh (m : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (hirr : Irrational p) :
    IsClosed halfPlane ∧
    (∀ s>0,feasible m p s⊆halfPlane) ∧
    (∀ z∈halfPlane,∀ ε>0,∀ᶠ s : ℝ in atTop,∃ y∈feasible m p s,dist y z<ε) :=
  ⟨isClosed_le continuous_const continuous_snd,
   fun _ hs ↦ feasible_subset_halfPlane hs.le,
   fun _ hz _ hε ↦ irrational_recovery m hp hp1 hirr hz hε⟩

theorem rational_mesh (m a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) :
    IsClosed (HyperRationalMesh.raySet q) ∧
    (∀ s>0,feasible m ((a:ℝ)/q) s⊆HyperRationalMesh.raySet q) ∧
    (∀ z∈HyperRationalMesh.raySet q,∀ ε>0,∀ᶠ s : ℝ in atTop,
      ∃ y∈feasible m ((a:ℝ)/q) s,dist y z<ε) :=
  ⟨HyperRationalMesh.raySet_closed q,fun _ hs ↦ feasible_subset_fan (by omega) hs,
    fun _ hz _ hε ↦ rational_recovery m a q ha haq hc hz hε⟩


end Asymptotics.RateupHyperMesh
end
