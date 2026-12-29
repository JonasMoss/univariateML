import type {GeneratedAPI} from './family-types';
export interface Modifiers { zero?: 'none' | 'truncated' | 'modified' | 'inflated'; truncate?: [number, number] }
export interface ModifierControls extends Modifiers { tol?: number; iterlim?: number }
export interface IntervalData {lower: Float64Array; upper: Float64Array}
export interface Tail extends Modifiers { lower?: boolean; log?: boolean }
export type MaximizerPiece =
  | {kind: 'progression'; first: number; spacing: number}
  | {kind: 'points' | 'box' | 'relation'; [field: string]: unknown};
export interface MaximizerSet { version: number; coordinates: string[]; pieces: MaximizerPiece[] }
export interface Fit<P> { estimates: P; logLik: number; iterations: number; status: 'Ok'; certified: boolean; unique: boolean | null; maximizer_set?: MaximizerSet; fixed: (keyof P)[]; warnings: string[]; restricted: Record<string, string>; [field: string]: unknown }
/** Selected stopped fits; catch as Error and inspect kind before narrowing. */
export interface FitStop extends Error {
  kind: 'invalid' | 'unsupported' | 'limit' | 'budget' | 'nomle' | 'numerical' | 'unresolved' | 'tolerance' | 'conditioning';
  reason: string;
  certified?: boolean;
  attainable_tol: number;
  model: string;
  estimates: Record<string, number>;
  candidates: Array<{model: string; loglik_lower: number; loglik_upper: number;
    [coefficient: string]: string | number}>;
  limit_loglik: number; loglik_lower: number; loglik_upper: number;
  segment_loglik_upper: number;
  warnings: string[];
}
export interface Covariance<P> {
  matrix: Float64Array[]; names: (keyof P)[]; held: (keyof P)[];
  type: 'sandwich' | 'observed'; condition: number; validity: string; warnings: string[];
}
export type ModifiedParameters<A extends number[]> = A | [...A, number];
export interface Evaluation<A extends number[] = number[]> {
  d(x: Float64Array, params: ModifiedParameters<A>, flags?: Pick<Tail, 'log'> & Modifiers): Float64Array;
  p(x: Float64Array, params: ModifiedParameters<A>, flags?: Tail): Float64Array;
  q(x: Float64Array, params: ModifiedParameters<A>, flags?: Tail): Float64Array;
  r(n: number, params: ModifiedParameters<A>, seed: number, modifiers?: Modifiers): Float64Array;
}
type ModifiedFitControls = ModifierControls &
  ({zero: Exclude<Modifiers['zero'], 'none' | undefined>} | {truncate: [number, number]});
type Held<P> = Partial<{[K in keyof P]: number | null}> & {p0?: number | null; pi?: number | null};
export interface Family<P, A extends number[], C> extends Evaluation<A> {
  vcov(x: Float64Array, fit: Fit<P>, type?: 'sandwich' | 'observed'): Covariance<P>;
  fit(x: Float64Array | IntervalData, held?: Held<P>, control?:
    (C extends Record<string, never> ? Modifiers & {tol?: never; iterlim?: never} : C & Modifiers) | ModifiedFitControls): Fit<P & {p0?: number; pi?: number}>;
  fit(x: IntervalData, held?: Held<P>, control?: ModifierControls): Fit<P & {p0?: number; pi?: number}>;
}
export default function create(options?: Record<string, unknown>): Promise<Record<string, Evaluation> & GeneratedAPI>;
/** Generated family IDs with d/p/q/r coverage. */
export const families: readonly string[];

/** Family IDs whose fit validation and diagnostics use the shared layer. */
export const fitFamilies: readonly string[];
