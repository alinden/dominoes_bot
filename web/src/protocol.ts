export type TargetScore = 150 | 200 | 250;
export type GameEnding = 'finish-round' | 'immediate';

export interface Settings {
  target: TargetScore;
  ending: GameEnding;
  strength: 'fast' | 'jellyfish';
  bestOf: number;
}

export type Action = [tile: number, direction: number];

// Round-end frames follow the action with this turn index.
export const roundEndFrame = (turn: number) => -turn - 1;

export interface BoardPosition {
  spinner: number;
  lastPlayed: number;
  chains: [number, number][][];
}

export interface GameState extends BoardPosition {
  target: TargetScore;
  ending: GameEnding;
  phase: number;
  active: number;
  winner: number;
  pendingInference: boolean;
  inferenceTimedOut: boolean;
  roundEnded: boolean;
  notice: string;
  humanScore: number;
  botScore: number;
  humanPoints: number;
  botPoints: number;
  roundBonus: { seat: number; points: number; locked: boolean } | null;
  humanHand: number[];
  botHand: number[];
  boneyard: number;
  actions: Action[];
  boardMoves: Action[];
}

export interface ReviewState {
  state: GameState;
  count: number;
  decisions: number[];
  depth: number;
  canDeepen: boolean;
  inferredMoves?: number;
  settled: boolean;
  actor: number;
  ranked: boolean;
  done: boolean;
  played: Action;
  moves: { action: Action; played: boolean; weaker: boolean; winChance?: number }[];
  judgment?: Omit<OverviewDecision, 'turn'>;
}

export interface GameOverview {
  count: number;
  decisions: number[];
  rounds: { turn: number; human: number; bonefish: number; outcome: number }[];
}

export interface OverviewDecision {
  turn: number;
  result: 'best' | 'reasonable' | 'mistake' | 'blunder' | 'uncertain';
  gap: number;
}

export interface OpeningAnalysis {
  frames: (BoardPosition | null)[];
  active: number;
  scores: [number, number];
  placements: Action[];
  canDraw: boolean;
  drawTiles: number[];
  depth: number;
  canDeepen: boolean;
  inferredMoves?: number;
  moves: { tile: number; direction: number; winChance: number }[];
}

export interface PuzzleLine {
  steps: { actor: number; action: Action; points: number }[];
  scores: [number, number];
  outcome: string;
  bonus: number;
  win: number;
}

export type Request =
  | { type: 'start'; engineUrl: string; settings: Settings; seed: number; debug: boolean }
  | ({ type: 'analyze-position'; engineUrl: string; scores: [number, number]; hand: number[];
        history: Action[]; opener: number; mode: 0 | 1 | 2; comparisonDepth: number }
      & Pick<Settings, 'target' | 'ending'>)
  | { type: 'puzzle-mistake'; engineUrl: string; replay: string; action: Action }
  | { type: 'advance' }
  | { type: 'review' | 'review-step'; index: number }
  | { type: 'review-deep'; index: number; engineUrl: string; history: string }
  | { type: 'overview' }
  | { type: 'overview-scan'; engineUrl: string; history: string; decisions: number[] }
  | { type: 'play'; action: Action };

export type Reply =
  | { state: GameState; accepted: boolean; action: Request['type'] }
  | { opening: OpeningAnalysis; progress?: true }
  | { review: ReviewState; index: number; history?: string }
  | { overview: GameOverview; history: string }
  | { overviewRechecksRemaining: number }
  | { puzzleComparison: { played: PuzzleLine; best: PuzzleLine } }
  | { error: string };
