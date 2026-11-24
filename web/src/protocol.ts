export interface Settings {
  strength: 'fast' | 'full';
  bestOf: number;
}

export type Action = [tile: number, direction: number];

export interface GameState {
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
  humanHand: number[];
  botHand: number[];
  boneyard: number;
  spinner: number;
  lastPlayed: number;
  chains: [number, number][][];
  actions: Action[];
  boardMoves: Action[];
}

export interface ReviewState {
  state: GameState;
  count: number;
  decisions: number[];
  depth: number;
  canDeepen: boolean;
  settled: boolean;
  actor: number;
  ranked: boolean;
  done: boolean;
  played: Action;
  moves: { action: Action; played: boolean; weaker: boolean }[];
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

export type Request =
  | { type: 'start'; engineUrl: string; settings: Settings; seed: number; debug: boolean }
  | { type: 'advance' }
  | { type: 'review' | 'review-step'; index: number }
  | { type: 'review-deep'; index: number; engineUrl: string; history: string }
  | { type: 'overview' }
  | { type: 'overview-scan'; engineUrl: string; history: string; decisions: number[] }
  | { type: 'play'; action: Action };

export type Reply =
  | { state: GameState; accepted: boolean; action: Request['type'] }
  | { review: ReviewState; index: number; history?: string }
  | { overview: GameOverview; history: string }
  | { error: string };
