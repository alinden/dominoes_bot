import type { GameEnding, Settings, TargetScore } from './protocol';

const storageKey = 'bonefish.game-history';
export const strengths = ['jellyfish', 'fast', 'easy', 'full'] as const;
const outcomes = ['wins', 'losses'] as const;
type GameHistory = Record<typeof strengths[number], Record<typeof outcomes[number], number>>;

const emptyHistory = (): GameHistory => ({
  jellyfish: { wins: 0, losses: 0 },
  easy: { wins: 0, losses: 0 },
  fast: { wins: 0, losses: 0 },
  full: { wins: 0, losses: 0 },
});
const histories = new Map<string, GameHistory>();
const keyFor = (target: TargetScore, ending: GameEnding) => ending === 'immediate'
  ? `${storageKey}.${target}.immediate` : target === 150 ? storageKey : `${storageKey}.${target}`;
let storageAvailable = true;

export function readGameHistory(target: TargetScore, ending: GameEnding) {
  const key = keyFor(target, ending);
  const history = histories.get(key) ?? emptyHistory();
  histories.set(key, history);
  if (!storageAvailable) return history;
  try {
    const saved = localStorage.getItem(key);
    if (!saved) return history;
    const data = JSON.parse(saved) as (Partial<GameHistory> & { experimental?: GameHistory['fast'] }) | null;
    for (const strength of strengths) {
      for (const outcome of outcomes) {
        const count = data?.[strength]?.[outcome];
        history[strength][outcome] = typeof count === 'number' && Number.isSafeInteger(count) && count >= 0
          ? count : 0;
      }
    }
    for (const outcome of outcomes) {
      const legacy = data?.experimental?.[outcome];
      if (typeof legacy === 'number' && Number.isSafeInteger(legacy) && legacy >= 0) {
        history.fast[outcome] += legacy;
      }
    }
  } catch {
    // Storage may be unavailable or contain malformed data.
  }
  return history;
}

export function recordGameResult(target: TargetScore, ending: GameEnding, strength: Settings['strength'], won: boolean) {
  const history = readGameHistory(target, ending);
  history[strength][won ? 'wins' : 'losses']++;
  if (!storageAvailable) return;
  try {
    localStorage.setItem(keyFor(target, ending), JSON.stringify(history));
  } catch {
    // Keep the totals for this session when storage is unavailable.
    storageAvailable = false;
  }
}
