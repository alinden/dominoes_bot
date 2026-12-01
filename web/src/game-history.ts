import type { Settings } from './protocol';

const storageKey = 'bonefish.game-history';
export const strengths = ['easy', 'fast', 'full'] as const;
const outcomes = ['wins', 'losses'] as const;
type GameHistory = Record<Settings['strength'], Record<typeof outcomes[number], number>>;

const history: GameHistory = {
  easy: { wins: 0, losses: 0 },
  fast: { wins: 0, losses: 0 },
  full: { wins: 0, losses: 0 },
};
let storageAvailable = true;

export function readGameHistory() {
  if (!storageAvailable) return history;
  try {
    const saved = localStorage.getItem(storageKey);
    if (!saved) return history;
    const data = JSON.parse(saved) as Partial<GameHistory> | null;
    for (const strength of strengths) {
      for (const outcome of outcomes) {
        const count = data?.[strength]?.[outcome];
        history[strength][outcome] = typeof count === 'number' && Number.isSafeInteger(count) && count >= 0
          ? count : 0;
      }
    }
  } catch {
    // Storage may be unavailable or contain malformed data.
  }
  return history;
}

export function recordGameResult(strength: Settings['strength'], won: boolean) {
  readGameHistory()[strength][won ? 'wins' : 'losses']++;
  if (!storageAvailable) return;
  try {
    localStorage.setItem(storageKey, JSON.stringify(history));
  } catch {
    // Keep the totals for this session when storage is unavailable.
    storageAvailable = false;
  }
}
