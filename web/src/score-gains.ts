import type { GameState } from './protocol';

const scoreRows = ['.human-hand', '.bot-hand'];
type RoundBonus = GameState['roundBonus'];

function appendScoreGain(board: HTMLElement, seat: number, text: string, elapsed?: number) {
  const marker = document.createElement('span');
  marker.className = elapsed === undefined ? 'score-gain replay-score-gain' : 'score-gain';
  marker.textContent = ` ${text}`;
  if (elapsed !== undefined) marker.style.animationDelay = `-${elapsed}ms`;
  board.querySelector(`${scoreRows[seat]} strong`)?.append(marker);
}

function scoreGainText(bonus: RoundBonus, seat: number, points: number) {
  if (bonus?.seat !== seat) return `+${points}`;
  const play = points - bonus.points;
  const round = `+${bonus.points} ${bonus.locked ? 'lock' : 'dominoes'}`;
  return play ? `+${play} play · ${round}` : round;
}

export function createScoreGains(board: HTMLElement) {
  const gains = new Map<number, { text: string; shownAt: number; expiresAt: number }>();
  return {
    clear: () => gains.clear(),
    render() {
      const now = performance.now();
      for (const [seat, gain] of gains) {
        if (now < gain.expiresAt) appendScoreGain(board, seat, gain.text, now - gain.shownAt);
      }
    },
    renderReview(state: GameState) {
      for (const [seat, points] of [state.humanPoints, state.botPoints].entries()) {
        if (points > 0) appendScoreGain(board, seat, scoreGainText(state.roundBonus, seat, points));
      }
    },
    remember(increases: number[], bonus: RoundBonus) {
      increases.forEach((points, seat) => {
        if (points <= 0) return;
        const duration = bonus?.seat === seat ? 5000 : 3000;
        const shownAt = performance.now();
        const gain = { text: scoreGainText(bonus, seat, points), shownAt, expiresAt: shownAt + duration };
        gains.set(seat, gain);
        window.setTimeout(() => {
          if (gains.get(seat) !== gain) return;
          gains.delete(seat);
          board.querySelector(`${scoreRows[seat]} .score-gain:not(.replay-score-gain)`)?.remove();
        }, duration);
      });
    },
  };
}
