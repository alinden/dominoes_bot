const scale = 173.7178;
const dayMs = 86_400_000;
const tau = 0.5;
const epsilon = 0.000001;

export const initialRating = { rating: 1500, deviation: 350, volatility: 0.06 };

export function withInactivity(player, now) {
  if (!player.last_attempt) return player;
  const days = Math.max(0, (now - new Date(player.last_attempt)) / dayMs);
  // The update itself adds one period. Only add extra periods for inactivity.
  const idle = Math.max(0, days - 1);
  const deviation = Math.min(350, Math.hypot(player.deviation, scale * player.volatility * Math.sqrt(idle)));
  return { ...player, deviation };
}

export function displayRating(player) {
  return {
    rating: Math.round(player.rating),
    deviation: Math.round(player.deviation),
    provisional: player.deviation >= 120,
  };
}

export function updateRating(player, results) {
  const mu = (player.rating - 1500) / scale;
  const phi = player.deviation / scale;
  let information = 0;
  let surprise = 0;
  for (const { opponent, score } of results) {
    const opponentPhi = opponent.deviation / scale;
    const g = 1 / Math.sqrt(1 + 3 * opponentPhi ** 2 / Math.PI ** 2);
    const expected = 1 / (1 + Math.exp(-g * (player.rating - opponent.rating) / scale));
    information += g ** 2 * expected * (1 - expected);
    surprise += g * (score - expected);
  }
  const variance = 1 / information;
  const delta = variance * surprise;
  const a = Math.log(player.volatility ** 2);
  const f = (x) => {
    const exp = Math.exp(x);
    const denominator = phi ** 2 + variance + exp;
    return exp * (delta ** 2 - denominator) / (2 * denominator ** 2) - (x - a) / tau ** 2;
  };
  let left = a;
  let right = Math.log(delta ** 2 - phi ** 2 - variance);
  if (!Number.isFinite(right)) {
    let k = 1;
    while (f(a - k * tau) < 0) k += 1;
    right = a - k * tau;
  }
  let fl = f(left);
  let fr = f(right);
  while (Math.abs(right - left) > epsilon) {
    const next = left + (left - right) * fl / (fr - fl);
    const fn = f(next);
    if (fn * fr <= 0) {
      left = right;
      fl = fr;
    } else fl /= 2;
    right = next;
    fr = fn;
  }
  const volatility = Math.exp(left / 2);
  const prior = Math.hypot(phi, volatility);
  const nextPhi = 1 / Math.sqrt(1 / prior ** 2 + information);
  return {
    rating: 1500 + scale * (mu + nextPhi ** 2 * surprise),
    deviation: Math.min(350, scale * nextPhi),
    volatility,
  };
}
