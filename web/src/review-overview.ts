import type { GameOverview, OverviewDecision } from './protocol';
import { roundEndFrame } from './protocol';

export function createOverview(panel: HTMLElement, jump: (index: number) => void, opponentName: () => string) {
  const get = <T extends HTMLElement>(id: string) => panel.querySelector<T>(`#${id}`)!;
  const canvas = get<HTMLCanvasElement>('overview-chart');
  const first = get<HTMLButtonElement>('overview-review');
  let overview: GameOverview | undefined;
  const results = new Map<number, OverviewDecision>();
  let displayedMistakes = '';
  let rechecksRemaining = 0;

  function drawChart() {
    if (!overview || !canvas.clientWidth) return;
    const width = canvas.clientWidth;
    const height = canvas.clientHeight;
    const scale = window.devicePixelRatio || 1;
    canvas.width = Math.round(width * scale);
    canvas.height = Math.round(height * scale);
    const ctx = canvas.getContext('2d');
    if (!ctx) return;
    ctx.scale(scale, scale);
    const chartLeft = 34;
    const chartRight = width - 15;
    const top = 12;
    const bottom = height - 25;
    const rounds = overview.rounds;
    const peak = Math.ceil(Math.max(150, ...rounds.flatMap((round) => [round.human, round.bonefish])) / 50) * 50;
    const x = (index: number) => chartLeft + index * (chartRight - chartLeft) / Math.max(1, rounds.length);
    const y = (score: number) => bottom - score * (bottom - top) / peak;
    ctx.font = '11px system-ui';
    ctx.fillStyle = '#a9baab';
    ctx.strokeStyle = '#415448';
    for (let score = 0; score <= peak; score += 50) {
      ctx.fillText(String(score), 3, y(score) + 4);
      ctx.beginPath();
      ctx.moveTo(chartLeft, y(score));
      ctx.lineTo(chartRight, y(score));
      ctx.stroke();
    }
    ctx.textAlign = 'center';
    const labelInterval = Math.max(1, Math.ceil(rounds.length * 22 / (chartRight - chartLeft)));
    for (let round = 0; round <= rounds.length; round += labelInterval) {
      ctx.fillText(String(round), x(round), height - 5);
    }
    const series = [
      { color: '#ffd54f', scores: rounds.map((round) => round.human), dash: [] },
      { color: '#4db6ac', scores: rounds.map((round) => round.bonefish), dash: [5, 3] },
    ];
    for (const [seat, { color, scores, dash }] of series.entries()) {
      const points = [0, ...scores];
      ctx.strokeStyle = ctx.fillStyle = color;
      ctx.lineWidth = 2;
      ctx.setLineDash(dash);
      ctx.beginPath();
      ctx.moveTo(x(0), y(0));
      points.slice(1).forEach((score, index) => ctx.lineTo(x(index + 1), y(score)));
      ctx.stroke();
      points.forEach((score, index) => {
        if (rounds[index - 1]?.outcome === seat) return;
        ctx.beginPath();
        ctx.arc(x(index), y(score), 5, 0, Math.PI * 2);
        ctx.fill();
      });
    }
    // Draw stars after both lines so a star stays visible when scores coincide.
    rounds.forEach((round, index) => {
      if (round.outcome < 0) return;
      const { color, scores } = series[round.outcome];
      ctx.fillStyle = color;
      ctx.beginPath();
      for (let point = 0; point < 10; point++) {
        const angle = point * Math.PI / 5 - Math.PI / 2;
        const radius = point % 2 === 0 ? 9 : 4;
        const px = x(index + 1) + radius * Math.cos(angle);
        const py = y(scores[index]) + radius * Math.sin(angle);
        if (point === 0) ctx.moveTo(px, py);
        else ctx.lineTo(px, py);
      }
      ctx.closePath();
      ctx.fill();
    });
    const occupied: { x: number; y: number }[] = [];
    const scorePoints = rounds.flatMap((round, index) => {
      const scores = Math.abs(y(round.human) - y(round.bonefish)) < 20
        ? [(round.human + round.bonefish) / 2] : [round.human, round.bonefish];
      return scores.map((score) => {
        const point = { x: x(index + 1), y: y(score) };
        occupied.push(point);
        return marker('', describeRound(round, index + 1), roundEndFrame(round.turn), point.x, point.y);
      });
    });
    get('overview-score-points').replaceChildren(...scorePoints);

    let roundIndex = 0;
    const markers = mistakes().sort((a, b) => a.turn - b.turn).map(({ turn, result }) => {
      while (roundIndex < rounds.length - 1 && turn > rounds[roundIndex].turn) roundIndex++;
      const start = roundIndex === 0 ? -1 : rounds[roundIndex - 1].turn;
      const end = rounds[roundIndex].turn;
      const fraction = (turn - start) / (end - start);
      const left = x(roundIndex + fraction);
      const previousScore = rounds[roundIndex - 1]?.human ?? 0;
      const anchor = y(previousScore + fraction * (rounds[roundIndex].human - previousScore));
      // Keep a crowded marker tied to the line with a short stem.
      const candidates = [0, -30, 30, -60, 60, -90, 90].map((offset) =>
        Math.max(13, Math.min(height - 34, anchor + offset)));
      const top = candidates.find((candidate) => occupied.every((point) =>
        Math.hypot(left - point.x, candidate - point.y) >= 30)) ?? candidates[0];
      occupied.push({ x: left, y: top });
      const { symbol, label, blunder } = mistakeStyle(result);
      if (top !== anchor) {
        ctx.strokeStyle = blunder ? '#E57373' : '#FFB74D';
        ctx.lineWidth = 1;
        ctx.setLineDash([]);
        ctx.beginPath();
        ctx.moveTo(left, anchor);
        ctx.lineTo(left, top);
        ctx.stroke();
      }
      const button = marker(symbol, `${label} on turn ${turn + 1}`, turn, left, top);
      button.classList.toggle('blunder', blunder);
      return button;
    });
    get('overview-mistake-markers').replaceChildren(...markers);
  }

  const describeRound = (round: GameOverview['rounds'][number], index: number) => {
    const outcome = round.outcome === 0 ? 'You got dominoes'
      : round.outcome === 1 ? `${opponentName()} got dominoes`
      : round.outcome === -2 ? 'Winning score reached' : 'Locked round';
    return `Round ${index} · You ${round.human} / ${opponentName()} ${round.bonefish} · ${outcome}`;
  };
  new ResizeObserver(drawChart).observe(canvas);

  function link(label: string, turn: number) {
    const button = document.createElement('button');
    button.type = 'button';
    button.textContent = label;
    button.onclick = () => jump(turn);
    return button;
  }

  function marker(text: string, label: string, turn: number, x: number, y: number) {
    const button = link(label, turn);
    button.textContent = text;
    button.title = label;
    button.setAttribute('aria-label', label);
    button.style.left = `${x}px`;
    button.style.top = `${y}px`;
    return button;
  }

  function mistakes() {
    return [...results.values()].filter(({ result }) => result === 'mistake' || result === 'blunder');
  }

  function mistakeStyle(result: OverviewDecision['result']) {
    const blunder = result === 'blunder';
    return { blunder, symbol: blunder ? '??' : '?', label: blunder ? 'Blunder' : 'Mistake' };
  }

  function renderDecisions(error?: string) {
    if (!overview) return;
    const count = (result: OverviewDecision['result']) =>
      [...results.values()].filter((item) => item.result === result).length;
    const stats = [
      ['Best', count('best')],
      ['Good', count('reasonable')],
      ['Mistake', count('mistake')],
      ['Blunder', count('blunder')],
      ['Uncertain', count('uncertain')],
    ] as const;
    const progress = `${results.size} of ${overview.decisions.length} decisions analyzed`;
    get('overview-progress').textContent = error ?? (rechecksRemaining
      ? `${progress} · Rechecking ${rechecksRemaining} uncertain` : progress);
    get('overview-stats').replaceChildren(...stats.flatMap(([label, number]) => {
      if (label === 'Uncertain' && number === 0) return [];
      const term = document.createElement('dt');
      const value = document.createElement('dd');
      term.textContent = label;
      value.textContent = String(number);
      return [term, value];
    }));
    const flagged = mistakes().sort((a, b) => a.turn - b.turn);
    get('overview-mistakes').hidden = !flagged.length;
    get('overview-mistake-links').replaceChildren(...flagged.map(({ turn, result }) => {
      const { symbol, label, blunder } = mistakeStyle(result);
      const button = link(`Turn ${turn + 1} · `, turn);
      button.setAttribute('aria-label', `Turn ${turn + 1} · ${label}`);
      const mark = document.createElement('span');
      mark.className = blunder ? 'mistake-symbol blunder' : 'mistake-symbol';
      mark.textContent = symbol;
      button.append(mark);
      return button;
    }));
    const markerTurns = flagged.map(({ turn, result }) => `${turn}-${result}`).join(',');
    if (markerTurns !== displayedMistakes) {
      displayedMistakes = markerTurns;
      drawChart();
    }
  }

  return {
    loading(message: string) {
      get('overview-content').hidden = true;
      first.disabled = true;
      get('overview-loading').textContent = message;
    },
    load(data: GameOverview) {
      overview = data;
      results.clear();
      displayedMistakes = '';
      rechecksRemaining = 0;
      get('overview-content').hidden = false;
      get('overview-loading').textContent = '';
      const count = (outcome: number) => data.rounds.filter((round) => round.outcome === outcome).length;
      get('overview-rounds').textContent =
        `You got dominoes ${count(0)} · ${opponentName()} got dominoes ${count(1)} · Locked rounds ${count(-1)}`;
      first.disabled = data.count === 0;
      first.textContent = data.decisions.length ? 'Review first decision' : 'Review first turn';
      first.onclick = () => jump(data.decisions[0] ?? 0);
      drawChart();
      renderDecisions();
    },
    score(decision: OverviewDecision) {
      results.set(decision.turn, decision);
      renderDecisions();
    },
    rechecking(remaining: number) {
      rechecksRemaining = remaining;
      renderDecisions();
    },
    error(message: string) {
      rechecksRemaining = 0;
      renderDecisions(message);
    },
  };
}
