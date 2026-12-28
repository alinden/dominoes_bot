import './style.css';
import { previewBoardMove, renderBoard, renderBoardSnapshot } from './board-view';
import { createBoardDrag } from './board-drag';
import { createOverview } from './review-overview';
import { readGameHistory, recordGameResult, strengths } from './game-history';
import type { Action, GameState, Reply, Request, ReviewState, Settings } from './protocol';
import { roundEndFrame } from './protocol';
import { createPositionAnalysis } from './position-analysis';
import { createTactics } from './tactics';

const get = <T extends HTMLElement>(id: string) => document.getElementById(id) as T;
const boardView = get('board-view');
const setBoardMoves = createBoardDrag(boardView, submitAction);
const notice = get<HTMLPreElement>('notice');
const status = get('status');
const forcedAction = document.createElement('button');
forcedAction.type = 'button';
forcedAction.className = 'forced-action';
const dialog = get<HTMLDialogElement>('settings');
const settingsForm = get<HTMLFormElement>('settings-form');
const strengthInput = settingsForm.elements.namedItem('strength') as RadioNodeList;
const targetInput = settingsForm.elements.namedItem('target') as RadioNodeList;
const endingInput = settingsForm.elements.namedItem('ending') as RadioNodeList;
const bestOfInput = settingsForm.elements.namedItem('bestOf') as RadioNodeList;
const next = get<HTMLButtonElement>('next-game');
const newSeries = get<HTMLButtonElement>('new-series');
const reviewButton = document.createElement('button');
reviewButton.type = 'button';
reviewButton.textContent = 'Analyze game';
reviewButton.className = 'forced-action';
const reviewPanel = get('review-panel');
const reviewStatus = get('review-status');
const reviewPrevious = get<HTMLButtonElement>('review-previous');
const reviewNext = get<HTMLButtonElement>('review-next');
const previousDecision = get<HTMLButtonElement>('review-previous-decision');
const nextDecision = get<HTMLButtonElement>('review-next-decision');
const previousRound = get<HTMLButtonElement>('review-previous-round');
const nextRound = get<HTMLButtonElement>('review-next-round');
const previousMistake = get<HTMLButtonElement>('review-previous-mistake');
const nextMistake = get<HTMLButtonElement>('review-next-mistake');
const deepenButton = get<HTMLButtonElement>('review-deepen');
const overviewPanel = get('review-overview');
const overview = createOverview(overviewPanel, openReplayTurn, opponentName);

const engineUrl = new URL(`${import.meta.env.BASE_URL}engine/dominoes.mjs`, document.baseURI).href;
const localHosts = ['localhost', '127.0.0.1', '[::1]'];
const debug = localHosts.includes(window.location.hostname)
  && new URLSearchParams(window.location.search).get('debug') === '1';
let settings: Settings;
let worker: Worker;
let timer: number | undefined;
let state: GameState | undefined;
let wins = [0, 0];
let game = 1;
let gameRecorded = false;
let hasPlayed = false;
let pendingPlacement = false;
const scoreRows = ['.human-hand', '.bot-hand'];
const scoreGains = new Map<number, { text: string; shownAt: number; expiresAt: number }>();
let busy = true;
let reviewIndex: number | undefined;
let renderedReviewIndex: number | undefined;
let reviewCount = 0;
let roundEndingTurns = new Map<number, number>();
let decisionTurns: number[] = [];
let reviewPending = false;
let deepWorker: Worker | undefined;
let reviewHistory: string | undefined;
let currentReview: ReviewState | undefined;
let overviewWorker: Worker | undefined;
let overviewPending = false;
let overviewLoaded = false;
const reviewedDecisions = new Map<number, ReviewState>();

function seriesComplete() {
  return wins.some((count) => count > settings.bestOf / 2);
}

function send(message: Request) {
  busy = true;
  updateControls();
  worker.postMessage(message);
}

function hasUnfinishedGame() {
  return hasPlayed && state !== undefined && state.winner < 0;
}

function confirmLeaving(event: BeforeUnloadEvent) {
  event.preventDefault();
  event.returnValue = true;
}

function updateControls() {
  if (hasUnfinishedGame()) window.addEventListener('beforeunload', confirmLeaving);
  else window.removeEventListener('beforeunload', confirmLeaving);
  const disabled = busy || reviewIndex !== undefined;
  const actions = disabled ? [] : state?.actions ?? [];
  const action = actions.length === 1 ? actions[0] : undefined;
  if (action && (action[1] === 4 || action[1] === 5)) {
    forcedAction.textContent = action[1] === 4 ? 'Draw' : 'Pass';
    forcedAction.onclick = () => submitAction(action);
    boardView.querySelector('.human-hand')?.append(forcedAction);
  } else {
    forcedAction.remove();
  }
  setBoardMoves(disabled ? [] : state?.boardMoves ?? []);
}

const opponentLabels = { fast: 'Bonefish', jellyfish: 'Jellyfish' };

function opponentName() {
  return settings.strength === 'jellyfish' ? 'Jellyfish' : 'Bonefish';
}

function render(position: GameState, review = false) {
  get('series').textContent = `Best of ${settings.bestOf} · Game ${game} · You ${wins[0]} / ${opponentName()} ${wins[1]}`;
  const strength = opponentLabels[settings.strength];
  const ending = position.ending === 'immediate' ? 'Standard' : 'Finish Round';
  get('model-label').textContent = `${strength} · Play to ${position.target} · ${ending}`;
  boardView.classList.toggle('round-ended', position.roundEnded);
  renderBoard(boardView, position, review, opponentName());
  get('opponent-score-legend').textContent = opponentName();
  if (review) {
    for (const [seat, points] of [position.humanPoints, position.botPoints].entries()) {
      if (points > 0) appendScoreGain(seat, scoreGainText(position, seat, points));
    }
  } else if (overviewPanel.hidden) renderScoreGains();
  notice.textContent = position.notice;
}

function appendScoreGain(seat: number, text: string, elapsed?: number) {
  const marker = document.createElement('span');
  marker.className = elapsed === undefined ? 'score-gain replay-score-gain' : 'score-gain';
  marker.textContent = ` ${text}`;
  if (elapsed !== undefined) marker.style.animationDelay = `-${elapsed}ms`;
  boardView.querySelector(`${scoreRows[seat]} strong`)?.append(marker);
}

function renderScoreGains() {
  const now = performance.now();
  for (const [seat, gain] of scoreGains) {
    if (now < gain.expiresAt) appendScoreGain(seat, gain.text, now - gain.shownAt);
  }
}

function scoreGainText(position: GameState, seat: number, points: number) {
  const bonus = position.roundBonus;
  if (bonus?.seat !== seat) return `+${points}`;
  const play = points - bonus.points;
  const round = `+${bonus.points} ${bonus.locked ? 'lock' : 'dominoes'}`;
  return play ? `+${play} play · ${round}` : round;
}

function rememberScoreGains(previous: GameState | undefined, next: GameState) {
  const increases = [next.humanScore - (previous?.humanScore ?? 0), next.botScore - (previous?.botScore ?? 0)];
  increases.forEach((points, seat) => {
    if (points <= 0) return;
    const text = scoreGainText(next, seat, points);
    const duration = next.roundBonus?.seat === seat ? 5000 : 3000;
    const shownAt = performance.now();
    const gain = { text, shownAt, expiresAt: shownAt + duration };
    scoreGains.set(seat, gain);
    window.setTimeout(() => {
      if (scoreGains.get(seat) !== gain) return;
      scoreGains.delete(seat);
      boardView.querySelector(`${scoreRows[seat]} .score-gain:not(.replay-score-gain)`)?.remove();
    }, duration);
  });
}

function queueAdvance(message: string, delay: number) {
  status.textContent = message;
  busy = true;
  timer = window.setTimeout(() => send({ type: 'advance' }), delay);
}

function showResult() {
  if (!state) return;
  const complete = seriesComplete();
  status.textContent = complete
    ? state.winner === 0 ? 'You win the series.' : `${opponentName()} wins the series.`
    : state.winner === 0 ? 'You win this game.' : `${opponentName()} wins this game.`;
  next.hidden = complete;
  newSeries.hidden = !complete;
  boardView.querySelector('.human-hand')?.append(reviewButton);
}

function describeAction([tile, direction]: Action, position: GameState) {
  if (direction === 4) return 'Draw';
  if (direction === 5) return 'Pass';
  if (direction === 6) return 'Redeal';
  let high = 0;
  while (tile > high) tile -= ++high;
  const end = position.chains.some((chain) => chain.length) || position.spinner >= 0
    ? ` · ${['left', 'right', 'up', 'down'][direction]}` : '';
  return `[${high},${tile}]${end}`;
}

function requestReview(type: 'review' | 'review-step') {
  if (reviewPending || reviewIndex === undefined) return;
  reviewPending = true;
  worker.postMessage({ type, index: reviewIndex } satisfies Request);
}

function adjacentReview(frame: number, direction: -1 | 1) {
  if (frame < 0) {
    const turn = roundEndFrame(frame);
    const target = direction === -1 ? turn : turn + 1;
    return target < reviewCount ? target : undefined;
  }
  if (direction === 1 && roundEndingTurns.has(frame)) return roundEndFrame(frame);
  const turn = frame + direction;
  if (turn < 0 || turn >= reviewCount) return undefined;
  return direction === -1 && roundEndingTurns.has(turn) ? roundEndFrame(turn) : turn;
}

function adjacentDecision(frame: number, direction: -1 | 1) {
  return adjacentRecordedTurn(decisionTurns, frame, direction);
}

function adjacentRecordedTurn(turns: number[], frame: number, direction: -1 | 1) {
  const turn = frame < 0 ? roundEndFrame(frame) : frame;
  return direction === 1 ? turns.find((index) => index > turn)
    : turns.filter((index) => index < turn || (frame < 0 && index === turn)).at(-1);
}

function adjacentRound(frame: number, direction: -1 | 1) {
  const starts = [0, ...Array.from(roundEndingTurns.keys(), (turn) => turn + 1)]
    .filter((turn) => turn < reviewCount);
  return adjacentRecordedTurn(starts, frame, direction);
}

function adjacentMistake(frame: number, direction: -1 | 1) {
  const flagged = Array.from(reviewedDecisions.entries())
    .filter(([, review]) => review.judgment?.result === 'mistake' || review.judgment?.result === 'blunder')
    .map(([turn]) => turn).sort((a, b) => a - b);
  return adjacentRecordedTurn(flagged, frame, direction);
}

function updateReviewNavigation(frame: number) {
  reviewPrevious.disabled = adjacentReview(frame, -1) === undefined;
  reviewNext.disabled = adjacentReview(frame, 1) === undefined;
  previousDecision.disabled = adjacentDecision(frame, -1) === undefined;
  nextDecision.disabled = adjacentDecision(frame, 1) === undefined;
  previousRound.disabled = adjacentRound(frame, -1) === undefined;
  nextRound.disabled = adjacentRound(frame, 1) === undefined;
  previousMistake.disabled = adjacentMistake(frame, -1) === undefined;
  nextMistake.disabled = adjacentMistake(frame, 1) === undefined;
  get('review-position').textContent = frame < 0
    ? `End of round ${roundEndingTurns.get(roundEndFrame(frame))}`
    : `Turn ${frame + 1}`;
  const judgment = frame < 0 ? undefined : currentReview?.judgment ?? reviewedDecisions.get(frame)?.judgment;
  const labels = { best: 'Best', reasonable: 'Good', mistake: 'Mistake', blunder: 'Blunder', uncertain: 'Uncertain' };
  get('review-classification').textContent = judgment ? labels[judgment.result] : '';
}

function selectReview(index: number) {
  resetDeepReview();
  reviewIndex = index;
  updateReviewNavigation(index);
  previewBoardMove(boardView);
  get('review-description').textContent = 'Loading turn…';
  get('review-moves').replaceChildren();
  reviewStatus.textContent = '';
  requestReview('review');
}

function renderReview(position: ReviewState, index: number) {
  currentReview = position;
  const { state: board, moves, actor, depth, done, played, ranked } = position;
  reviewCount = position.count;
  decisionTurns = position.decisions;
  updateReviewNavigation(index);
  if (renderedReviewIndex !== index) {
    render(board, true);
    renderedReviewIndex = index;
  }
  const description = get('review-description');
  if (board.roundEnded) {
    description.textContent = played[1] === 5 ? 'Locked round.'
      : actor === 0 ? 'You got dominoes.' : `${opponentName()} got dominoes.`;
  } else if (actor < 0) description.textContent = 'Nobody had a double. Redeal.';
  else if (!moves.length) {
    const name = actor === 0 ? 'You' : opponentName();
    const action = played[1] === 4 ? 'drew' : played[1] === 5 ? 'passed' : `played ${describeAction(played, board)}`;
    description.textContent = `${name} ${action}${board.phase === 1 ? ' to start the round (forced)' : ''}.`;
  } else if (moves.length === 1) description.textContent = 'Forced move';
  else if (!ranked) {
    description.textContent = !done ? 'Analyzing your options…'
      : depth ? 'Still uncertain' : 'Analysis unavailable';
  } else {
    const reasonable = moves.filter((move) => !move.weaker).length;
    description.textContent = reasonable === 1 ? 'Clear best choice' : 'Close call';
  }
  const list = get('review-moves');
  const focused = list.querySelector<HTMLButtonElement>('button:focus')?.dataset.move;
  list.replaceChildren(...moves.map((move, index) => {
    const line = document.createElement('li');
    const label = describeAction(move.action, board);
    const text = move.action[0] >= 0 ? document.createElement('button') : document.createElement('span');
    text.textContent = label;
    line.append(text);
    if (text instanceof HTMLButtonElement) {
      text.type = 'button';
      text.dataset.move = move.action.join(',');
      text.onpointerenter = text.onfocus = text.onclick = () => previewBoardMove(boardView, move.action);
      text.onpointerleave = () => {
        if (!text.matches(':focus-visible')) previewBoardMove(boardView);
      };
      text.onblur = () => previewBoardMove(boardView);
    }
    if (typeof move.winChance === 'number') {
      const chance = document.createElement('span');
      chance.className = 'review-win-chance';
      chance.textContent = `${(100 * move.winChance).toFixed(1)}%`;
      chance.title = 'Estimated game win chance';
      chance.setAttribute('aria-label', `${chance.textContent} estimated chance to win the game`);
      line.append(chance);
    }
    if (move.played) {
      const marker = document.createElement('strong');
      marker.textContent = ' · You played';
      line.append(marker);
    }
    if (move.weaker && !moves[index - 1]?.weaker) line.classList.add('review-divider');
    return line;
  }));
  const active = Array.from(list.querySelectorAll<HTMLButtonElement>('button')).find((button) =>
    focused && button.dataset.move === focused);
  if (active) active.focus({ preventScroll: true });
  else {
    const hovered = list.querySelector<HTMLButtonElement>('button:hover')?.dataset.move;
    previewBoardMove(boardView, moves.find((move) => move.action.join(',') === hovered)?.action);
  }
  deepenButton.hidden = !position.done || !position.canDeepen || !reviewHistory;
  reviewStatus.textContent = moves.length > 1 && depth > 0
    ? position.settled ? 'Depth: end of round'
      : `Depth: ${depth}${done ? '' : ' · Analyzing…'}` : '';
  if (position.inferredMoves) reviewStatus.textContent += ' · With hand inference';
}

function stopDeepReview() {
  deepWorker?.terminate();
  deepWorker = undefined;
  deepenButton.textContent = 'Continue analyzing';
}

function resetDeepReview() {
  stopDeepReview();
  reviewHistory = undefined;
  currentReview = undefined;
  deepenButton.hidden = true;
}

function closeReview() {
  resetDeepReview();
  reviewIndex = undefined;
  renderedReviewIndex = undefined;
  reviewPanel.hidden = true;
  overviewPanel.hidden = true;
  notice.hidden = false;
  status.hidden = false;
  if (state && state.winner >= 0) {
    render(state);
    showResult();
  }
  updateControls();
}

function openReplayTurn(index: number) {
  overviewPanel.hidden = true;
  reviewPanel.hidden = false;
  selectReview(index);
  updateControls();
}

function openOverview() {
  resetDeepReview();
  reviewIndex = renderedReviewIndex = undefined;
  newSeries.hidden = next.hidden = notice.hidden = status.hidden = true;
  reviewPanel.hidden = true;
  overviewPanel.hidden = false;
  if (state) render(state);
  updateControls();
  if (!overviewLoaded && !overviewPending) {
    overview.loading('Loading game overview…');
    overviewPending = true;
    worker.postMessage({ type: 'overview' } satisfies Request);
  }
}

function scanOverview(history: string, decisions: number[]) {
  if (!decisions.length) return;
  const scan = new Worker(new URL('./engine.worker.ts', import.meta.url), { type: 'module' });
  overviewWorker = scan;
  const stop = (message?: string) => {
    if (overviewWorker !== scan) return;
    scan.terminate();
    overviewWorker = undefined;
    if (message) overview.error(message);
  };
  scan.onerror = () => stop('Could not start decision analysis.');
  scan.onmessage = ({ data }: MessageEvent<Reply>) => {
    if (overviewWorker !== scan) return;
    if ('error' in data) stop(data.error);
    else if ('overviewRechecksRemaining' in data) {
      overview.rechecking(data.overviewRechecksRemaining);
      if (data.overviewRechecksRemaining === 0) stop();
    }
    else if ('review' in data) {
      recordDecision(data.index, data.review);
      if (reviewIndex === data.index && currentReview?.done && !deepWorker) {
        renderReview(withRecordedDecision(data.index, currentReview), data.index);
      }
    }
  };
  scan.postMessage({ type: 'overview-scan', engineUrl, history, decisions } satisfies Request);
}

function withRecordedDecision(index: number, position: ReviewState): ReviewState {
  const cached = reviewedDecisions.get(index);
  if (!cached || position.settled || (!cached.settled && cached.depth <= position.depth)) return position;
  return { ...cached, count: position.count, decisions: position.decisions };
}

function recordDecision(index: number, review: ReviewState) {
  if (!review.judgment) return;
  const best = withRecordedDecision(index, review);
  reviewedDecisions.set(index, best);
  if (best.judgment) overview.score({ turn: index, ...best.judgment });
  if (reviewIndex !== undefined) updateReviewNavigation(reviewIndex);
}

function receive(reply: Reply) {
  if ('opening' in reply) return;
  if ('overviewRechecksRemaining' in reply) return;
  if ('overview' in reply) {
    overviewPending = false;
    overviewLoaded = true;
    reviewCount = reply.overview.count;
    roundEndingTurns = new Map(reply.overview.rounds.map((round, index) => [round.turn, index + 1]));
    decisionTurns = reply.overview.decisions;
    overview.load(reply.overview);
    scanOverview(reply.history, decisionTurns);
    return;
  }
  if ('error' in reply && overviewPending) {
    overviewPending = false;
    overview.loading(reply.error);
    return;
  }
  if (reviewPending) {
    reviewPending = false;
    if (reviewIndex === undefined) return;
    if ('error' in reply) {
      reviewStatus.textContent = `Review error: ${reply.error}`;
      return;
    }
    if ('review' in reply) {
      if (reply.index !== reviewIndex) requestReview('review');
      else {
        reviewHistory = reply.history;
        if (reply.review.done) recordDecision(reply.index, reply.review);
        renderReview(reply.review.done ? withRecordedDecision(reply.index, reply.review) : reply.review,
          reply.index);
        if (!reply.review.done) requestReview('review-step');
      }
      return;
    }
  }
  if ('review' in reply) return;
  busy = false;
  if ('error' in reply) {
    status.textContent = `Engine error: ${reply.error}`;
    state = undefined;
    updateControls();
    return;
  }
  if (reply.action === 'play') {
    if (reply.accepted && pendingPlacement) scoreGains.clear();
    pendingPlacement = false;
  }
  rememberScoreGains(state, reply.state);
  state = reply.state;
  if (state.winner >= 0 && !state.pendingInference && !gameRecorded) {
    gameRecorded = true;
    wins[state.winner]++;
    recordGameResult(state.target, state.ending, settings.strength, state.winner === 0);
  }
  render(state);

  if (!reply.accepted) status.textContent = 'Illegal action.';
  else if (state.pendingInference) queueAdvance('Thinking...', 0);
  else if (state.winner >= 0) {
    showResult();
  } else if (state.phase === 0) queueAdvance('Dealing the next round…', state.roundEnded ? 5000 : 950);
  else if (state.phase === 1) queueAdvance('First turn, playing the highest double…', 1500);
  else if (state.active === 1) {
    queueAdvance('Thinking...', 0);
  }
  else status.textContent = 'Your turn.';
  updateControls();
}

function startGame() {
  window.clearTimeout(timer);
  worker?.terminate();
  worker = new Worker(new URL('./engine.worker.ts', import.meta.url), { type: 'module' });
  worker.onmessage = ({ data }: MessageEvent<Reply>) => receive(data);
  worker.onerror = () => receive({ error: 'The browser worker could not start.' });
  state = undefined;
  gameRecorded = false;
  hasPlayed = false;
  pendingPlacement = false;
  scoreGains.clear();
  reviewPending = false;
  overviewPending = overviewLoaded = false;
  overviewWorker?.terminate();
  overviewWorker = undefined;
  reviewedDecisions.clear();
  reviewCount = 0;
  roundEndingTurns.clear();
  decisionTurns = [];
  closeReview();
  boardView.replaceChildren();
  notice.textContent = '';
  newSeries.hidden = next.hidden = true;
  status.textContent = 'Loading...';
  send({ type: 'start', settings, engineUrl, debug, seed: crypto.getRandomValues(new Uint32Array(1))[0] });
}

function submitAction(action: Action) {
  if (busy || reviewIndex !== undefined) return;
  hasPlayed = true;
  pendingPlacement = action[1] < 4;
  send({ type: 'play', action });
}

function readSettings(): Settings {
  return {
    strength: endingInput.value === 'immediate' && strengthInput.value === 'jellyfish' ? 'jellyfish' : 'fast',
    bestOf: Number(bestOfInput.value),
    target: targetInput.value === '250' ? 250 : targetInput.value === '200' ? 200 : 150,
    ending: endingInput.value === 'immediate' ? 'immediate' : 'finish-round',
  };
}

const settingsStorageKey = 'bonefish.settings';

function loadSettings(): Settings {
  const defaults = readSettings();
  try {
    const saved = JSON.parse(localStorage.getItem(settingsStorageKey) ?? 'null') as Partial<Settings> | null;
    const ending = saved?.ending === 'immediate' || saved?.ending === 'finish-round' ? saved.ending : defaults.ending;
    return {
      target: saved?.target === 150 || saved?.target === 200 || saved?.target === 250 ? saved.target : defaults.target,
      ending,
      strength: ending === 'immediate' && saved?.strength === 'jellyfish' ? 'jellyfish' : 'fast',
      bestOf: saved?.bestOf === 1 || saved?.bestOf === 3 || saved?.bestOf === 5 ? saved.bestOf : defaults.bestOf,
    };
  } catch {
    return defaults;
  }
}

const menu = get<HTMLDetailsElement>('site-menu');
const menuToggle = menu.querySelector('summary')!;
const historyDialog = get<HTMLDialogElement>('history');
const helpDialog = get<HTMLDialogElement>('help');
const homePage = get('home-page');
const gamePage = get('game-page');
const positionPage = get('position-analysis');
const positionAnalysis = createPositionAnalysis(positionPage, engineUrl);
const tacticsPage = get('tactics-page');
const tactics = createTactics(tacticsPage);
function showPage() {
  const [page, query] = location.hash.slice(1).split('?');
  const playing = page === 'play';
  const analyzing = page === 'analysis';
  const solving = page === 'puzzles' || page === 'tactics';
  homePage.hidden = playing || analyzing || solving;
  gamePage.hidden = !playing;
  positionPage.hidden = !analyzing;
  tacticsPage.hidden = !solving;
  menu.open = false;
  const home = !playing && !analyzing && !solving;
  get(home ? 'home-header' : solving ? 'tactics-header' : analyzing ? 'analysis-header' : 'game-header').append(menu);
  get('menu-home').hidden = home;
  if (playing && !worker) startGame();
  if (solving) {
    tactics.show(new URLSearchParams(query).get('puzzle'));
    get('tactics-title').focus();
  }
  if (home) {
    renderBoardSnapshot(get('home-board'), {
      spinner: 14,
      lastPlayed: 20,
      chains: [
        [[0, 1], [1, 1], [1, 6], [6, 3], [3, 3], [3, 5], [5, 4]],
        [[0, 0], [0, 2], [2, 2], [2, 6], [6, 6], [6, 5], [5, 2], [2, 4]],
        [[5, 5], [5, 0], [0, 4]],
        [],
      ],
    });
  }
  if (analyzing) {
    const back = get<HTMLAnchorElement>('analysis-back');
    back.href = worker ? '#play' : '#';
    back.textContent = worker ? 'Back to game' : 'Back to home';
    const params = new URLSearchParams(query);
    const target = Number(params.get('target'));
    const ending = params.get('ending');
    positionAnalysis.configure(target === 150 || target === 200 || target === 250 ? target : settings.target,
      ending === 'immediate' || ending === 'finish-round' ? ending : settings.ending);
    get('position-analysis-title').focus();
  } else {
    positionAnalysis.clearResults();
  }
}
window.addEventListener('hashchange', showPage);
function openMenuDialog(target: HTMLDialogElement) {
  menu.open = false;
  target.showModal();
}
document.addEventListener('click', (event) => {
  if (!event.composedPath().includes(menu)) menu.open = false;
});
menu.addEventListener('keydown', (event) => {
  if (event.key === 'Escape' && menu.open) {
    menu.open = false;
    menuToggle.focus();
  }
});
for (const target of [dialog, historyDialog, helpDialog]) {
  target.addEventListener('close', () => menuToggle.focus());
  const isBackdrop = (event: MouseEvent) => {
    if (event.target !== target) return false;
    const { left, right, top, bottom } = target.getBoundingClientRect();
    return event.clientX < left || event.clientX > right || event.clientY < top || event.clientY > bottom;
  };
  let startedOutside = false;
  target.addEventListener('pointerdown', (event) => { startedOutside = isBackdrop(event); });
  target.addEventListener('click', (event) => {
    if (startedOutside && isBackdrop(event)) target.close();
    startedOutside = false;
  });
}
get('history-button').onclick = () => {
  const results = get('history-results');
  results.replaceChildren();
  const strengthLabels = { ...opponentLabels, easy: 'Easy (legacy)', full: 'Full Strength (legacy)' };
  for (const target of [150, 200, 250] as const) {
    for (const ending of ['finish-round', 'immediate'] as const) {
      const totals = readGameHistory(target, ending);
      const played = strengths.filter((strength) => totals[strength].wins || totals[strength].losses);
      if (!played.length) continue;
      const table = document.createElement('table');
      table.className = 'history-table';
      const endingLabel = ending === 'immediate' ? 'Standard' : 'Finish Round';
      table.createCaption().textContent = `${target} points · ${endingLabel}`;
      const header = table.createTHead().insertRow();
      for (const label of ['Opponent', 'Wins', 'Losses']) {
        const heading = document.createElement('th');
        heading.scope = 'col';
        heading.textContent = label;
        header.append(heading);
      }
      const body = table.createTBody();
      for (const strength of played) {
        const row = body.insertRow();
        const label = document.createElement('th');
        label.scope = 'row';
        label.textContent = strengthLabels[strength];
        row.append(label);
        row.insertCell().textContent = String(totals[strength].wins);
        row.insertCell().textContent = String(totals[strength].losses);
      }
      results.append(table);
    }
  }
  get('history-empty').hidden = results.childElementCount > 0;
  openMenuDialog(historyDialog);
};
get('help-button').onclick = () => openMenuDialog(helpDialog);
function syncOpponentOptions() {
  const finishRound = endingInput.value === 'finish-round';
  settingsForm.querySelector<HTMLInputElement>('input[value="jellyfish"]')!.disabled = finishRound;
  if (finishRound && strengthInput.value === 'jellyfish') strengthInput.value = 'fast';
  get('jellyfish-standard-only').hidden = !finishRound;
}
settingsForm.addEventListener('change', syncOpponentOptions);
get('settings-button').onclick = () => {
  strengthInput.value = settings.strength;
  bestOfInput.value = String(settings.bestOf);
  targetInput.value = String(settings.target);
  endingInput.value = settings.ending;
  syncOpponentOptions();
  openMenuDialog(dialog);
};
get('close-settings').onclick = () => dialog.close();
get('open-analysis').onclick = () => {
  const { target, ending } = readSettings();
  dialog.close();
  location.hash = `analysis?target=${target}&ending=${ending}`;
};
settingsForm.onsubmit = (event) => {
  event.preventDefault();
  if (hasUnfinishedGame() && !window.confirm('End this game and start a new series?')) return;
  settings = readSettings();
  try {
    localStorage.setItem(settingsStorageKey, JSON.stringify(settings));
  } catch {
    // Apply the settings for this session even when storage is unavailable.
  }
  dialog.close();
  startSeries();
};
function startSeries() {
  wins = [0, 0];
  game = 1;
  startGame();
  location.hash = 'play';
}
newSeries.onclick = startSeries;
next.onclick = () => { game++; startGame(); };
reviewButton.onclick = openOverview;
get('review-back-overview').onclick = openOverview;
get('overview-close').onclick = closeReview;
function stepReview(find: typeof adjacentReview, direction: -1 | 1) {
  if (reviewIndex === undefined) return;
  const target = find(reviewIndex, direction);
  if (target !== undefined) selectReview(target);
}
reviewPrevious.onclick = () => stepReview(adjacentReview, -1);
reviewNext.onclick = () => stepReview(adjacentReview, 1);
previousDecision.onclick = () => stepReview(adjacentDecision, -1);
nextDecision.onclick = () => stepReview(adjacentDecision, 1);
previousRound.onclick = () => stepReview(adjacentRound, -1);
nextRound.onclick = () => stepReview(adjacentRound, 1);
previousMistake.onclick = () => stepReview(adjacentMistake, -1);
nextMistake.onclick = () => stepReview(adjacentMistake, 1);
get('review-close').onclick = closeReview;
function startReviewAnalysis() {
  const index = reviewIndex;
  const initial = currentReview;
  const history = reviewHistory;
  if (index === undefined || !initial || !history) return;
  if (deepWorker) {
    stopDeepReview();
    renderReview(initial, index);
    return;
  }
  const deep = new Worker(new URL('./engine.worker.ts', import.meta.url), { type: 'module' });
  deepWorker = deep;
  deepenButton.hidden = false;
  deepenButton.textContent = 'Cancel analysis';
  const tileCount = initial.state.chains.reduce((count, chain) => count + chain.length,
    Number(initial.state.spinner >= 0));
  const progress = tileCount < 6 ? 'Searching to depth 15…' : 'Searching to end of round…';
  reviewStatus.textContent = initial.depth > 0 ? `Depth: ${initial.depth} · ${progress}` : progress;
  const fail = (message: string) => {
    if (deepWorker !== deep) return;
    stopDeepReview();
    renderReview(initial, index);
    reviewStatus.textContent = message;
  };
  deep.onerror = () => fail('Could not start deeper analysis.');
  deep.onmessage = ({ data }: MessageEvent<Reply>) => {
    if (deepWorker !== deep) return;
    if (!('review' in data)) {
      fail('error' in data ? data.error : 'Deeper analysis did not return a result.');
      return;
    }
    stopDeepReview();
    recordDecision(index, data.review);
    renderReview({ ...data.review, count: initial.count, decisions: initial.decisions }, index);
  };
  deep.postMessage({
    type: 'review-deep', index, engineUrl, history,
  } satisfies Request);
}
deepenButton.onclick = startReviewAnalysis;
settings = loadSettings();
showPage();

if (import.meta.env.PROD && 'serviceWorker' in navigator) {
  const updateButton = get<HTMLButtonElement>('offline-update');
  const serviceWorker = navigator.serviceWorker;
  let reloadForUpdate = false;
  serviceWorker.addEventListener('controllerchange', () => {
    if (reloadForUpdate) location.reload();
  });
  serviceWorker.register(new URL('sw.js', document.baseURI), { updateViaCache: 'none' }).then((registration) => {
    const showUpdate = () => {
      updateButton.hidden = !serviceWorker.controller || !registration.waiting;
    };
    const watchInstall = () => registration.installing?.addEventListener('statechange', showUpdate);
    registration.addEventListener('updatefound', watchInstall);
    serviceWorker.addEventListener('controllerchange', showUpdate);
    watchInstall();
    showUpdate();

    updateButton.onclick = () => {
      const waiting = registration.waiting;
      if (!waiting) return;
      if (hasUnfinishedGame() && !window.confirm('End this game and update the app?')) return;
      reloadForUpdate = true;
      window.removeEventListener('beforeunload', confirmLeaving);
      waiting.postMessage('activate-update');
    };
    document.addEventListener('visibilitychange', () => {
      if (document.visibilityState === 'visible') {
        void registration.update().catch(() => {});
      }
    });
  }).catch((error) => {
    console.warn('Offline setup failed.', error);
  });
}
