import './style.css';
import { previewBoardMove, renderBoard } from './board-view';
import { createBoardDrag } from './board-drag';
import { createOverview } from './review-overview';
import { readGameHistory, recordGameResult, strengths } from './game-history';
import type { Action, GameState, Reply, Request, ReviewState, Settings } from './protocol';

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
const bestOfInput = settingsForm.elements.namedItem('bestOf') as RadioNodeList;
const next = get<HTMLButtonElement>('next-game');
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
const deepenButton = get<HTMLButtonElement>('review-deepen');
const overviewPanel = get('review-overview');
const overview = createOverview(overviewPanel, openReplayTurn);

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
let busy = true;
let reviewIndex: number | undefined;
let renderedReviewIndex: number | undefined;
let reviewCount = 0;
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

function render(position: GameState, review = false) {
  get('series').textContent = `Best of ${settings.bestOf} · Game ${game} · You ${wins[0]} / Bonefish ${wins[1]}`;
  get('model-label').textContent = settings.strength === 'fast' ? 'Fast' : 'Full strength';
  boardView.classList.toggle('round-ended', position.roundEnded);
  renderBoard(boardView, position, review);
  notice.textContent = position.notice;
}

function queueAdvance(message: string, delay: number) {
  status.textContent = message;
  busy = true;
  timer = window.setTimeout(() => send({ type: 'advance' }), delay);
}

function showResult() {
  if (!state) return;
  status.textContent = seriesComplete()
    ? state.winner === 0 ? 'You win the series.' : 'Bonefish wins the series.'
    : state.winner === 0 ? 'You win this game.' : 'Bonefish wins this game.';
  next.hidden = seriesComplete();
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

function updateReviewNavigation(index: number) {
  reviewPrevious.disabled = index === 0;
  reviewNext.disabled = index + 1 >= reviewCount;
  previousDecision.disabled = !decisionTurns.some((turn) => turn < index);
  nextDecision.disabled = !decisionTurns.some((turn) => turn > index);
  get('review-position').textContent = reviewCount ? `Turn ${index + 1} of ${reviewCount}` : '';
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
  if (actor < 0) description.textContent = 'Nobody had a double. Redeal.';
  else if (!moves.length) {
    const name = actor === 0 ? 'You' : 'Bonefish';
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
  next.hidden = notice.hidden = status.hidden = true;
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
  let remaining = decisions.length;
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
    else if ('review' in data) {
      recordDecision(data.index, data.review);
      if (reviewIndex === data.index && currentReview?.done && !deepWorker) {
        renderReview(withRecordedDecision(data.index, currentReview), data.index);
      }
      if (--remaining === 0) stop();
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
}

function receive(reply: Reply) {
  if ('overview' in reply) {
    overviewPending = false;
    overviewLoaded = true;
    reviewCount = reply.overview.count;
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
  state = reply.state;
  if (state.winner >= 0 && !state.pendingInference && !gameRecorded) {
    gameRecorded = true;
    wins[state.winner]++;
    recordGameResult(settings.strength, state.winner === 0);
  }
  render(state);

  if (!reply.accepted) status.textContent = 'Illegal action.';
  else if (state.pendingInference) queueAdvance('Thinking about what you might have…', 0);
  else if (state.winner >= 0) {
    showResult();
  } else if (state.phase === 0) queueAdvance('Dealing the next round…', state.roundEnded ? 5000 : 950);
  else if (state.phase === 1) queueAdvance('First turn, playing the highest double…', 1500);
  else if (state.active === 1) {
    queueAdvance(state.inferenceTimedOut ? 'Hand inference timed out. Thinking...' : 'Thinking...', 450);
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
  reviewPending = false;
  overviewPending = overviewLoaded = false;
  overviewWorker?.terminate();
  overviewWorker = undefined;
  reviewedDecisions.clear();
  reviewCount = 0;
  decisionTurns = [];
  closeReview();
  boardView.replaceChildren();
  notice.textContent = '';
  next.hidden = true;
  status.textContent = 'Loading...';
  send({ type: 'start', settings, engineUrl, debug, seed: crypto.getRandomValues(new Uint32Array(1))[0] });
}

function submitAction(action: Action) {
  if (busy || reviewIndex !== undefined) return;
  hasPlayed = true;
  send({ type: 'play', action });
}

function readSettings(): Settings {
  return {
    strength: strengthInput.value === 'full' ? 'full' : 'fast',
    bestOf: Number(bestOfInput.value),
  };
}

const menu = get<HTMLDetailsElement>('site-menu');
const menuToggle = menu.querySelector('summary')!;
const historyDialog = get<HTMLDialogElement>('history');
const helpDialog = get<HTMLDialogElement>('help');
const aboutDialog = get<HTMLDialogElement>('about');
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
for (const target of [dialog, historyDialog, helpDialog, aboutDialog]) {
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
  const totals = readGameHistory();
  for (const strength of strengths) {
    get(`${strength}-wins`).textContent = String(totals[strength].wins);
    get(`${strength}-losses`).textContent = String(totals[strength].losses);
  }
  openMenuDialog(historyDialog);
};
get('help-button').onclick = () => openMenuDialog(helpDialog);
get('about-button').onclick = () => openMenuDialog(aboutDialog);
get('settings-button').onclick = () => {
  strengthInput.value = settings.strength;
  bestOfInput.value = String(settings.bestOf);
  openMenuDialog(dialog);
};
get('close-settings').onclick = () => dialog.close();
settingsForm.onsubmit = (event) => {
  event.preventDefault();
  if (hasUnfinishedGame() && !window.confirm('End this game and start a new series?')) return;
  settings = readSettings();
  wins = [0, 0];
  game = 1;
  dialog.close();
  startGame();
};
next.onclick = () => { game++; startGame(); };
reviewButton.onclick = openOverview;
get('review-back-overview').onclick = openOverview;
get('overview-close').onclick = closeReview;
reviewPrevious.onclick = () => {
  if (reviewIndex !== undefined && reviewIndex > 0) selectReview(reviewIndex - 1);
};
reviewNext.onclick = () => {
  if (reviewIndex !== undefined && reviewIndex + 1 < reviewCount) selectReview(reviewIndex + 1);
};
previousDecision.onclick = () => {
  const index = reviewIndex;
  if (index === undefined) return;
  const previous = decisionTurns.filter((turn) => turn < index).at(-1);
  if (previous !== undefined) selectReview(previous);
};
nextDecision.onclick = () => {
  const index = reviewIndex;
  if (index === undefined) return;
  const following = decisionTurns.find((turn) => turn > index);
  if (following !== undefined) selectReview(following);
};
get('review-close').onclick = closeReview;
deepenButton.onclick = () => {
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
  deepenButton.textContent = 'Cancel analysis';
  const tileCount = initial.state.chains.reduce((count, chain) => count + chain.length,
    Number(initial.state.spinner >= 0));
  const progress = tileCount < 6 ? 'Searching to depth 15…' : 'Searching to end of round…';
  reviewStatus.textContent = initial.depth > 0 ? `Depth: ${initial.depth} · ${progress}` : progress;
  const fail = (message: string) => {
    if (deepWorker !== deep) return;
    stopDeepReview();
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
  deep.postMessage({ type: 'review-deep', index, engineUrl, history } satisfies Request);
};
settings = readSettings();
startGame();
