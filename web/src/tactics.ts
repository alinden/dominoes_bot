import { createBoardDrag } from './board-drag';
import { renderBoard } from './board-view';
import { createScoreGains } from './score-gains';
import type { Action, GameState, PuzzleLine, Reply, Request } from './protocol';
import drawPuzzle from './tactics-draw-position.json';
import passingPuzzle from './tactics-position.json';
import puzzlePack from './tactics-puzzle-pack.json';
import replayData from './tactics-replays.json';

interface PuzzleMove {
  action: Action;
  aliases?: number[];
  win: number;
  points?: number;
  next?: PuzzlePosition;
}

interface PuzzlePosition {
  scores: number[];
  active: number;
  boneyard: number;
  hands: number[][];
  lastPlayed: number;
  chains: GameState['chains'];
  moves?: PuzzleMove[];
  outcome?: string;
  bonus?: number;
}

interface Puzzle {
  id: string;
  firstTurn: number;
  spinner: number;
  position: PuzzlePosition;
  historyKey?: string;
  replay?: string;
}

interface DisplayRating {
  rating: number;
  deviation: number;
  provisional: boolean;
}

interface RatedPuzzle extends Puzzle {
  version: number;
  rating: DisplayRating;
  attempted: boolean;
}

const puzzleApi = import.meta.env.VITE_PUZZLE_API_URL?.trim();

async function puzzleRequest<T>(credential: string, data: object): Promise<T> {
  const response = await fetch(puzzleApi, {
    method: 'POST',
    headers: { 'Content-Type': 'text/plain' },
    body: JSON.stringify({ ...data, credential }),
    signal: AbortSignal.timeout(12000),
  });
  if (!response.ok) throw new Error('Rated puzzles are unavailable.');
  return response.json();
}

function ratingLabel(rating: DisplayRating) {
  return `${rating.rating}${rating.provisional ? ' (provisional)' : ''}`;
}

// These positions and continuations come from full-information search through settlement.
const puzzles: Puzzle[] = [
  {
    id: '47e7df9', firstTurn: 11, spinner: 9,
    position: drawPuzzle as unknown as PuzzlePosition,
    historyKey: 'bonefish:tactics:standard-forced-draw:v1',
  },
  {
    id: '3101527', firstTurn: 7, spinner: 20,
    position: passingPuzzle as unknown as PuzzlePosition,
    historyKey: 'bonefish:tactics:standard-3101527-13:v2',
  },
  ...puzzlePack as unknown as Puzzle[],
];
const draw = -2;
const passTile = -1;
const directions = ['left', 'right', 'up', 'down'];
const pips = Array.from({ length: 7 }, (_, high) =>
  Array.from({ length: high + 1 }, (_, low) => [high, low])).flat();

function label([tile, direction]: Action) {
  return tile < 0 ? 'Pass' : `[${pips[tile].join(',')}] ${directions[direction]}`;
}

export function createTactics(root: HTMLElement, engineUrl: string) {
  const board = root.querySelector<HTMLElement>('#tactics-board')!;
  const ratings = root.querySelector<HTMLElement>('#tactics-rating')!;
  const progress = root.querySelector<HTMLElement>('#tactics-progress')!;
  const status = root.querySelector<HTMLElement>('#tactics-feedback')!;
  const mistake = root.querySelector<HTMLElement>('#tactics-mistake')!;
  const comparison = root.querySelector<HTMLElement>('#tactics-comparison')!;
  const results = root.querySelector<HTMLElement>('#tactics-results')!;
  const rankings = root.querySelector<HTMLOListElement>('#tactics-rankings')!;
  const history = root.querySelector<HTMLElement>('#tactics-history')!;
  const retry = root.querySelector<HTMLButtonElement>('#tactics-retry')!;
  const pass = root.querySelector<HTMLButtonElement>('#tactics-pass')!;
  const nextPuzzle = root.querySelector<HTMLButtonElement>('#tactics-next')!;
  const scoreGains = createScoreGains(board);
  const visited = new Set<string>();
  const queue = [...puzzles];
  for (let i = queue.length - 1; i > 0; i--) {
    const j = Math.floor(Math.random() * (i + 1));
    [queue[i], queue[j]] = [queue[j], queue[i]];
  }
  const priority = new Map(queue.map((entry) => {
    const attempted = readStorage(historyKey(entry));
    const solved = attempted === 'correct' || readStorage(`${historyKey(entry)}:solved`) === '1';
    return [entry.id, solved ? 2 : attempted === 'incorrect' ? 1 : 0];
  }));
  queue.sort((a, b) => priority.get(a.id)! - priority.get(b.id)!);
  let puzzle = queue[0];
  let position = puzzle.position;
  let turn = puzzle.firstTurn;
  let firstAttempt = readStorage(historyKey(puzzle));
  let credential: string | undefined;
  let rated: RatedPuzzle | undefined;
  let playerRating: DisplayRating | undefined;
  let catalogRequest = 0;
  let ratingMessage = '';

  function historyKey(entry: Puzzle) {
    return entry.historyKey ?? `bonefish:tactics:${entry.id}:v1`;
  }

  function readStorage(key: string) {
    try {
      return localStorage.getItem(key);
    } catch {
      return null;
    }
  }

  function showRating() {
    ratings.hidden = !puzzleApi;
    ratings.textContent = rated && playerRating
      ? [`Your rating ${ratingLabel(playerRating)}`, `Puzzle rating ${ratingLabel(rated.rating)}`,
        ratingMessage || (rated.attempted ? 'Practice retry' : 'Rated attempt')].join(' · ')
      : ratingMessage;
  }

  function guestCredential() {
    if (credential) return credential;
    const key = 'bonefish:puzzles:guest';
    try {
      const saved = localStorage.getItem(key);
      credential = saved ?? crypto.randomUUID();
      if (!saved) localStorage.setItem(key, credential);
      return credential;
    } catch {
      return undefined;
    }
  }

  function upcomingPuzzle() {
    return queue.find((entry) => !visited.has(entry.id));
  }
  let initialMove: PuzzleMove | undefined;
  const playedMoves = new Map<PuzzlePosition, PuzzleMove>();
  let answered = false;
  let comparisonWorker: Worker | undefined;
  const replayActions: Action[] = [];
  let replyTimer: number | undefined;
  const enableMoves = createBoardDrag(board, play);

  function play([tile, direction]: Action) {
    if (answered || position.active !== 0) return;
    const choices = position.moves!;
    const move = choices.find(({ action, aliases }) =>
      action[0] === tile && (action[1] === direction || aliases?.includes(direction)));
    if (!move) return;
    initialMove ??= move;
    if (move.win < choices[0].win) {
      finish(false, [tile, direction]);
      return;
    }
    playedMoves.set(position, move);
    if (tile >= 0) scoreGains.clear();
    applyPuzzleMove(move);
    if (tile === passTile || position.outcome) {
      finish(true);
      return;
    }
    render(tile === draw ? `You drew [${pips[position.hands[0].at(-1)!].join(',')}].` : 'Correct.');
  }

  function applyPuzzleMove(move: PuzzleMove) {
    replayActions.push(move.action);
    const next = move.next!;
    const increases = next.scores.map((score, seat) => score - position.scores[seat]);
    const bonus = next.bonus ?? 0;
    const bonusSeat = bonus
      ? increases.findIndex((points, seat) => points - (seat === position.active ? move.points ?? 0 : 0) === bonus)
      : -1;
    scoreGains.remember(increases, bonusSeat < 0 ? null : {
      seat: bonusSeat, points: bonus, locked: next.outcome === 'Locked round',
    });
    position = next;
  }

  function render(message: string) {
    showRating();
    progress.textContent = `· #${puzzle.id} · Turn ${turn}`;
    status.removeAttribute('data-result');
    const choices = position.active === 0 && !answered ? position.moves ?? [] : [];
    const actions = choices.filter(({ action }) => action[0] >= 0)
      .flatMap(({ action, aliases }) => [action, ...(aliases ?? []).map((dir): Action => [action[0], dir])]);
    board.classList.toggle('round-ended', Boolean(position.outcome));
    renderBoard(board, {
      target: 250, ending: 'immediate', phase: 2, active: position.active, winner: -1,
      pendingInference: false, inferenceTimedOut: false, roundEnded: Boolean(position.outcome),
      notice: '', humanScore: position.scores[0], botScore: position.scores[1],
      humanPoints: 0, botPoints: 0, roundBonus: null, boneyard: position.boneyard ?? 0,
      humanHand: position.hands[0], botHand: position.hands[1], actions, boardMoves: actions,
      spinner: puzzle.spinner, lastPlayed: position.lastPlayed, chains: position.chains,
    }, true, 'Opponent', true);
    scoreGains.render();
    enableMoves(actions);
    const forced = choices.find(({ action }) => action[0] < 0);
    pass.hidden = !forced;
    pass.textContent = forced?.action[0] === draw ? 'Draw' : 'Pass';
    status.textContent = [message, answered ? '' : position.active === 0 ? 'Find the best move.' : 'The opponent is to play.']
      .filter(Boolean).join(' ');
    if (!answered && position.active === 1) {
      replyTimer = window.setTimeout(() => {
        let reply = position.moves![0];
        let drawn = 0;
        while (reply.action[0] === draw) {
          drawn += 1;
          applyPuzzleMove(reply);
          reply = position.moves![0];
        }
        applyPuzzleMove(reply);
        if (position.outcome) finish(true);
        else {
          turn += 1;
          const prefix = drawn ? `drew ${drawn} ${drawn === 1 ? 'tile' : 'tiles'} and ` : '';
          render(`Opponent ${prefix}${reply.action[0] === passTile ? 'passed' : `played ${label(reply.action)}`}.`);
        }
      }, 450);
    }
  }

  function bestPlay(first: PuzzleMove, usePlayedMoves: boolean) {
    const steps: string[] = [];
    let current = puzzle.position;
    let move = first;
    let turn = puzzle.firstTurn;
    let drawn = 0;
    let equivalent = false;
    const continuation = (node: PuzzlePosition) => {
      const best = node.moves![0];
      const played = usePlayedMoves ? playedMoves.get(node) : undefined;
      if (played && played !== best) equivalent = true;
      return played ?? best;
    };
    for (;;) {
      const next = move.next!;
      if (move.action[0] === draw) {
        drawn += 1;
        current = next;
        move = continuation(current);
        continue;
      }
      const drawPrefix = drawn ? `draw ${drawn} ${drawn === 1 ? 'tile' : 'tiles'} and ` : '';
      drawn = 0;
      const points = move.points ?? 0;
      const play = drawPrefix + (move.action[0] === passTile ? 'pass' : `${drawPrefix ? 'play ' : ''}${label(move.action)}`)
        + (points > 0 ? ` (+${points}${next.outcome ? ' play' : ''})` : '')
        + (next.bonus ? ` (+${next.bonus} ${next.outcome === 'Locked round' ? 'locked' : 'dominoes'})` : '');
      steps.push(current.active === 0 ? `${turn++}. ${play}` : `– ${play}`);
      if (next.outcome) {
        return {
          moves: steps.join(' '),
          equivalent,
          result: `${next.outcome} · Final score ${next.scores[0]}–${next.scores[1]} · ${first.win.toFixed(2)}% win probability`,
        };
      }
      current = next;
      move = continuation(current);
    }
  }

  function appendLine(container: HTMLElement, moves: string, result: string) {
    const line = document.createElement('div');
    line.className = 'tactics-line';
    for (const part of moves.split(/(\(\+[^)]+\))/)) {
      if (part.startsWith('(+')) {
        const points = document.createElement('strong');
        points.textContent = part;
        line.append(points);
      } else {
        line.append(part);
      }
    }
    const outcome = document.createElement('div');
    outcome.className = 'tactics-outcome';
    outcome.textContent = result;
    container.append(line, outcome);
  }

  function showContinuation(title: string, line: PuzzleLine) {
    const row = document.createElement('p');
    const heading = document.createElement('strong');
    heading.textContent = title;
    row.append(heading);
    const continuation = document.createElement('div');
    let turnNumber = turn;
    let draws = 0;
    const moves: string[] = [];
    for (const [index, step] of line.steps.entries()) {
      if (step.action[0] === draw) {
        draws += 1;
        continue;
      }
      const last = index === line.steps.length - 1;
      const prefix = draws ? `draw ${draws} ${draws === 1 ? 'tile' : 'tiles'} and ` : '';
      const play = step.action[0] === passTile ? 'pass' : `${draws ? 'play ' : ''}${label(step.action)}`;
      const points = step.points ? ` (+${step.points}${last ? ' play' : ''})` : '';
      const bonus = last && line.bonus ? ` (+${line.bonus} ${line.outcome === 'Locked round' ? 'locked' : 'dominoes'})` : '';
      moves.push(`${step.actor === 0 ? `${turnNumber++}.` : '–'} ${prefix}${play}${points}${bonus}`);
      draws = 0;
    }
    appendLine(continuation, moves.join(' '),
      `${line.outcome} · Final score ${line.scores[0]}–${line.scores[1]} · ${line.win.toFixed(2)}% win probability`);
    comparison.append(row, continuation);
  }

  function compareMistake(action: Action) {
    const setup = puzzle.replay ?? (replayData as Record<string, string>)[puzzle.id];
    if (!setup || replayActions.length === 0) return;
    const worker = new Worker(new URL('./engine.worker.ts', import.meta.url), { type: 'module' });
    comparisonWorker = worker;
    comparison.hidden = false;
    comparison.textContent = 'Calculating continuations…';
    const unavailable = () => {
      if (comparisonWorker !== worker) return;
      worker.terminate();
      comparisonWorker = undefined;
      comparison.textContent = 'Continuation comparison unavailable.';
    };
    worker.onerror = unavailable;
    worker.onmessage = ({ data }: MessageEvent<Reply>) => {
      if (comparisonWorker !== worker) return;
      if (!('puzzleComparison' in data)) {
        unavailable();
        return;
      }
      worker.terminate();
      comparisonWorker = undefined;
      comparison.replaceChildren();
      showContinuation('After your move', data.puzzleComparison.played);
      showContinuation('After the best move', data.puzzleComparison.best);
    };
    worker.postMessage({
      type: 'puzzle-mistake', engineUrl, replay: `${setup} ${replayActions.flat().join(' ')}`, action,
    } satisfies Request);
  }

  function finish(correct: boolean, mistakenAction?: Action) {
    answered = true;
    try {
      if (firstAttempt === null) localStorage.setItem(historyKey(puzzle), correct ? 'correct' : 'incorrect');
      if (correct) localStorage.setItem(`${historyKey(puzzle)}:solved`, '1');
    } catch {
      // The puzzle remains playable when storage is unavailable.
    }
    firstAttempt ??= correct ? 'correct' : 'incorrect';
    render(correct ? 'Correct. You solved the puzzle.' : 'Incorrect. There’s a better move.');
    status.dataset.result = correct ? 'correct' : 'incorrect';
    const icon = document.createElement('span');
    icon.className = 'tactics-result-icon';
    icon.setAttribute('aria-hidden', 'true');
    icon.textContent = correct ? '✓' : '✕';
    status.prepend(icon);
    mistake.hidden = !mistakenAction;
    if (mistakenAction) {
      mistake.textContent = `Mistake: ${turn}. ${label(mistakenAction)}`;
      compareMistake(mistakenAction);
    }
    rankings.replaceChildren(...puzzle.position.moves!.map((move) => {
      const item = document.createElement('li');
      const heading = document.createElement('strong');
      heading.textContent = label(move.action)
        + (move === initialMove ? ' · Your first move' : '');
      const continuation = bestPlay(move, correct && move === initialMove);
      if (continuation.equivalent) heading.textContent += ' · Equivalent best line';
      item.append(heading);
      appendLine(item, continuation.moves, continuation.result);
      return item;
    }));
    nextPuzzle.hidden = !rated && !upcomingPuzzle();
    results.hidden = false;
    showHistory();
    void saveRating(mistakenAction);

  }

  async function saveRating(mistake?: Action) {
    const entry = rated;
    const token = guestCredential();
    if (!puzzleApi || !entry || entry.attempted || !token) return;
    const actions = mistake ? [...replayActions, mistake] : [...replayActions];
    ratingMessage = 'Saving rating…';
    retry.disabled = nextPuzzle.disabled = true;
    showRating();
    try {
      const result = await puzzleRequest<{ rated: boolean; player: DisplayRating; puzzle: DisplayRating }>(token, {
        type: 'attempt', id: entry.id, version: entry.version, actions,
      });
      if (rated !== entry) return;
      const delta = result.player.rating - (playerRating?.rating ?? result.player.rating);
      playerRating = result.player;
      entry.rating = result.puzzle;
      entry.attempted = true;
      ratingMessage = result.rated ? `Rating change ${delta > 0 ? '+' : ''}${delta}` : 'Already rated';
    } catch {
      if (rated === entry) ratingMessage = 'Rating could not be saved';
    } finally {
      if (rated === entry) {
        retry.disabled = nextPuzzle.disabled = false;
        showRating();
      }
    }
  }

  function showHistory() {
    history.hidden = firstAttempt !== 'correct' && firstAttempt !== 'incorrect';
    history.textContent = firstAttempt === 'correct'
      ? 'First attempt on this browser · Correct'
      : 'First attempt on this browser · Incorrect';
  }

  pass.onclick = () => {
    const forced = position.moves?.find(({ action }) => action[0] < 0);
    if (forced) play(forced.action);
  };
  function startPuzzle() {
    window.clearTimeout(replyTimer);
    comparisonWorker?.terminate();
    comparisonWorker = undefined;
    comparison.hidden = true;
    replayActions.length = 0;
    scoreGains.clear();
    answered = false;
    initialMove = undefined;
    playedMoves.clear();
    position = puzzle.position;
    turn = puzzle.firstTurn;
    results.hidden = true;
    mistake.hidden = true;
    render('');
    board.querySelector<HTMLButtonElement>('.tile-pick:not(:disabled)')?.focus();
  }

  retry.onclick = () => {
    ratingMessage = '';
    startPuzzle();
  };
  nextPuzzle.onclick = () => {
    if (!answered) return;
    if (rated) {
      void loadRated(null, puzzle.id);
      return;
    }
    const next = upcomingPuzzle();
    if (next) location.hash = `puzzles?puzzle=${next.id}`;
  };
  function selectPuzzle(entry: Puzzle) {
    puzzle = entry;
    firstAttempt = readStorage(historyKey(puzzle));
    visited.add(puzzle.id);
    retry.disabled = nextPuzzle.disabled = false;
    startPuzzle();
    historyReplace();
    showHistory();
  }

  async function loadRated(id: string | null, exclude?: string) {
    const request = ++catalogRequest;
    ratingMessage = 'Loading rated puzzle…';
    ratings.hidden = false;
    ratings.textContent = ratingMessage;
    nextPuzzle.disabled = true;
    try {
      const token = guestCredential();
      if (!token) throw new Error('Guest storage is unavailable.');
      const data = await puzzleRequest<{ player: DisplayRating; puzzle: RatedPuzzle | null }>(
        token, { type: 'load', id, exclude });
      if (request !== catalogRequest || root.hidden) return;
      playerRating = data.player;
      rated = data.puzzle ?? undefined;
      if (rated) {
        ratingMessage = '';
        if (exclude) {
          // Keep a history entry for the previous puzzle without reloading this one.
          window.history.pushState(window.history.state, '', `#puzzles?puzzle=${rated.id}`);
        }
        selectPuzzle(rated);
        return;
      }
      ratingMessage = id ? 'Practice puzzle' : 'No new rated puzzles · Practice mode';
    } catch {
      if (request !== catalogRequest || root.hidden) return;
      rated = undefined;
      ratingMessage = 'Ratings unavailable · Practice mode';
    }
    const practice = queue.find((entry) => entry.id === id) ?? upcomingPuzzle() ?? queue[0];
    selectPuzzle(practice);
  }

  function historyReplace() {
    if (location.hash !== `#puzzles?puzzle=${puzzle.id}`) {
      window.history.replaceState(window.history.state, '', `#puzzles?puzzle=${puzzle.id}`);
    }
  }

  return {
    show(id: string | null) {
      if (puzzleApi && (!board.childElementCount || id !== puzzle.id)) {
        void loadRated(id);
        return;
      }
      const requested = queue.find((entry) => entry.id === id);
      if (requested && requested !== puzzle) {
        selectPuzzle(requested);
      } else if (board.childElementCount === 0) {
        render('');
      }
      visited.add(puzzle.id);
      if (answered) nextPuzzle.hidden = !rated && !upcomingPuzzle();
      historyReplace();
      showHistory();
    },
  };
}
