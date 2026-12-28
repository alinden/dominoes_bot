import { createBoardDrag } from './board-drag';
import { renderBoard } from './board-view';
import type { Action, GameState } from './protocol';
import drawPuzzle from './tactics-draw-position.json';
import passingPuzzle from './tactics-position.json';
import puzzlePack from './tactics-puzzle-pack.json';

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

export function createTactics(root: HTMLElement) {
  const board = root.querySelector<HTMLElement>('#tactics-board')!;
  const progress = root.querySelector<HTMLElement>('#tactics-progress')!;
  const status = root.querySelector<HTMLElement>('#tactics-feedback')!;
  const mistake = root.querySelector<HTMLElement>('#tactics-mistake')!;
  const results = root.querySelector<HTMLElement>('#tactics-results')!;
  const rankings = root.querySelector<HTMLOListElement>('#tactics-rankings')!;
  const history = root.querySelector<HTMLElement>('#tactics-history')!;
  const retry = root.querySelector<HTMLButtonElement>('#tactics-retry')!;
  const pass = root.querySelector<HTMLButtonElement>('#tactics-pass')!;
  const nextPuzzle = root.querySelector<HTMLButtonElement>('#tactics-next')!;
  let puzzleIndex = 0;
  let puzzle = puzzles[puzzleIndex];
  let position = puzzle.position;
  let turn = puzzle.firstTurn;
  let firstAttempt = readHistory();

  function historyKey() {
    return puzzle.historyKey ?? `bonefish:tactics:${puzzle.id}:v1`;
  }

  function readHistory() {
    try {
      return localStorage.getItem(historyKey());
    } catch {
      return null;
    }
  }
  let initialMove: PuzzleMove | undefined;
  const playedMoves = new Map<PuzzlePosition, PuzzleMove>();
  let answered = false;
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
    position = move.next!;
    if (tile === passTile || position.outcome) {
      finish(true);
      return;
    }
    render(tile === draw ? `You drew [${pips[position.hands[0].at(-1)!].join(',')}].` : 'Correct.');
  }

  function render(message: string) {
    progress.textContent = `· #${puzzle.id} · Turn ${turn}`;
    status.removeAttribute('data-result');
    const choices = position.active === 0 && !answered ? position.moves ?? [] : [];
    const actions = choices.filter(({ action }) => action[0] >= 0)
      .flatMap(({ action, aliases }) => [action, ...(aliases ?? []).map((dir): Action => [action[0], dir])]);
    renderBoard(board, {
      target: 250, ending: 'immediate', phase: 2, active: position.active, winner: -1,
      pendingInference: false, inferenceTimedOut: false, roundEnded: Boolean(position.outcome),
      notice: '', humanScore: position.scores[0], botScore: position.scores[1],
      humanPoints: 0, botPoints: 0, roundBonus: null, boneyard: position.boneyard ?? 0,
      humanHand: position.hands[0], botHand: position.hands[1], actions, boardMoves: actions,
      spinner: puzzle.spinner, lastPlayed: position.lastPlayed, chains: position.chains,
    }, true, 'Opponent', true);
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
          position = reply.next!;
          reply = position.moves![0];
        }
        position = reply.next!;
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

  function finish(correct: boolean, mistakenAction?: Action) {
    answered = true;
    if (firstAttempt === null) {
      firstAttempt = correct ? 'correct' : 'incorrect';
      try {
        localStorage.setItem(historyKey(), firstAttempt);
      } catch {
        // Keep the current attempt in memory for this session.
      }
    }
    render(correct ? 'Correct. You solved the puzzle.' : 'Incorrect. There’s a better move.');
    status.dataset.result = correct ? 'correct' : 'incorrect';
    const icon = document.createElement('span');
    icon.className = 'tactics-result-icon';
    icon.setAttribute('aria-hidden', 'true');
    icon.textContent = correct ? '✓' : '✕';
    status.prepend(icon);
    mistake.hidden = !mistakenAction;
    if (mistakenAction) mistake.textContent = `Mistake: ${turn}. ${label(mistakenAction)}`;
    rankings.replaceChildren(...puzzle.position.moves!.map((move) => {
      const item = document.createElement('li');
      const heading = document.createElement('strong');
      heading.textContent = label(move.action)
        + (move === initialMove ? ' · Your first move' : '');
      const continuation = bestPlay(move, correct && move === initialMove);
      if (continuation.equivalent) heading.textContent += ' · Equivalent best line';
      const line = document.createElement('div');
      line.className = 'tactics-line';
      for (const part of continuation.moves.split(/(\(\+[^)]+\))/)) {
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
      outcome.textContent = continuation.result;
      item.append(heading, line, outcome);
      return item;
    }));
    nextPuzzle.hidden = puzzleIndex === puzzles.length - 1;
    results.hidden = false;
    showHistory();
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

  retry.onclick = startPuzzle;
  nextPuzzle.onclick = () => {
    if (answered && puzzleIndex + 1 < puzzles.length) {
      location.hash = `tactics?puzzle=${puzzles[puzzleIndex + 1].id}`;
    }
  };
  return {
    show(id: string | null) {
      const requested = puzzles.findIndex((entry) => entry.id === id);
      if (requested >= 0 && requested !== puzzleIndex) {
        puzzleIndex = requested;
        puzzle = puzzles[puzzleIndex];
        firstAttempt = readHistory();
        startPuzzle();
      } else if (board.childElementCount === 0) {
        render('');
      }
      if (location.hash !== `#puzzles?puzzle=${puzzle.id}`) {
        window.history.replaceState(window.history.state, '', `#puzzles?puzzle=${puzzle.id}`);
      }
      showHistory();
    },
  };

}
