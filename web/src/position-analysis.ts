import { renderBoardSnapshot, tileFace } from './board-view';
import type { Action, BoardPosition, GameEnding, OpeningAnalysis, Reply, Request, TargetScore } from './protocol';

const directions = ['Left', 'Right', 'Up', 'Down'];
const draw = 4;

export function createPositionAnalysis(page: HTMLElement, engineUrl: string) {
  const form = page.querySelector('form')!;
  const own = form.elements.namedItem('own') as HTMLInputElement;
  const opponent = form.elements.namedItem('opponent') as HTMLInputElement;
  const button = (id: string) => page.querySelector<HTMLButtonElement>(id)!;
  const submit = button('#analyze-hand');
  const deepenButton = button('#continue-analysis');
  const cancelButton = button('#cancel-analysis');
  const addOwn = button('#add-own-move');
  const addOpponent = button('#add-opponent-move');
  const addDraw = button('#add-position-draw');
  const undo = button('#undo-position-move');
  const tiles = page.querySelector('#position-tiles')!;
  const handCount = page.querySelector('#position-hand-count')!;
  const historyList = page.querySelector('#position-history')!;
  const score = page.querySelector('#position-score')!;
  const status = page.querySelector('#position-status')!;
  const moves = page.querySelector('#position-moves')!;
  const picker = page.querySelector<HTMLFieldSetElement>('#position-picker')!;
  const moveTiles = page.querySelector('#position-move-tiles')!;
  const ends = page.querySelector('#position-directions')!;
  const hand = new Set<number>();
  const history: Action[] = [];
  let opener = 0;
  let position: OpeningAnalysis | undefined;
  let frames: (BoardPosition | null)[] = [];
  let target: TargetScore = 150;
  let ending: GameEnding = 'finish-round';
  let worker: Worker | undefined;
  let depth = 0;
  let canDeepen = false;

  function updateControls() {
    const busy = Boolean(worker);
    const active = position?.active ?? history.reduce((seat, [, kind]) => kind === draw ? seat : 1 - seat, opener);
    const entered = history.length > 0;
    const ready = hand.size === 7 && !busy && picker.hidden;
    handCount.textContent = `Your starting hand (${hand.size} of 7)`;
    own.disabled = opponent.disabled = entered;
    submit.disabled = !ready;
    submit.hidden = depth > 0 || (entered && (active !== 0 || position?.placements.length === 0));
    deepenButton.hidden = !canDeepen || busy || !picker.hidden;
    cancelButton.hidden = !busy;
    addOwn.hidden = entered && (active !== 0 || position?.placements.length === 0);
    addOpponent.hidden = entered && (active !== 1 || position?.placements.length === 0);
    addOwn.disabled = addOpponent.disabled = !ready;
    addDraw.hidden = !entered || !position?.canDraw;
    addDraw.disabled = !ready;
    undo.hidden = !entered;
    undo.disabled = busy;
    for (const [id, control] of buttons) {
      control.setAttribute('aria-pressed', String(hand.has(id)));
      control.disabled = entered || (hand.size === 7 && !hand.has(id));
    }
  }

  function stopWorker() {
    worker?.terminate();
    worker = undefined;
  }

  function clearResults() {
    stopWorker();
    depth = 0;
    canDeepen = false;
    moves.replaceChildren();
    status.textContent = '';
    updateControls();
  }

  function request(mode: 0 | 1 | 2, first: number,
                   onResult: (result: OpeningAnalysis, progress?: true) => void) {
    if (hand.size !== 7 || worker || !form.reportValidity()) return;
    const search = new Worker(new URL('./engine.worker.ts', import.meta.url), { type: 'module' });
    worker = search;
    updateControls();
    status.textContent = mode === 2 ? `Depth ${depth} · Analyzing deeper…`
      : mode === 1 ? 'Analyzing…' : 'Checking position…';
    const finish = (error?: string) => {
      if (worker !== search) return false;
      stopWorker();
      if (error) status.textContent = error;
      updateControls();
      return true;
    };
    search.onerror = () => finish('The analysis engine could not start.');
    search.onmessage = ({ data }: MessageEvent<Reply>) => {
      if (worker !== search) return;
      if ('error' in data) finish(data.error);
      else if ('opening' in data && (data.progress || finish())) onResult(data.opening, data.progress);
    };
    search.postMessage({
      type: 'analyze-position', engineUrl, target, ending, mode, opener: first, comparisonDepth: depth,
      scores: [own.valueAsNumber, opponent.valueAsNumber],
      hand: Array.from(hand).sort((a, b) => a - b), history,
    } satisfies Request);
  }

  function showHistory() {
    let actor = opener;
    const boards: [HTMLElement, BoardPosition][] = [];
    historyList.replaceChildren(...history.map(([tile, direction], index) => {
      const item = document.createElement('li');
      const card = document.createElement('fieldset');
      const title = document.createElement('legend');
      const drawing = direction === draw;
      title.textContent = actor === 0
        ? drawing ? 'Your Draw' : 'Your Move'
        : drawing ? 'Opponent Draw' : 'Opponent Move';
      card.append(title);
      if (drawing) {
        card.append(tile < 0 ? 'Hidden tile' : tileFace(tile));
      } else {
        const frame = frames[index];
        if (frame) {
          const viewport = document.createElement('div');
          viewport.className = 'table-viewport position-board';
          card.append(viewport);
          boards.push([viewport, frame]);
        }
      }
      item.append(card);
      if (!drawing) actor = 1 - actor;
      return item;
    }));
    for (const [viewport, frame] of boards) renderBoardSnapshot(viewport, frame);
    score.textContent = position && history.length
      ? `You ${position.scores[0]} · Opponent ${position.scores[1]}` : '';
  }

  function showPosition(result: OpeningAnalysis) {
    position = result;
    frames = result.frames;
    showHistory();
    status.textContent = result.active < 0 ? 'This round has ended.'
      : !result.placements.length && !result.canDraw ? 'No legal placements or draws.'
      : '';
    updateControls();
  }

  function closePicker() {
    picker.hidden = true;
    updateControls();
  }

  function addAction(action: Action, actor: number) {
    if (!history.length) opener = actor;
    history.push(action);
    position = undefined;
    closePicker();
    clearResults();
    showHistory();
    request(0, opener, showPosition);
  }

  function pickDraw() {
    if (!position?.canDraw) return;
    if (position.active === 1) {
      addAction([-1, draw], 1);
      return;
    }
    ends.replaceChildren();
    picker.querySelector('legend')!.textContent = 'Which tile did you draw?';
    moveTiles.replaceChildren(...position.drawTiles.map((tile) => {
      const control = document.createElement('button');
      control.type = 'button';
      control.append(tileFace(tile));
      control.onclick = () => addAction([tile, draw], 0);
      return control;
    }));
    picker.hidden = false;
    updateControls();
  }

  function pickMove(actor: number) {
    request(0, history.length ? opener : actor, (result) => {
      showPosition(result);
      if (!result.placements.length) {
        status.textContent = 'No legal placements.';
        return;
      }
      const byTile = new Map<number, Action[]>();
      for (const action of result.placements) {
        const options = byTile.get(action[0]) ?? [];
        options.push(action);
        byTile.set(action[0], options);
      }
      ends.replaceChildren();
      picker.querySelector('legend')!.textContent = actor === 0 ? 'Choose a tile from your hand' : 'Choose an opponent tile';
      moveTiles.replaceChildren(...Array.from(byTile.keys()).sort((a, b) => b - a).map((tile) => {
        const control = document.createElement('button');
        control.type = 'button';
        control.append(tileFace(tile));
        control.onclick = () => {
          const options = byTile.get(tile)!;
          if (!history.length || options.length === 1) addAction(options[0], actor);
          else {
            for (const option of moveTiles.querySelectorAll('button')) option.setAttribute('aria-pressed', String(option === control));
            ends.replaceChildren(...options.map((action) => {
              const end = document.createElement('button');
              end.type = 'button';
              end.textContent = directions[action[1]];
              end.onclick = () => addAction(action, actor);
              return end;
            }));
          }
        };
        return control;
      }));
      picker.hidden = false;
      updateControls();
    });
  }

  function analyze(mode: 1 | 2) {
    const startDepth = depth;
    request(mode, history.length ? opener : 0, (result, progress) => {
      if (result.moves.length && result.depth > startDepth) {
        depth = result.depth;
        canDeepen = result.canDeepen;
        moves.replaceChildren(...result.moves.map((move) => {
          const item = document.createElement('li');
          const direction = history.length ? `${directions[move.direction]} · ` : '';
          item.append(tileFace(move.tile), `${direction}${(move.winChance * 100).toFixed(1)}% estimated win chance`);
          return item;
        }));
        const inference = result.inferredMoves ? ' · With hand inference' : '';
        status.textContent = `Depth ${depth}${inference}${progress ? ' · Searching deeper…' : ''}`;
      } else {
        status.textContent = depth ? `Depth ${depth} · No deeper search completed.` : 'No search depth completed.';
      }
      updateControls();
    });
  }

  const buttons = new Map<number, HTMLButtonElement>();
  for (let high = 6; high >= 0; high--) {
    const column = document.createElement('div');
    for (let low = high; low >= 0; low--) {
      const id = high * (high + 1) / 2 + low;
      const control = document.createElement('button');
      control.type = 'button';
      control.append(tileFace(id));
      control.onclick = () => {
        if (hand.has(id)) hand.delete(id);
        else if (hand.size < 7) hand.add(id);
        closePicker();
        clearResults();
      };
      buttons.set(id, control);
      column.append(control);
    }
    tiles.append(column);
  }

  own.oninput = opponent.oninput = () => {
    closePicker();
    clearResults();
  };
  addOwn.onclick = () => pickMove(0);
  addOpponent.onclick = () => pickMove(1);
  addDraw.onclick = pickDraw;
  button('#close-move-picker').onclick = closePicker;
  undo.onclick = () => {
    history.pop();
    frames.length = history.length;
    position = undefined;
    closePicker();
    clearResults();
    showHistory();
    if (history.length) request(0, opener, showPosition);
  };
  form.onsubmit = (event) => {
    event.preventDefault();
    if (!depth && !submit.hidden) analyze(1);
  };
  deepenButton.onclick = () => analyze(2);
  cancelButton.onclick = () => {
    stopWorker();
    status.textContent = depth ? `Depth ${depth} · Analysis canceled.` : 'Analysis canceled.';
    updateControls();
  };

  return {
    clearResults() {
      closePicker();
      clearResults();
    },
    configure(scoreTarget: TargetScore, rule: GameEnding) {
      if (scoreTarget !== target || rule !== ending) {
        history.length = 0;
        frames = [];
        position = undefined;
        closePicker();
        clearResults();
        showHistory();
      }
      target = scoreTarget;
      ending = rule;
      own.max = opponent.max = String(target - 5);
      for (const input of [own, opponent]) {
        if (input.valueAsNumber >= target) input.value = '0';
      }
      page.querySelector('#position-rules')!.textContent =
        `Play to ${target} · ${ending === 'immediate' ? 'Standard' : 'Finish Round'}`;
      updateControls();
    },
  };
}
