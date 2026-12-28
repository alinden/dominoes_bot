import type { Action, BoardPosition, GameState } from './protocol';

type Pips = [number, number];
type Vector = [number, number];
interface Tile {
  x: number;
  y: number;
  width: number;
  height: number;
  pips: Pips;
}
type End = [x: number, y: number, dx: number, dy: number];
const axes: Vector[] = [[-1, 0], [1, 0], [0, -1], [0, 1]];
const startingSize = 4;
const placementTargetSize = 1.25;
const pipsById = Array.from({ length: 7 }, (_, high) =>
  Array.from({ length: high + 1 }, (_, low): Pips => [high, low])).flat();
const spots = [
  [], [4], [0, 8], [0, 4, 8], [0, 2, 6, 8], [0, 2, 4, 6, 8], [0, 2, 3, 5, 6, 8],
];

export function tileFace(id: number) {
  return face(pipsById[id]);
}

function face(pips: Pips | undefined, vertical = false) {
  const element = document.createElement('span');
  element.className = `domino${vertical ? ' vertical' : ''}`;
  element.role = 'img';
  element.setAttribute('aria-label', pips ? `${pips[0]}–${pips[1]}` : 'Hidden tile');
  if (!pips) element.classList.add('face-down');
  else for (const value of pips) {
    const half = document.createElement('span');
    half.className = 'domino-half';
    for (const spot of spots[value]) {
      const pip = document.createElement('span');
      pip.className = 'pip';
      pip.style.gridArea = `${Math.floor(spot / 3) + 1} / ${spot % 3 + 1}`;
      half.append(pip);
    }
    element.append(half);
  }
  return element;
}

function layout(state: BoardPosition, preferredWidth: number, preferredHeight: number, narrow: boolean, padding: number) {
  const chains = state.chains.map((chain) => [...chain].reverse());
  const anchor = pipsById[state.spinner] ?? chains[0].shift();
  if (!anchor) return;
  const spinner = state.spinner >= 0;
  const center: Tile = { x: 0, y: 0, width: spinner ? 1 : 2, height: spinner ? 2 : 1, pips: anchor };
  const armOrder = chains.map((_, arm) => arm);
  // Route the longest chain last on narrow screens, when the space it must avoid is known.
  if (narrow) armOrder.sort((a, b) => chains[a].length - chains[b].length);
  function bounds(tiles: Tile[]) {
    const left = Math.min(...tiles.map((t) => t.x - t.width / 2));
    const right = Math.max(...tiles.map((t) => t.x + t.width / 2));
    const top = Math.min(...tiles.map((t) => t.y - t.height / 2));
    const bottom = Math.max(...tiles.map((t) => t.y + t.height / 2));
    const width = Math.max(startingSize, right - left + padding);
    const height = Math.max(startingSize, bottom - top + padding);
    return { left: (left + right - width) / 2, top: (top + bottom - height) / 2, width, height };
  }

  interface Route {
    tiles: Tile[];
    ends: End[];
    bends: number;
    near: number;
    endOverlaps: number;
    endNear: number;
    cost: number;
  }

  function compareRoutes(a: Route, b: Route) {
    return a.endOverlaps - b.endOverlaps || a.cost - b.cost;
  }

  function route(allowBends: boolean) {
    let routes: Route[] = [{ tiles: [center], ends: [], bends: 0, near: 0, endOverlaps: 0, endNear: 0, cost: 0 }];
    for (const arm of armOrder) {
      const chain = chains[arm];
      const [ax, ay] = axes[arm];
      let choices = routes.map((r) => ({ ...r, dx: ax, dy: ay, px: ax * center.width / 2, py: ay * center.height / 2 }));
      for (const [index, [outer, inner]] of chain.entries()) {
        const turns = allowBends && index >= (narrow ? 1 : 2) ? [0, -1, 1] : [0];
        choices = choices.flatMap((choice) => turns.flatMap((bend) => {
          let { dx, dy, px, py } = choice;
          const double = outer === inner;
          const corner = bend !== 0;
          if (corner) {
            // A turning double sits across the outer half of the previous tile.
            // For a regular tile, its inner half touches the previous tile's end.
            const offset = double ? -.5 : .5;
            px += dx * offset;
            py += dy * offset;
            [dx, dy] = [-dy * bend, dx * bend];
            if (double) {
              px += dx / 2;
              py += dy / 2;
            }
          }
          const vertical = double ? dx !== 0 : dy !== 0;
          const reach = double || corner ? .5 : 1;
          const tile: Tile = {
            x: px + dx * reach, y: py + dy * reach,
            width: vertical ? 1 : 2, height: vertical ? 2 : 1,
            pips: dx < 0 || dy < 0 ? [outer, inner] : [inner, outer],
          };
          const previous = index === 0 ? center : choice.tiles.at(-1);
          let near = choice.near;
          for (const other of choice.tiles) {
            const xGap = Math.abs(other.x - tile.x) - (other.width + tile.width) / 2;
            const yGap = Math.abs(other.y - tile.y) - (other.height + tile.height) / 2;
            if (xGap < 0 && yGap < 0) return [];
            // Keep unrelated branches visibly apart, even when they just touch at a corner.
            if (other !== previous && Math.hypot(Math.max(0, xGap), Math.max(0, yGap)) < .25) near++;
          }
          const tiles = [...choice.tiles, tile];
          const bends = choice.bends + Number(corner);
          const { width, height } = bounds(tiles);
          const overflow = Math.max(1, width / preferredWidth, height / preferredHeight);
          const endReach = corner && !double ? 1 : reach;
          const endX = tile.x + dx * endReach;
          const endY = tile.y + dy * endReach;
          let { endOverlaps, endNear } = choice;
          if (index === chain.length - 1) {
            choice.ends.forEach((end, otherArm) => {
              // Bare spinner arms meet at the spinner by design.
              if (!end || !chains[otherArm].length) return;
              const [x, y] = end;
              const gap = Math.max(Math.abs(x - endX), Math.abs(y - endY)) - placementTargetSize;
              if (gap < 0) endOverlaps++;
              else if (gap < .25) endNear++;
            });
          }
          const cost = (narrow ? 48 : 12) * overflow + 3 * near + 8 * endNear
            + bends / 2 + (width + height) / 12;
          return [{ ...choice, tiles, bends, near, endOverlaps, endNear, cost, dx, dy, px: endX, py: endY }];
        })).sort(compareRoutes).slice(0, narrow ? 96 : 48);
      }
      routes = choices.map(({ px, py, ...choice }) => {
        const ends = [...choice.ends];
        ends[arm] = [px, py, choice.dx, choice.dy];
        return { ...choice, ends };
      });
    }
    return routes[0];
  }

  const bent = route(true);
  const straight = !bent || bent.endOverlaps > 0 ? route(false) : undefined;
  const best = bent && straight ? (compareRoutes(bent, straight) <= 0 ? bent : straight) : bent ?? straight;
  if (best) return { tiles: best.tiles, ends: best.ends, ...bounds(best.tiles) };
}

const reviewBoards = new WeakMap<HTMLElement, {
  table: HTMLElement;
  state: GameState;
  arrangement: ReturnType<typeof layout>;
}>();

function positionTile(element: HTMLElement, tile: Tile, width: number, height: number, left: number, top: number) {
  element.style.left = `${(tile.x - tile.width / 2 - left) / width * 100}%`;
  element.style.top = `${(tile.y - tile.height / 2 - top) / height * 100}%`;
  element.style.width = `${tile.width / width * 100}%`;
  element.style.height = `${tile.height / height * 100}%`;
}

export function previewBoardMove(root: HTMLElement, action?: Action) {
  root.querySelector('.review-preview-tile')?.remove();
  const board = reviewBoards.get(root);
  if (!board || !action || action[0] < 0) return;
  const [id, direction] = action;
  const { table, state, arrangement } = board;
  const [high, low] = pipsById[id];
  const double = high === low;
  const { width, height, left, top } = arrangement ??
    { width: startingSize, height: startingSize, left: -startingSize / 2, top: -startingSize / 2 };
  let tile: Tile = { x: 0, y: 0, width: double ? 1 : 2, height: double ? 2 : 1, pips: [high, low] };
  if (arrangement) {
    const [x, y, dx, dy] = arrangement.ends[direction];
    const inner = state.spinner < 0 && direction === 1
      ? state.chains[0].at(-1)?.[1]
      : state.chains[direction][0]?.[0] ?? pipsById[state.spinner]?.[0];
    const outer = inner === high ? low : high;
    const matching = inner ?? low;
    const placements = [0, -1, 1].map((bend): Tile => {
      const [vx, vy] = bend ? [-dy * bend, dx * bend] : [dx, dy];
      const offset = bend ? double ? -.5 : .5 : 0;
      const reach = bend && double ? 1 : bend || double ? .5 : 1;
      const vertical = double ? vx !== 0 : vy !== 0;
      return {
        x: x + dx * offset + vx * reach, y: y + dy * offset + vy * reach,
        width: vertical ? 1 : 2, height: vertical ? 2 : 1,
        pips: vx < 0 || vy < 0 ? [outer, matching] : [matching, outer],
      };
    });
    tile = placements.find((p) => arrangement.tiles.every((other) =>
      Math.abs(p.x - other.x) >= (p.width + other.width) / 2 ||
      Math.abs(p.y - other.y) >= (p.height + other.height) / 2)) ?? placements[0];
  }
  const element = face(tile.pips, tile.height > tile.width);
  element.classList.add('review-preview-tile');
  positionTile(element, tile, width, height, left, top);
  table.append(element);
}

function createTable(viewport: HTMLElement, state: BoardPosition, review: boolean, growVertically = false) {
  const table = document.createElement('div');
  table.className = 'tile-table';
  table.setAttribute('aria-label', 'Domino board');
  const tileUnit = parseFloat(getComputedStyle(viewport).getPropertyValue('--tile-unit'))
    * parseFloat(getComputedStyle(document.documentElement).fontSize);
  const narrow = matchMedia('(max-width: 36rem)').matches;
  const heightBudget = narrow ? .78 : .52;
  // Keep enough space for the part of a placement target beyond the end tile.
  const padding = growVertically ? placementTargetSize + .25 : review ? 4.2 : narrow ? 1.5 : 2;
  const arrangement = layout(state, (viewport.clientWidth - 2) / tileUnit,
    Math.max(startingSize, window.innerHeight * (growVertically ? 1 : heightBudget) / tileUnit), narrow, padding);
  const width = arrangement?.width ?? startingSize;
  const height = arrangement?.height ?? startingSize;
  table.style.aspectRatio = `${width} / ${height}`;
  const minHeightWidth = startingSize * width / height;
  const viewportHeightWidth = 100 * heightBudget * width / height;
  table.style.width = growVertically
    ? `min(100%, calc(${width} * var(--tile-unit)))`
    : `min(100%, calc(${width} * var(--tile-unit)), max(calc(${minHeightWidth} * var(--tile-unit)), ${viewportHeightWidth}vh))`;
  if (arrangement) {
    const { tiles, left, top } = arrangement;
    for (const [index, tile] of tiles.entries()) {
      const element = face(tile.pips, tile.height > tile.width);
      const high = Math.max(...tile.pips);
      const id = high * (high + 1) / 2 + Math.min(...tile.pips);
      if (index === 0 && state.spinner >= 0) element.classList.add('spinner-tile');
      else if (id === state.lastPlayed) element.classList.add('last-played-tile');
      positionTile(element, tile, width, height, left, top);
      table.append(element);
    }
  }
  return { table, arrangement, width, height };
}

export function renderBoardSnapshot(viewport: HTMLElement, state: BoardPosition) {
  viewport.replaceChildren(createTable(viewport, state, true).table);
}

export function renderBoard(root: HTMLElement, state: GameState, review = false, opponent = 'Bonefish', growVertically = false) {
  if (!review) reviewBoards.delete(root);
  if (!root.firstChild) {
    for (const className of ['tile-hand bot-hand', 'tile-hand boneyard', 'table-viewport', 'tile-hand human-hand']) {
      const row = document.createElement('div');
      row.className = className;
      root.append(row);
    }
  }
  const [robot, boneyard, viewport, human] = Array.from(root.children) as HTMLElement[];
  const showTiles = (row: HTMLElement, name: string, hand: number[], interactive = false) => {
    const label = document.createElement('strong');
    label.textContent = name;
    row.replaceChildren(label, ...hand.map((id) => {
      const tile = face(pipsById[id]);
      if (!interactive) return tile;
      const button = document.createElement('button');
      button.type = 'button';
      button.className = 'tile-pick';
      button.dataset.tile = String(id);
      button.disabled = true;
      button.setAttribute('aria-label', `Play ${pipsById[id].join('–')}`);
      button.append(tile);
      return button;
    }));
  };
  showTiles(robot, `${opponent}${state.active === 1 ? '*' : ''} (${state.botScore})`, state.botHand);
  showTiles(boneyard, 'Boneyard', Array<number>(state.boneyard).fill(-1));
  showTiles(human, `You${state.active === 0 ? '*' : ''} (${state.humanScore})`, state.humanHand, true);

  const position = JSON.stringify([state.spinner, state.chains, state.lastPlayed, review]);
  if (viewport.dataset.position === position) return;
  viewport.dataset.position = position;
  const { table, arrangement, width, height } = createTable(viewport, state, review, growVertically);
  const ends = arrangement?.ends ?? [[0, 0]];
  ends.forEach(([x, y], direction) => {
    const target = document.createElement('button');
    target.type = 'button';
    target.className = 'drop-end';
    target.dataset.direction = String(direction);
    target.setAttribute('aria-label', arrangement ? `Play on the ${['left', 'right', 'up', 'down'][direction]} end` : 'Start the round here');
    target.style.left = arrangement ? `${(x - arrangement.left) / arrangement.width * 100}%` : '50%';
    target.style.top = arrangement ? `${(y - arrangement.top) / arrangement.height * 100}%` : '50%';
    target.style.width = `${100 * placementTargetSize / width}%`;
    target.style.height = `${100 * placementTargetSize / height}%`;
    target.hidden = true;
    table.append(target);
  });
  viewport.replaceChildren(table);
  if (review) reviewBoards.set(root, { table, state, arrangement });
}
