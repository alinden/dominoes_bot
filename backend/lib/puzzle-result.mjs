// Walk the published solution. A legal mistake is a terminal result for rating purposes.
export function puzzleResult(position, actions) {
  for (const [index, action] of actions.entries()) {
    const [tile, direction] = action;
    const options = position.moves ?? [];
    const best = options[0];
    const move = position.active === 1
      ? best?.action[0] === tile && best.action[1] === direction ? best : undefined
      : options.find((option) => option.action[0] === tile &&
          (option.action[1] === direction || option.aliases?.includes(direction)));
    if (!move) return null;
    const correct = position.active === 1 || move.win === best.win;
    const terminal = !correct || (position.active === 0 && tile === -1) || Boolean(move.next?.outcome);
    if (terminal) return index === actions.length - 1 ? correct : null;
    if (!move.next) return null;
    position = move.next;
  }
  return null;
}
