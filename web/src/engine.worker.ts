import type { GameEnding, GameOverview, GameState, OpeningAnalysis, Reply, Request, ReviewState, Settings } from './protocol';

interface Engine {
  cwrap(name: string, result: string | null, args: string[]): (...values: (number | string)[]) => unknown;
  _malloc(size: number): number;
  _free(pointer: number): void;
  HEAPU8: Uint8Array;
}

let engine: Engine | undefined;
let loadedEnding: GameEnding | undefined;
let debug = false;

const opponentIds = { fast: 1, jellyfish: 2 } as const;
let loadedRankerEnding: GameEnding | undefined;
let jellyfishLoaded = false;
let latePublicLoaded = false;

async function withModelData(engine: Engine, urls: URL[], load: (pointers: number[]) => unknown) {
  const weights = await Promise.all(urls.map(async (url) => {
    const response = await fetch(url);
    if (!response.ok) throw new Error(`Could not load ${url.pathname.split('/').at(-1)}.`);
    return new Uint8Array(await response.arrayBuffer());
  }));
  const pointers: number[] = [];
  try {
    for (const bytes of weights) {
      const pointer = engine._malloc(bytes.length + 1);
      if (!pointer) throw new Error('Could not allocate engine data.');
      pointers.push(pointer);
      engine.HEAPU8.set(bytes, pointer);
      engine.HEAPU8[pointer + bytes.length] = 0;
    }
    if (!load(pointers)) throw new Error('The engine model files could not be loaded.');
  } finally {
    for (const pointer of pointers) engine._free(pointer);
  }
}

async function loadModels(engine: Engine, engineUrl: string, ending: GameEnding) {
  const assetRoot = ending === 'immediate' ? new URL('immediate/', engineUrl) : engineUrl;
  const urls = ['opening.weights', 'specialist.weights', 'late.weights', 'win-probability.txt']
    .map((name) => new URL(name, assetRoot));
  await withModelData(engine, urls, (pointers) =>
    engine.cwrap('load_neural_models', 'number', Array(5).fill('number'))(
      ...pointers, Number(ending === 'immediate'),
    ));
  loadedEnding = ending;
}

async function loadOpponent(engine: Engine, engineUrl: string, opponent: Settings['strength'], ending: GameEnding) {
  if (opponent === 'jellyfish' ? jellyfishLoaded : loadedRankerEnding === ending) return;
  const names = opponent === 'jellyfish'
    ? ['jellyfish-opening.weights', 'jellyfish-one.weights', 'jellyfish-later.weights'] : [ending === 'immediate' ? 'bonefish-gru.weights' : 'bonefish-finish-round-gru.weights'];
  await withModelData(engine, names.map((name) => new URL(`../bots/${name}`, engineUrl)), (pointers) => {
    const load = engine.cwrap('load_opponent_models', 'number', Array(4).fill('number'));
    return opponent === 'jellyfish' ? load(...pointers, 0) : load(0, 0, 0, pointers[0]);
  });
  if (opponent === 'jellyfish') jellyfishLoaded = true;
  else loadedRankerEnding = ending;
}

self.onmessage = async ({ data }: MessageEvent<Request>) => {
  const send = (reply: Reply) => self.postMessage(reply);
  try {
    let accepted = true;
    if (data.type === 'start' || data.type === 'analyze-position' ||
        data.type === 'review-deep' || data.type === 'overview-scan' || data.type === 'puzzle-mistake') {
      const { engineUrl } = data;
      if (!engine) {
        const { default: createEngine } = await import(/* @vite-ignore */ engineUrl);
        engine = await createEngine({
          locateFile: (file: string) => new URL(file, engineUrl).href,
          onPositionDepth: (json: string) => send({ opening: JSON.parse(json), progress: true }),
        }) as Engine;
      }
      const ending = data.type === 'start' ? data.settings.ending
        : data.type === 'puzzle-mistake' ? 'immediate'
        : data.type === 'analyze-position' ? data.ending
        : /^target\s+\d+\s+immediate\s/.test(data.history) ? 'immediate' : 'finish-round';
      if (loadedEnding !== ending) await loadModels(engine, engineUrl, ending);
      if (data.type === 'puzzle-mistake') {
        const result = engine.cwrap('analyze_puzzle_mistake', 'string', ['string', 'number', 'number'])(
          data.replay, ...data.action,
        );
        if (!result) throw new Error('Could not complete the continuation.');
        send({ puzzleComparison: JSON.parse(String(result)) });
        return;
      }
      await loadOpponent(engine, engineUrl, 'fast', ending);
      if (data.type === 'start' && ending === 'immediate' && !latePublicLoaded) {
        await withModelData(engine, [new URL('../bots/jellyfish-late.weights', engineUrl)], ([weights]) =>
          engine!.cwrap('load_late_public_model', 'number', ['number'])(weights));
        latePublicLoaded = true;
      }
      if (data.type === 'analyze-position') {
        const result = engine.cwrap('analyze_position', 'string',
          ['number', 'number', 'number', 'string', 'string', 'number', 'number', 'number'])(
          data.target, ...data.scores, data.hand.join(' '), data.history.flat().join(' '),
          data.opener, data.mode, data.comparisonDepth,
        );
        if (!result) throw new Error('Could not read this position.');
        send({ opening: JSON.parse(String(result)) as OpeningAnalysis });
        return;
      }
      if (data.type === 'overview-scan') {
        if (!engine.cwrap('load_review_history', 'number', ['string'])(data.history)) {
          throw new Error('Could not load the game for analysis.');
        }
        const analyze = engine.cwrap('overview_decision', 'number', ['number', 'number']);
        const state = engine.cwrap('review_state', 'string', []);
        const analyzeDecision = (index: number, recheck: boolean) => {
          if (!analyze(index, Number(recheck))) throw new Error('Could not analyze a replay decision.');
          const review = JSON.parse(String(state())) as ReviewState;
          send({ review, index });
          return review;
        };
        const uncertain = data.decisions.filter((index) => {
          const review = analyzeDecision(index, false);
          return review.judgment?.result === 'uncertain' && review.canDeepen;
        });
        for (const [i, index] of uncertain.entries()) {
          send({ overviewRechecksRemaining: uncertain.length - i });
          analyzeDecision(index, true);
        }
        send({ overviewRechecksRemaining: 0 });
        return;
      }
      if (data.type === 'review-deep') {
        if (!engine.cwrap('analyze_review', 'number', ['string', 'number'])(
          data.history, data.index,
        )) {
          throw new Error('Could not reconstruct this turn for analysis.');
        }
        const json = engine.cwrap('review_state', 'string', [])();
        send({ review: JSON.parse(String(json)) as ReviewState, index: data.index });
        return;
      }
      const { settings, seed } = data;
      const opponent = ending === 'finish-round' ? 'fast' : settings.strength;
      if (ending === 'immediate') await loadOpponent(engine, engineUrl, 'jellyfish', ending);
      debug = data.debug;
      engine.cwrap('start_game', null, ['number', 'number', 'number', 'number'])(
        seed, opponentIds[opponent], Number(debug), settings.target,
      );
    } else {
      if (!engine) throw new Error('Start a game first.');
      if (data.type === 'overview') {
        const json = engine.cwrap('review_overview', 'string', [])();
        const overview = JSON.parse(String(json)) as GameOverview;
        const history = String(engine.cwrap('review_history', 'string', ['number'])(overview.count - 1));
        send({ overview, history });
        return;
      }
      if (data.type === 'review' || data.type === 'review-step') {
        if (data.type === 'review') {
          if (!engine.cwrap('open_review', 'number', ['number'])(data.index)) {
            throw new Error('Could not open this replay turn.');
          }
        } else {
          engine.cwrap('deepen_review', null, [])();
        }
        const json = engine.cwrap('review_state', 'string', [])();
        const review = JSON.parse(String(json)) as ReviewState;
        const history = review.done && review.canDeepen
          ? String(engine.cwrap('review_history', 'string', ['number'])(data.index)) : undefined;
        send({ review, index: data.index, history });
        return;
      }
      if (data.type === 'advance') {
        const start = performance.now();
        const minimum = Number(engine.cwrap('advance_game', 'number', [])());
        const wait = minimum - (performance.now() - start);
        if (wait > 0) await new Promise<void>((resolve) => setTimeout(resolve, wait));
      }
      if (data.type === 'play') {
        accepted = Boolean(engine.cwrap('play_action', 'number', ['number', 'number'])(...data.action));
      }
    }
    const json = engine.cwrap('game_state', 'string', [])();
    if (debug) {
      const log = String(engine.cwrap('take_decision_log', 'string', [])());
      if (log) console.log(log.trimEnd());
    }
    send({ state: JSON.parse(String(json)) as GameState, accepted, action: data.type });
  } catch (error) {
    send({ error: error instanceof Error ? error.message : String(error) });
  }
};
