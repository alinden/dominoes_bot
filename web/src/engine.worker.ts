import type { GameOverview, GameState, Reply, Request, ReviewState } from './protocol';

interface Engine {
  cwrap(name: string, result: string | null, args: string[]): (...values: (number | string)[]) => unknown;
  _malloc(size: number): number;
  _free(pointer: number): void;
  HEAPU8: Uint8Array;
}

let engine: Engine | undefined;
let modelsLoaded = false;
let debug = false;

async function loadModels(engine: Engine, engineUrl: string) {
  const weights = await Promise.all(['opening.weights', 'specialist.weights', 'late.weights', 'win-probability.txt'].map(async (name) => {
    const response = await fetch(new URL(name, engineUrl));
    if (!response.ok) throw new Error(`Could not load ${name}.`);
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
    if (!engine.cwrap('load_neural_models', 'number', ['number', 'number', 'number', 'number'])(...pointers)) {
      throw new Error('The neural weights or win-probability table could not be loaded.');
    }
    modelsLoaded = true;
  } finally {
    for (const pointer of pointers) engine._free(pointer);
  }
}

self.onmessage = async ({ data }: MessageEvent<Request>) => {
  const send = (reply: Reply) => self.postMessage(reply);
  try {
    let accepted = true;
    if (data.type === 'start' || data.type === 'review-deep' || data.type === 'overview-scan') {
      const { engineUrl } = data;
      if (!engine) {
        const { default: createEngine } = await import(/* @vite-ignore */ engineUrl);
        engine = await createEngine({
          locateFile: (file: string) => new URL(file, engineUrl).href,
        }) as Engine;
      }
      if (!modelsLoaded) await loadModels(engine, engineUrl);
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
        if (!engine.cwrap('analyze_review', 'number', ['string', 'number'])(data.history, data.index)) {
          throw new Error('Could not reconstruct this turn for analysis.');
        }
        const json = engine.cwrap('review_state', 'string', [])();
        send({ review: JSON.parse(String(json)) as ReviewState, index: data.index });
        return;
      }
      const { settings, seed } = data;
      debug = data.debug;
      engine.cwrap('start_game', null, ['number', 'number', 'number'])(
        seed, { full: 0, fast: 1, easy: 2 }[settings.strength], Number(debug),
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
