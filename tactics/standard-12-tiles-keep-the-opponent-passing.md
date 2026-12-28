# Keep the opponent passing

Standard Fives to 250. The score is **165–165** and it’s your turn. The boneyard is empty, so you know the opponent’s entire hand.

- **Your hand** — [6,6], [6,4], [6,3], [6,1], [4,4], [4,3], [4,2], [3,3], [3,2], [3,1], [2,2], [2,1], [0,0]
- **Opponent’s hand** — [6,2], [6,0], [1,0]
- **Spinner** — [5,5]

Each chain is shown from the spinner outward.

| Arm | Tiles |
|---|---|
| Left | [5,2] → [2,0] → [0,5] → [5,6] |
| Right | [5,4] → [4,0] → [0,3] → [3,5] |
| Up | [5,1] → [1,1] → [1,4] |
| Down | Bare spinner arm |

The board total is 15. **What do you play?**

<details>
<summary>Solution</summary>

**[6,3] left and [6,4] left tie for best.** Neither scores immediately. Both remove the exposed six and force a pass, giving you another turn. With [6,3] left, you can follow with [3,3] left for 15 points and force another pass.

**[6,1] left scores 10 immediately**, but opens a one for the opponent’s [1,0]. They can then shed [6,0] before you jam them again. In the example continuations below, the opponent gets dominoes in both lines. The difference is how much you score while they pass and how many pips you still hold when they go out.

| Your move | Score at settlement | Estimated game win |
|---|---:|---:|
| [6,3] left or [6,4] left | 230–185 | 87.24% |
| [6,1] left | 215–200 | 59.22% |

The tempting 10-point play gives up **28.03 percentage points** of estimated game win probability. The experimental **3×256 settlement-trained Jellyfish specialist** chose it.

### Example continuations

**[6,3] left.** The opponent passes. You play [3,3] left for 15, they pass again, and you play [4,2] up. They reply [6,2] up. You play [6,4] up for 15. Over the next five plays you score another 35 while they pass. They then play [1,0], you play [2,1], and they go out with [6,0] for a 20-point bonus.

**[6,1] left.** The opponent plays [1,0], you play [4,3] up, and they play [6,0] left. You score 40 more points before they go out with [6,2] and collect a 35-point bonus.

The round continuations come from full-information search through settlement. The percentages come from the Standard win-probability table, which estimates what happens in the rest of the game.

</details>

<details>
<summary>Replay data</summary>

Source: Standard twelve-tile held-out position, seed **3101527**, record **13**. The initial round score was 155–115. The row below uses the synthetic-label format: seed, record, initial scores, opening tile, eleven draw-count/tile/direction triples, final draw count, then all 28 deal tile IDs. Tile IDs use high × (high + 1) / 2 + low. Directions 0–3 are left, right, up, and down.

~~~text
3101527 13 155 115 17 0 3 1 0 15 1 0 20 0 0 19 1 0 10 1 3 6 1 1 18 1 9 16 2 0 2 2 0 11 2 1 26 0 0 4 8 11 15 17 19 22 1 23 20 21 2 3 10 9 13 6 18 7 25 27 5 24 14 0 12 16 26
~~~

</details>
