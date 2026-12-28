# Force the last draw

Standard Fives to 250. You lead **200–155** and play next on turn 11. Both hands are visible. The last boneyard tile is [5,4], which is the only unaccounted-for tile.

- **Your hand** — [5,2], [1,0], [2,2], [0,0], [5,0], [2,1]
- **Opponent’s hand** — [1,1]
- **Spinner** — [3,3]

Each arm runs from the spinner outward. The tiles show their connected pip first.

| Arm | Tiles |
| --- | --- |
| Left | [3,0] → [0,4] → [4,3] → [3,1] → [1,6] → [6,0] → [0,2] → [2,4] → [4,4] → [4,1] → [1,5] → [5,6] → [6,3] |
| Right | [3,2] → [2,6] → [6,6] → [6,4] |
| Up | [3,5] → [5,5] |
| Down | Bare spinner arm |

## Solution

| Opening move | Estimated game win |
| --- | ---: |
| [5,0] up | 81.65% |
| [5,2] up | 76.92% |

11. [5,0] up – draw 1 tile and play [5,4] right
12. [5,2] right (+5) – pass
13. [0,0] up (+5) – pass
14. [2,2] right – pass
15. [2,1] right – [1,1] right (+5 play)

Opponent got dominoes · Final score 210–160 · 81.65% win probability

## Replay

Start both players at 155, with seat 0 opening. Tile IDs are high × (high + 1) / 2 + low. Directions 0–3 are left, right, up, and down.

```text
Deal 11 12 6 16 4 14 10 27 9 23 22 26 13 3 15 0 7 21 2 8 5 1 17 24 25 18 20 19
Replay 6/0 9/0 10/0 13/0 draw draw draw 7/0 22/0 draw 21/0 3/0 12/0 draw draw 8/1 14/0 23/1 11/0 27/1 16/0 26/0 draw draw draw draw 24/0 draw 25/1 draw 18/2 draw 20/2
```
