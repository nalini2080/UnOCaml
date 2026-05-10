# cs3110_final_project

Authors: Bea Rose Buenaventura (brb234)
         Hasset Daniel (HSD42)
         Samantha Ahn (sa2389)
         Christina Joseph (cmj95)
         Nalini Agnihotri (na485)

# UNO
 
A multiplayer UNO game playable in the terminal, written in OCaml. Supports exactly 4 players over a local network or on the same device.
 
---
 
## How to Play
 
### Objective
Be the first player to empty your hand.
 
### On your turn
You will see:
- The **top card** of the discard pile
- Your **full hand**
- Your **playable cards** (cards legal to play this turn)
Type a card to play it, or type `draw` to draw a card. Card format examples:
 
| What you type | Card |
|---|---|
| `R5` | Red 5 |
| `B0` | Blue 0 |
| `GS` | Green Skip |
| `YR` | Yellow Reverse |
| `RD` | Red Draw Two |
| `wild` | Wild |
| `WD` | Wild Draw Four |
 
### Matching rules
A card is playable if it matches the top card by **color** or by **value**, or if it is a Wild or Wild Draw Four card.
 
### Special cards
 
| Card | Effect |
|---|---|
| **Skip** | The next player loses their turn |
| **Reverse** | Play direction flips. In a 2-player game, acts as a Skip |
| **Draw Two** | The next player draws 2 cards and is skipped |
| **Wild** | Play on anything; you choose the new color |
| **Wild Draw Four** | Play on anything; next player draws 4 and is skipped; you choose the new color |
 
### UNO Challenge
When a player is reduced to **1 card**, a UNO challenge begins:
 
1. A random word is displayed to all players (e.g. `ROCKET`)
2. **The player with UNO has 5 seconds to type the word** and press Enter
3. If they type it correctly in time — they are **safe**
4. If they fail or run out of time — they **draw 2 cards**
### Winning
The first player to play their last card wins the round. A victory message is shown to all players.
 
---
 
## Installation & Setup
 
See [install.md](install.md) for dependencies, build steps, and launch commands.
