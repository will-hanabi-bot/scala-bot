# Conventions

The bot can play with the Reactor 1.0, Referential Sieve and H-Group convention sets. However, some individual conventions are not implemented yet or are modified slightly.

### Reactor 1.0

[Reactor 1.0](https://hanabi.wiki/conventions/reactor-1) only supports 3-player games. The following conventions are modified or not implemented:

- A strike resets all queued information, but not any conventional information before that.
- *Bluffs* are not implemented.
- *Elimination* is not implemented.
- All players erase their *Zero Clue State* note as soon as any action is taken at one clue, even their own.
	- The *Scream Discard* convention in ZCS is not implemented.
- *Endgame Double Play Tech* is not implemented.

### Referential Sieve

Most of the basic and advanced [Referential Sieve](https://hackmd.io/Ui6LXAK3TdC7AKSDcN20PQ?view) conventions are supported, but not any of the expert conventions. The following conventions are modified or not implemented:

- Only *Single Finesses* are supported. *Reverse Finesses* (by recluing a card) are also supported.
- *Loaded Play Clues* are right-referential instead of direct.
- Elimination from a *Useful Discard* is not implemented.

### Referential Sieve (2-player)

A [modified version of Referential Sieve](https://willflame.github.io/rs-docs/) is played for 2-player games, at level 6. It is on by default and cannot be disabled. The following conventions are modified or not implemented:

### Level 2

- *Precedence Between Prompts and Finesses* is not implemented.
- *Differentiating a Bluff and a Finesse* is not implemented.

### Level 4

- *Locked Direct Discard Clues* are not implemented.

### Level 5

- *Starting Hand Stalls* are not implemented.
- *7-after-8 Stalls* are not implemented.
- *Bomb Lock*, *Scream Lock*, *Sacrifice Unlock* and *Sacrifice Scream Lock* are not implemented.

### Level 6
- *Elimination Notes* are not implemented.
- *Trash Order Chop Move* is not implemented.

## H-Group

[H-Group](https://hanabi.github.io/) is supported up to level 14. The following conventions are modified or not implemented:

### Level 2

- *What To Do After A Strike* is not implemented.
- *Wrong Prompt* is not implemented.

### Level 4

- *Critical Discards after a Chop Move (Mistake)* is not implemented.

### Level 12

- *Context* is not implemented, except in the version of *Stale 1's* detailed below.
- *Stale 1's* only applies after someone ends the *Early Game*.
	- All cards in everyone's hands except the discarder are marked stale.
	- To keep things consistent, Bob must clue useful 1's in Alice's hand **even if he has *Permission To Discard***. Otherwise, Alice's cards will be marked stale.

### Level 13

- *The Good Touch Bluff* is not implemented.


### H-Group (2-player)

A [modified version of H-Group](https://hackmd.io/@WillFlame/B1pxtbYE1l) can be played for 2-player games, by using e.g. `/settings HGroup14 2p`. The following conventions are modified or not implemented:

- The *Early Game* is off.
	- A clue touching a 5 that is 1-away from chop is always a *5's Chop Move*.
- *Double Discard Avoidance* is off.
- *The Flush Clue* is on.
- *The Fill-In Bluff* is on.
- *Tempo Change* is on.
