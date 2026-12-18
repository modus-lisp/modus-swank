# modus-swank

The swank backend for [Modus](https://github.com/modus-lisp/modus): what an editor's Lisp
mode needs from the Lisp it talks to.

Swank is the server half of SLIME. Lem's Lisp mode talks to micros, Lem's fork of swank.
Each one picks a backend file by implementation feature. Modus matches none of them, so
each loads only its portable files. This system supplies the rest from one source file,
`backend.lisp`. That file is read into whichever backend package the host has.

## Systems

- `modus-swank/micros`: micros with the Modus backend. Load it in place of `micros`.
  Lem's Lisp mode on Modus (glass-apps' `glass-apps/lem-lisp`) depends on it.
- `modus-swank/micros-prelude`: what micros asks of a backend while it loads: the Gray
  stream package, locks, and a MOP package. `modus-swank/micros` loads it first.
- `modus-swank`: the same as `modus-swank/micros`.

## Use

```lisp
(asdf:load-system "modus-swank/micros")
(micros:create-server :port 4005 :style :spawn)   ; bare x64: threads share the heap
(micros:create-server :port 4005 :style nil)      ; hosted: one thread serves
```

On a hosted Modus, threads share no heap, so the server runs with `:style nil`.
`preferred-communication-style` reports this.

## What works

- Connection info, evaluation, output capture, completion, describe, compile string/file.
- Threads, mailboxes and locks, on SB-THREAD.
- Sockets, on SB-BSD-SOCKETS. The bare TCP stack answers 127.0.0.1 in memory.
- Backtraces, as frame names.

## Not yet

- Frame locals, restarting frames and stepping: Modus has no frame objects yet.
- Lambda lists for ordinary functions, and source locations (`M-.`): Modus records them
  only for generic functions.
- Profiling, cross-reference (who-calls), image saving.
- A `swank` (SLIME) prelude. The backend file is written for both hosts; only micros'
  prelude exists.
