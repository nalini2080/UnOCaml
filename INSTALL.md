# Installation & Setup
 
## Requirements
 
- OCaml (>= 4.14)
- opam
- The following opam packages:
  - `lwt`
  - `lwt_ppx`
  - `ANSITerminal`
  - `bisect_ppx` (for coverage instrumentation)
Install dependencies with:
 
```
opam install lwt lwt_ppx ANSITerminal bisect_ppx
```
 
---
 
## Building
 
From the project root:
 
```
dune build
```
 
---
 
## Option 1: Hosting a Game on same device (4 terminal windows)
 
Open four terminals and nagivate to the project root. Run Terminal 1 first, then the others in any order. The game starts automatically once all four players have joined.
 
**Terminal 1 (host):**
```
./_build/default/bin/main.exe host 8080 Alice Bob Charlie Dave
```
 
**Terminal 2:**
```
./_build/default/bin/main.exe join 127.0.0.1 8080 Bob
```
 
**Terminal 3:**
```
./_build/default/bin/main.exe join 127.0.0.1 8080 Charlie
```
 
**Terminal 4:**
```
./_build/default/bin/main.exe join 127.0.0.1 8080 Dave
```
 
You can replace `Alice`, `Bob`, `Charlie`, and `Dave` with any names you like. The names in the host command determine turn order. The port `8080` can be changed as long as it matches across all terminals.