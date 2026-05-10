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
 
## Option 1: Hosting a Game on Same Device (4 terminal windows)
 
Open four terminals and nagivate to the project root. Run Terminal 1 first, then the others in any order. The game starts automatically once all four players have joined.
 
**Terminal 1 (host):**

./_build/default/bin/main.exe host <port> <name1> <name2> <name3> <name4>

ex. ./_build/default/bin/main.exe host 4242 Alice Bob Carol Dave
 
**Terminal 2, 3, and 4 (guests):**
```
./_build/default/bin/main.exe join 127.0.0.1 <port> <your_name>
```

ex. ./_build/default/bin/main.exe host 4242 Bob
ex. ./_build/default/bin/main.exe host 4242 Carol
ex. ./_build/default/bin/main.exe host 4242 Dave

## Option 2: Hosting a Game on 4 Separate Devices

**Step 1 — Host finds their IP address:**

On macOS: 

ipconfig getifaddr en0

On Linux:

hostname -I

**Step 2 - Host initializes game and guests join:**

**Host's Computer:**

./_build/default/bin/main.exe host <port> <name1> <name2> <name3> <name4>

**Guest Computers (one each):**

./_build/default/bin/main.exe join <host_ip> <port> <your_name>

**Important Notes:**

1. Always start the host first and wait for Waiting for 3 player(s) on port … before starting any guest.

2. Guests must connect one at a time. The host will print Player connected (1/3), (2/3), and (3/3) as each guest joins. The game begins automatically once all three guests have connected.

3. The <port> can be any number between 1024 and 65535 (e.g. 4242). All players must use the same port.

4. Each guest's <your_name> must exactly match one of the names the host provided (name2, name3, or name4), in any order.

5. If connecting over a network and the connection fails, check that your firewall allows incoming connections on the chosen port.