Installing Dependencies:

opam install lwt

Building the Project:

After cloning the repository and navigating to the project root, run:

dune build

Starting a Game:

UNO supports up to 4 players. One player acts as the host and the remaining players are guests. All players must build the project before starting.

Option 1: Same Machine (Four Terminal Windows)
Open four terminal windows and navigate to the project root in all of them.

Terminal 1 — Host:

Run:
./_build/default/bin/main.exe host <port> <name1> <name2> <name3> <name4>

ex. ./_build/default/bin/main.exe host 4242 Alice Bob Carol Dave

Terminals 2, 3, and 4 — Guests:

Each guest runs (using their own name):
./_build/default/bin/main.exe join 127.0.0.1 <port> <your_name>

ex. ./_build/default/bin/main.exe join 127.0.0.1 4242 Bob
ex. ./_build/default/bin/main.exe join 127.0.0.1 4242 Carol
ex. ./_build/default/bin/main.exe join 127.0.0.1 4242 Dave


Option 2: Different Computers (Same Network)
All computers must have the project built. The host shares their local IP address with the guests.

Step 1 — Host finds their IP address:

On macOS:

ipconfig getifaddr en0

On Linux:

hostname -I

Host's Computer:

./_build/default/bin/main.exe host <port> <name1> <name2> <name3> <name4>

Guest Computers (one each):

./_build/default/bin/main.exe join <host_ip> <port> <your_name>

Important Notes:

1. Always start the host first and wait for Waiting for 3 player(s) on port … before starting any guest.

2. Guests must connect one at a time. The host will print Player connected (1/3), (2/3), and (3/3) as each guest joins. The game begins automatically once all three guests have connected.

3. The <port> can be any number between 1024 and 65535 (e.g. 4242). All players must use the same port.

4. Each guest's <your_name> must exactly match one of the names the host provided (name2, name3, or name4), in any order.

5. If connecting over a network and the connection fails, check that your firewall allows incoming connections on the chosen port.