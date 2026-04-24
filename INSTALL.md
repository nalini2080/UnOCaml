Installing Dependencies:

opam install lwt

Building the Project:

After cloning the repository and navigating to the project root, run:

dune build

Starting a Game:

Uno is a two-player game. One player acts as the host and the other as the guest. Both players must build the project before starting.

Option 1: Same Machine (Two Terminal Windows)
Open two terminal windows and navigate to the project root in both.

Terminal 1 — Host:

Run:
./_build/default/bin/main.exe host <port> <your_name> <opponent_name>

ex. ./_build/default/bin/main.exe host 4242 Alice Bob

Terminal 2 - Guest:

Run:
./_build/default/bin/main.exe join 127.0.0.1 <port> <your_name>

ex. ./_build/default/bin/main.exe join 127.0.0.1 4242 Bob


Option 2: Two Different Computers (Same Network)
Both computers must have the project built. The host shares their local IP address with the guest.

Step 1 — Host finds their IP address:

On macOS: 

ipconfig getifaddr en0

On Linux:

bashhostname -I

Host's Computer:

./_build/default/bin/main.exe host <port> <your_name> <opponent_name>

Guest's Computer:

./_build/default/bin/main.exe join <host_ip> <port> <your_name>

Important Notes:

1. Always start the host first and wait for Waiting for opponent on port …  before starting the guest.

2. The <port> can be any number between 1024 and 65535 (e.g. 4242). Make sure both players use the same port.

3. The <your_name> on the guest side must match the <opponent_name> the host provided.

4. If connecting over a network and the connection fails, check that your firewall allows incoming connections on the chosen port.