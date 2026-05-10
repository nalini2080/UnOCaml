Authors: 
Bea Rose Buenaventura (brb234)
Hasset Daniel (hsd42)
Samantha Ahn (sa2389)
Christina Joseph (cmj95)
Nalini Agnihotri (na485)

Nalini:

I worked on matching the feature value to the number, but faced some issues with type matching and implementation of filtering out playable cards. So I asked Claude to help with this and ensure my functions were working correctly. I also needed help with formatting what to print to the terminal so I asked Claude for help with this. 

I asked ChatGPT to help me with formatting for test cases and with adding printer arguments. 

I was having a lot of issues with implementing bisect, so I asked Claude why it kept saying it couldn't locate the tests, after some help, I realized that there was a warning in the game logic file so I was able to fix that. Then, I tried to get our code coverage up to a higher amount so I asked Claude for help, it suggested that I get rid of some of the coverage count for functions that were very difficult to test, so I did and I asked Claude for ideas and debugging for test cases. 

I also asked Claude to help me add printer arguments and update my test cases to not print out values when testing. I also asked Claude for help with making my bisect coverage increase for game. 

Bea:

I implemented the concurrency aspect of the assignment. After implementing network.ml and protocol.ml, I worked on main.ml. I got a few errors as main.ml would not run after calling dune build. I was getting an unbound module error. I asked Claude why it was not working and it send I did not have open Uno at the top of main.ml.

I tried running the game on two different terminal windows. After the guest/second player connected, it would immediately disconnect. I asked for help on Claude and it recommended that I used Lwt_unix.sleep after the guest connects.

Hasset:

I worked on creating the cards and inilizing the deck. The deck is made up with 2 of each number from 1-9 per color and I asked Claude for help creating a that function and adding it to a deck. I also worked on creating plus 2 and plus 4 cards and created the wild card and I asked claude to help me better understand the turn system as I was having trouble allowing the player to select the next color to be played and it helped me edit by chooseColor type in protocool.ml

Samantha:

I worked on initializing the gamestate file, and implemented functions such as shuffling, dealing cards, and initializing the game. I asked claude for inspiration on how to best split up the functions, and brainstorming what was essential for a gamestate file. In addition, I asked claude to help me with test cases, particularly for testing concurrency, for example opening the Lwt.Infix module in the test file.

Bea: 

I asked Claude to proofread what I wrote for INSTALL.md and README.md. Claude recommended using the the hashtags for organizaiton.

Christina: 

I asked Claude to help me implement a specialized challenge where the player has a few seconds to type a random word in place of calling Uno, before they have to draw cards. I 

I also asked Claude to help me with using ANSITerminal to color the wordle colors. This feature was especially difficult so I asked it for ideas on how to implement this and how to debug this. 

Additionally, I asked Claude for help with making the code not case-sensitive. 