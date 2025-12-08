## Proposal
We wish to create a go web app. We wish to have options for n by m grid size (arbitrary grid size), handicap, and a special game mode/setting called fog of war. In fog of war, a player only see their opopent's stones if said stones are located near one of their own stone. At the end of the game the server computes the score for each player.

### User guide
To start the application, navigate to the project root and run the following command in your terminal:

```bash
sbt --client
>run
```

Once the server is running, open your web browser and go to `http://localhost:8080` to access the application.

The application allows you to play the game of Go. You can select the grid size, handicap, and enable "Fog of War" mode if you want.

![App Screenshot](apps/jvm/src/main/resources/www/static/ul2025app124.png)

For a quick reminder, here are the rules of go : [Rules of Go (wikipedia)](https://en.wikipedia.org/wiki/Rules_of_Go). We use japanese rules for points counting.

### User stories
- As a player playing a move, I can use the mouse to to select the intersection I wish to play at.
- As a a player, at any point during my turn, I may either play a move, pass, or resign.
- As a player reaching the end of the game, I want to see the final score of that game.
- As a player creating a new game, I want to be able to select the grid size, the handicap, and whether I the game will have fog of war.
- As a player I can see how many stone each player has captured so far.
- As a player, I want illegal moves to be clearly indicated so that I understand why a move cannot be played.
- As a player placing a stone, I want immediate visual confirmation (stone appears, UI feedback) so I know my action was registered.
- As a player, I want a clear indication of whose turn it is at any moment.
- As a player in fog of war mode, I want a visual indication of which areas of the board I currently have visibility on.
- As a player in fog of war mode, I want unknown intersections to appear hidden or obscured so that I can distinguish between known and unknown areas.
- As a player, I want stones belonging to different players to be visually distinct.
- As a player, I want to be able to tell which move was played last.

### Requirements
- Stones should be displayed on a grid.
- Clicking an intersection (when it's you turn and the move is valid) should play a stone
- When it is not the player's turn, clicking the board does not place a stone.
- Illegal moves (suicide or Ko, depending on ruleset) should not result in stone placement and should provide feedback.
- The UI must display clearly whose turn it is.
- The system must enforce the Ko rule.
- When a group of stone has 0 liberties, it gets captured.
- After two consecutive passes, the scoring phase begins automatically.
- Selecting an n by m grid size during game creation indeed creates such a grid.
- Selecting an handicap during game creation applies said handicap.
- Selecting the fog of war option during game creation results in the creation of a fog of war game.
- When playing a fog of war game, each player may see their opopent's stones if they are close enough to one of their own.
- When a stone is placed, liberties must be recalculated for all adjacent groups.
- Captured stones contribute to the opponent's capture count.
- Captured stones should be displayed in a capture counter visible at all times.
- The UI must indicate where the last move was played.

### Roles
- Charles Dupouy and Antoine Lepin will take care of the backend.
- Elio Le Dortz will take care of the integration (including wires) and testing.
- Balthazar Golovtchiner will take care of the front end.

### Mock-ups

![](mockups/app.png)
![](mockups/start_menu.png)