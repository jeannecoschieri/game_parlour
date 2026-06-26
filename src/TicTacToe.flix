mod TicTacToe {

    use Sys.Console.Console

    enum Cell with Eq, ToString {
        case Empty
        case X
        case O
    }

    def newBoard(rc: Region[r]): Array[Cell, r] \ r =
        Array.init(rc, _ -> Cell.Empty, 9)

    def cellToString(cell: Cell): String = match cell {
        case Cell.Empty => "."
        case Cell.X     => "X"
        case Cell.O     => "O"
    }

    def printBoard(board: Array[Cell, r]): Unit \ {Console, r} =
        def get(i) = cellToString(Array.get(i, board));
        Console.println(" ${get(0)} | ${get(1)} | ${get(2)} ");
        Console.println("---+---+---");
        Console.println(" ${get(3)} | ${get(4)} | ${get(5)} ");
        Console.println("---+---+---");
        Console.println(" ${get(6)} | ${get(7)} | ${get(8)} ")

    def readMove(board: Array[Cell, r]): Int32 \ {Console, r} =
        Console.println("Enter a cell (1-9):");
        match Console.readln() {
            case None => readMove(board)
            case Some(line) => match Int32.fromString(String.trim(line)) {
                case None =>
                    Console.println("Invalid input, please enter a number.");
                    readMove(board)
                case Some(n) if n >= 1 and n <= 9 =>
                    let idx = n - 1;
                    if (Array.get(idx, board) == Cell.Empty)
                        idx
                    else {
                        Console.println("Cell already taken, try again.");
                        readMove(board)
                    }
                case Some(_) =>
                    Console.println("Please enter a number between 1 and 9.");
                    readMove(board)
            }
        }

    def checkLine(board: Array[Cell, r], a: Int32, b: Int32, c: Int32): Option[Cell] \ r =
        let ca = Array.get(a, board);
        if (ca != Cell.Empty and ca == Array.get(b, board) and ca == Array.get(c, board))
            Some(ca)
        else
            None

    def checkWinner(board: Array[Cell, r]): Option[Cell] \ r =
        let lines = List#{(0,1,2), (3,4,5), (6,7,8), (0,3,6), (1,4,7), (2,5,8), (0,4,8), (2,4,6)};
        List.findMap(match (a, b, c) -> checkLine(board, a, b, c), lines)

    def isFull(board: Array[Cell, r]): Bool \ r =
        Array.forAll(c -> c != Cell.Empty, board)

    def nextPlayer(player: Cell): Cell = match player {
        case Cell.X => Cell.O
        case _      => Cell.X
    }

    def gameLoop(board: Array[Cell, r], player: Cell): Unit \ {Console, r} =
        printBoard(board);
        Console.println("Player ${player}'s turn.");
        let idx = readMove(board);
        Array.put(player, idx, board);
        match checkWinner(board) {
            case Some(winner) =>
                printBoard(board);
                Console.println("Player ${winner} wins!")
            case None =>
                if (isFull(board)) {
                    printBoard(board);
                    Console.println("It's a draw!")
                } else
                    gameLoop(board, nextPlayer(player))
        }

    pub def play(): Unit \ Console =
        region rc {
            let board = newBoard(rc);
            gameLoop(board, Cell.X)
        }

}
