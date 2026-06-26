use Sys.Console.Console

def printMenu(): Unit \ Console =
    Console.println("╔═══════════════════════════════════════════════╗");
    Console.println("║                                               ║");
    Console.println("║       ♠   G A M E   P A R L O U R   ♠         ║");
    Console.println("║                                               ║");
    Console.println("║   X │ O │                   +---+             ║");
    Console.println("║  ───┼───┼───                |   |             ║");
    Console.println("║     │ X │                   O   |             ║");
    Console.println("║  ───┼───┼───               /|\\  |             ║");
    Console.println("║   O │   │ X                / \\  |             ║");
    Console.println("║                                 |             ║");
    Console.println("║                            =====+             ║");
    Console.println("║                                               ║");
    Console.println("║    [1] Tic-tac-toe       [2] Hangman          ║");
    Console.println("║                                               ║");
    Console.println("╚═══════════════════════════════════════════════╝")

def menu(): Unit \ Console =
    printMenu();
    match Console.readln() {
        case None => ()
        case Some(line) => match String.trim(line) {
            case "1" => TicTacToe.play()
            case "2" => Hangman.play()
            case _ =>
                Console.println("Please enter 1 or 2.");
                menu()
        }
    }

def main(): Unit \ IO =
    Sys.Console.runWithIO(() -> menu())
