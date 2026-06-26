mod Hangman {

    use Sys.Console.Console

    def hangmanArt(wrong: Int32): Unit \ Console = match wrong {
        case 0 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("      |");
            Console.println("      |");
            Console.println("      |");
            Console.println("      |");
            Console.println("=========")
        case 1 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println("      |");
            Console.println("      |");
            Console.println("      |");
            Console.println("=========")
        case 2 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println("  |   |");
            Console.println("      |");
            Console.println("      |");
            Console.println("=========")
        case 3 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println(" /|   |");
            Console.println("      |");
            Console.println("      |");
            Console.println("=========")
        case 4 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println(" /|\\  |");
            Console.println("      |");
            Console.println("      |");
            Console.println("=========")
        case 5 =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println(" /|\\  |");
            Console.println(" /    |");
            Console.println("      |");
            Console.println("=========")
        case _ =>
            Console.println("  +---+");
            Console.println("  |   |");
            Console.println("  O   |");
            Console.println(" /|\\  |");
            Console.println(" / \\  |");
            Console.println("      |");
            Console.println("=========")
    }

    def displayWord(word: String, guessed: List[Char]): Unit \ Console =
        let revealed = List.foldLeft(
            (acc, c) -> if (List.memberOf(c, guessed)) "${acc}${c} " else "${acc}_ ",
            "",
            String.toList(word)
        );
        Console.println(revealed)

    def isWordGuessed(word: String, guessed: List[Char]): Bool =
        List.forAll(c -> c == ' ' or List.memberOf(c, guessed), String.toList(word))

    def readLetter(guessed: List[Char]): Char \ Console =
        Console.println("Guess a letter:");
        match Console.readln() {
            case None => readLetter(guessed)
            case Some(line) =>
                let s = String.toLowerCase(String.trim(line));
                if (String.length(s) == 1) {
                    let c = String.charAt(0, s);
                    if (List.memberOf(c, guessed)) {
                        Console.println("You already guessed '${c}'!");
                        readLetter(guessed)
                    } else c
                } else {
                    Console.println("Please enter a single letter.");
                    readLetter(guessed)
                }
        }

    def getWord(): String \ Console =
        Console.println("Player 1, enter the secret word:");
        match Console.readln() {
            case None => getWord()
            case Some(w) =>
                let word = String.toLowerCase(String.trim(w));
                if (String.isEmpty(word)) {
                    Console.println("Please enter a non-empty word.");
                    getWord()
                } else word
        }

    def clearScreen(): Unit \ Console =
        List.forEach(_ -> Console.println(""), List.range(0, 40))

    def gameLoop(word: String, guessed: List[Char], wrong: Int32): Unit \ Console =
        hangmanArt(wrong);
        Console.println("");
        displayWord(word, guessed);
        let wrongLetters = List.filter(c -> not List.memberOf(c, String.toList(word)), guessed);
        let wrongStr = List.foldLeft((acc, c) -> "${acc}${c} ", "", wrongLetters);
        Console.println("Wrong (${wrong}/6): ${wrongStr}");
        Console.println("");
        if (isWordGuessed(word, guessed))
            Console.println("You won! The word was: ${word}")
        else if (wrong >= 6)
            Console.println("Game over! The word was: ${word}")
        else {
            let c = readLetter(guessed);
            let newWrong = if (List.memberOf(c, String.toList(word))) wrong else wrong + 1;
            gameLoop(word, c :: guessed, newWrong)
        }

    pub def play(): Unit \ Console =
        let word = getWord();
        clearScreen();
        Console.println("Player 2, your turn! The word has ${String.length(word)} letter(s).");
        Console.println("");
        gameLoop(word, Nil, 0)

}
