import scala.io.StdIn

object AlchemyApp:
  val config: Config = Config(
    recipes = Map(
      "Зелье здоровья" -> Recipe("Зелье здоровья",
        Map("Красный цветок" -> 2, "Чистая вода" -> 3), "Восстанавливает 50 HP", 20),
      "Зелье силы" -> Recipe("Зелье силы",
        Map("Железный корень" -> 1, "Огненный порошок" -> 2), "Удваивает силу на 1 час", 30),
      "Зелье мудрости" -> Recipe("Зелье мудрости",
        Map("Лунный гриб" -> 3, "Звёздный мёд" -> 1), "Увеличивает интеллект на 10", 25)
    ),
    minIngredients = Map("Красный цветок" -> 1, "Чистая вода" -> 1)
  )

  val initialState: LabState = LabState(
    inventory = Map(
      "Красный цветок"   -> 2,
      "Чистая вода"      -> 3,
      "Железный корень"  -> 1,
      "Огненный порошок" -> 2,
      "Лунный гриб"      -> 1,
      "Звёздный мёд"     -> 0
    ),
    potions = List.empty,
    energy  = 60,
    journal = List("Лабораторный журнал открыт")
  )

  def putStrLn(msg: String): IO[Unit] = IO.fromEffect(println(msg))
  def putStr(msg: String): IO[Unit]   = IO.fromEffect(print(msg))
  def readLine: IO[String]            = IO.fromEffect(StdIn.readLine())

  def runState[A](st: LabState, action: State[LabState, A]): IO[(A, LabState)] =
    IO.fromEffect(action.run(st))

  case class Command(key: String, label: String, execute: LabState => IO[LabState])

  def runApp: IO[Unit] =
    def loop(st: LabState): IO[Unit] =
      val menu: List[Command] = List(
        Command("1", "Показать рецепты",   st => Commands.showRecipes(st, config)),
        Command("2", "Показать инвентарь", st => Commands.showInventory(st)),
        Command("3", "Собрать ингредиент", st => Commands.gatherIngredient(st)),
        Command("4", "Сварить зелье",      st => Commands.brewPotion(st, config)),
        Command("5", "Посмотреть журнал", st =>
          st.journal
            .foldLeft(IO.pure(()))((acc, e) => acc.flatMap(_ => putStrLn(s"  $e")))
            .map(_ => st)
        ),
        Command("6", "Отдохнуть", st =>
          runState(st, AlchemyState.rest(30)).map(_._2)
        ),
        Command("0", "Выйти", st =>
          putStrLn("бб!").map(_ => st)
        )
      )

      for
        _ <- putStrLn(s"\n Алхимическая лаба | энергия: ${st.energy}/100")
        _ <- putStrLn("Выберите действие:")
        _ <- menu.foldLeft(IO.pure(()))((acc, cmd) =>
          acc.flatMap(_ => putStrLn(s"  [${cmd.key}] ${cmd.label}"))
        )
        _ <- putStr("> ")
        input <- readLine
        _ <- menu.find(_.key == input.trim) match
          case Some(cmd) =>
            cmd.execute(st).flatMap(ns =>
              if input.trim == "0" then IO.pure(()) else loop(ns)
            )
          case None =>
            putStrLn("Неверная команда.").flatMap(_ => loop(st))
      yield ()

    loop(initialState)

  @main def main(): Unit = runApp.unsafeRun()
