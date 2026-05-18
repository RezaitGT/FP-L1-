import scala.io.StdIn

object Commands:
  private def putStrLn(msg: String): IO[Unit] = IO.fromEffect(println(msg))
  private def putStr(msg: String): IO[Unit]   = IO.fromEffect(print(msg))
  private def readLine: IO[String]            = IO.fromEffect(StdIn.readLine())

  private def runState[A](st: LabState, action: State[LabState, A]): IO[(A, LabState)] =
    IO.fromEffect(action.run(st))

  //  показать рецепты
  def showRecipes(st: LabState, config: Config): IO[LabState] =
    config.recipes.values.toList
      .foldLeft(IO.pure(()))((acc, r) =>
        val status = if AlchemyReader.canBrew(st.inventory, r.name).run(config) then "+" else "-"
        val effect = AlchemyReader.effectPreview(r.name).run(config)
        acc.flatMap(_ => putStrLn(s"  [$status] ${r.name} | $effect | энергия: ${r.energyCost}"))
      )
      .map(_ => st)

  //  показать инвентарь
  def showInventory(st: LabState): IO[LabState] =
    st.inventory.toList
      .foldLeft(IO.pure(()))((acc, p) => acc.flatMap(_ => putStrLn(s"  ${p._1}: ${p._2}")))
      .flatMap(_ => putStrLn(s"  Зелья: ${if st.potions.isEmpty then "нет" else st.potions.mkString(", ")}"))
      .flatMap(_ => putStrLn(s"  Энергия: ${st.energy}/100"))
      .map(_ => st)

  //  собрать ингредиент
  def gatherIngredient(st: LabState): IO[LabState] =
    putStr("Ингредиент: ")
      .flatMap(_ => readLine)
      .flatMap(ing =>
        putStr("Количество: ")
          .flatMap(_ => readLine.map(s => scala.util.Try(s.toInt).getOrElse(1)))
          .flatMap(amt =>
            val w = AlchemyWriter.logGather(ing, amt)
            putStrLn(s"Лог: ${w.log.mkString}")
              .flatMap(_ => runState(st, AlchemyState.gatherIngredient(ing, amt)).map(_._2))
          )
      )

  //  сварить зелье
  def brewPotion(st: LabState, config: Config): IO[LabState] =
    putStrLn("Доступные зелья:")
      .flatMap(_ =>
        config.recipes.keys.toList
          .foldLeft(IO.pure(()))((acc, n) => acc.flatMap(_ => putStrLn(s"  - $n")))
      )
      .flatMap(_ => putStr("Название: "))
      .flatMap(_ => readLine)
      .flatMap(name =>
        val recipeLines = AlchemyReader.recipeFor(name).run(config)
          .fold(IO.pure(()))(r =>
            putStrLn(s"\n Рецепт: ${r.name} ")
              .flatMap(_ => r.ingredients.toList.foldLeft(IO.pure(()))((acc, p) =>
                val have = st.inventory.getOrElse(p._1, 0)
                val status = if have >= p._2 then "+" else "-"
                acc.flatMap(_ => putStrLn(s"  [$status] ${p._1}: нужно ${p._2}, есть $have"))
              ))
              .flatMap(_ => putStrLn(s"  Стоимость энергии: ${r.energyCost} (у вас: ${st.energy})"))
              .flatMap(_ => putStrLn(""))
          )
        val we = AlchemyWriter.logEffect(name, AlchemyReader.effectPreview(name).run(config))
        recipeLines.flatMap(_ => putStrLn(we.log.mkString))
          .flatMap(_ => runState(st, AlchemyState.brewPotion(name, config)))
          .flatMap(pair =>
            val success = pair._1
            val ns = pair._2
            val wr = AlchemyWriter.logBrewResult(name, success,
              config.recipes.get(name).map(_.effect).getOrElse("?"))
            putStrLn(wr.log.mkString)
              .flatMap(_ =>
                val missing = AlchemyReader.ingredientNeed(st.inventory, name).run(config)
                if !success && missing.nonEmpty then
                  missing.foldLeft(IO.pure(()))((acc, m) => acc.flatMap(_ => putStrLn(s"  $m")))
                else IO.pure(())
              )
              .flatMap(_ =>
                if success then runState(ns, AlchemyState.bottlePotion(name)).map(_._2)
                else IO.pure(ns)
              )
          )
      )
