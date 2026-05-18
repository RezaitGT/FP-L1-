// Reader — чтение конфига
object AlchemyReader:
  def recipeFor(name: String): Reader[Config, Option[Recipe]] =
    Reader(cfg => cfg.recipes.get(name))

  def canBrew(inventory: Map[String, Int], name: String): Reader[Config, Boolean] =
    Reader(cfg =>
      cfg.recipes.get(name).fold(false)(r =>
        r.ingredients.forall((ing, need) => inventory.getOrElse(ing, 0) >= need)
      )
    )

  def effectPreview(name: String): Reader[Config, String] =
    Reader(cfg =>
      cfg.recipes.get(name)
        .map(r => s"Эффект '${r.name}': ${r.effect}")
        .getOrElse(s"Рецепт '$name' не найден")
    )

  def ingredientNeed(inventory: Map[String, Int], name: String): Reader[Config, List[String]] =
    Reader(cfg =>
      cfg.recipes.get(name).fold(List(s"Рецепт '$name' не найден"))(r =>
        r.ingredients.toList.flatMap((ing, need) =>
          val have = inventory.getOrElse(ing, 0)
          Option.when(have < need)(s"$ing: нужно $need, есть $have").toList
        )
      )
    )

// Writer — логирование операций
object AlchemyWriter:
  def logGather(ing: String, amt: Int): Writer[Unit] =
    Writer.tell(s"[Инвентарь] Взято: $ing x$amt")

  def logBrewResult(name: String, success: Boolean, effect: String): Writer[Boolean] =
    val msg = Option.when(success)(s"[Варка] '$name' сварено! Эффект: $effect")
      .getOrElse(s"[Варка] '$name' не удалось: не хватает ингредиентов или энергии")
    Writer(success, Vector(msg))

  def logEffect(name: String, effect: String): Writer[String] =
    Writer(effect, Vector(s"[Эффект] Ожидался для '$name': $effect"))

// State — изменение состояния лаборатории
object AlchemyState:
  def gatherIngredient(ing: String, amt: Int): State[LabState, Unit] =
    State.modify(s =>
      s.copy(
        inventory = s.inventory.updated(ing, s.inventory.getOrElse(ing, 0) + amt),
        journal   = s.journal :+ s"Собрано: $ing x$amt"
      )
    )

  def brewPotion(name: String, cfg: Config): State[LabState, Boolean] =
    State.get[LabState].flatMap(s =>
      cfg.recipes.get(name).fold(
        State.modify[LabState](_.copy(journal = s.journal :+ s"Рецепт '$name' не найден"))
          .map(_ => false)
      )(r =>
        val hasAll    = r.ingredients.forall((ing, need) => s.inventory.getOrElse(ing, 0) >= need)
        val hasEnergy = s.energy >= r.energyCost
        Option.when(hasAll && hasEnergy)(r).fold(
          State.modify[LabState](_.copy(
            journal = s.journal :+ s"Не удалось сварить '$name': " +
              Option.when(!hasEnergy)("мало энергии").getOrElse("не хватает ингредиентов")
          )).map(_ => false)
        )(r =>
          val newInv = r.ingredients.foldLeft(s.inventory)((inv, p) =>
            inv.updated(p._1, inv.getOrElse(p._1, 0) - p._2)
          )
          State.modify[LabState](_.copy(
            inventory = newInv,
            energy    = s.energy - r.energyCost,
            journal   = s.journal :+ s"Зелье '$name' сварено! (энергия: ${s.energy - r.energyCost})"
          )).map(_ => true)
        )
      )
    )

  def bottlePotion(name: String): State[LabState, Unit] =
    State.modify(s =>
      s.copy(
        potions = s.potions :+ name,
        journal = s.journal :+ s"'$name' разлито по флаконам"
      )
    )

  def rest(amount: Int): State[LabState, Unit] =
    State.modify(s =>
      val e = math.min(s.energy + amount, 100)
      s.copy(energy = e, journal = s.journal :+ s"Алхимик отдохнул, энергия: $e")
    )
