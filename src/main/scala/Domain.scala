case class Recipe(
  name: String,
  ingredients: Map[String, Int],
  effect: String,
  energyCost: Int
)

case class LabState(
  inventory: Map[String, Int],
  potions: List[String],
  energy: Int,
  journal: List[String]
)

case class Config(
  recipes: Map[String, Recipe],
  minIngredients: Map[String, Int]
)
