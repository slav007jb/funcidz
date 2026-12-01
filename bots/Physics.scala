package runner.bots

import runner.*

// общая чистая физика движка без состояния, чтобы не дублировать правила во всех ботах
object Physics:
  val AllLanes: List[Lane]     = List(Lane.Left, Lane.Center, Lane.Right) // неизменяемый список полос
  val AllHeights: List[Height] = List(Height.Low, Height.Mid, Height.High) // неизменяемый список высот

  // допустимые действия с текущей полосы: спокойные идут первыми, чтобы выигрывать при равной оценке
  def legalActions(lane: Lane): List[Action] =
    List(Action.KeepRunning, Action.Duck, Action.Jump) ++
      lane.left.map(_ => Action.MoveLeft) ++   // у левой стены MoveLeft не добавляем
      lane.right.map(_ => Action.MoveRight)    // у правой стены MoveRight не добавляем

  // куда попадёт герой после действия
  def step(lane: Lane, action: Action): (Lane, Stance) = action match
    case Action.MoveLeft    => (lane.left.getOrElse(lane), Stance.Running)  // смена полосы всегда ставит в Running
    case Action.MoveRight   => (lane.right.getOrElse(lane), Stance.Running)
    case Action.Jump        => (lane, Stance.Jumping)
    case Action.Duck        => (lane, Stance.Ducking)
    case Action.KeepRunning => (lane, Stance.Running)

  // выживет ли герой на срезе в конкретной полосе и стойке
  def survives(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean = stance match
    case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid) // бег занимает низ и середину
    case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)  // пригнулся — занимает только Low
    case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High) // прыжок — занимает только High

  // безопасен ли один конкретный ход на срезе slice
  def isSafe(slice: TunnelSlice, lane: Lane, action: Action): Boolean =
    val (target, stance) = step(lane, action)
    survives(slice, target, stance)

  // все действия на полосе, от которых герой не разобьётся об ближайший срез
  def safeActions(slice: TunnelSlice, lane: Lane): List[Action] =
    legalActions(lane).filter(isSafe(slice, lane, _))

  // граф достижимости: можно ли выжить на всех срезах slices, стартуя с полосы lane
  // frontier — множество полос, где герой ещё жив после очередного среза (если пусто — тупик)
  def canSurvive(slices: List[TunnelSlice], lane: Lane): Boolean =
    slices.foldLeft(Set(lane)) { (frontier, slice) =>
      frontier.flatMap(l => safeActions(slice, l).map(action => step(l, action)._1))
    }.nonEmpty

  // безопасные действия на первом срезе, после которых реально пережить ещё depth - 1 шагов (ловит ловушки t+1 -> t+2)
  def viableActions(slices: List[TunnelSlice], lane: Lane, depth: Int): List[Action] = slices match
    case Nil => legalActions(lane)
    case head :: tail =>
      val ahead = tail.take(depth - 1)
      safeActions(head, lane).filter(action => canSurvive(ahead, step(lane, action)._1))

  // адаптация к backpressure: меньше бюджет времени в наносекундах — меньше глубина поиска
  def searchDepth(budgetNanos: Long): Int =
    if budgetNanos >= 2_000_000L then 9      // >= 2 мс: смотрим на весь видимый горизонт
    else if budgetNanos >= 700_000L then 6   // >= 700 мкс
    else if budgetNanos >= 250_000L then 4   // >= 250 мкс
    else if budgetNanos >= 70_000L then 3    // >= 70 мкс
    else 2                                   // критически мало времени — минимум 2 шага (текущий + следующий)

  // сколько монет соберёт герой на срезе в своей стойке
  def coinGain(slice: TunnelSlice, lane: Lane, stance: Stance): Int = stance match
    case Stance.Running => slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
    case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
    case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)

  // сумма всех монет на полосе по всем высотам (для оценки привлекательности полосы)
  def laneCoins(slice: TunnelSlice, lane: Lane): Int =
    AllHeights.map(h => slice.coinAt(lane, h).getOrElse(0)).sum
