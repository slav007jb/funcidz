package runner.bots

import runner.*

// ансамблевый бот (MISD) собирает голоса трёх ботов и исправляет две ловушки шаблона
// Safety Veto смертельные действия (включая ловушки t+1 -> t+2) отсеиваются ДО подсчёта голосов
// Ничья 1:1:1 или 1:1: выигрывает более безопасный бот (Strategic -> Reflex), а не GreedyBot
class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new GreedyBot(seed + 101L),
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L)
  ))

  override def name: String = "MajorityEnsembleBot"

  // приоритет при равенстве голосов чем меньше число, тем важнее бот
  private def rank(bot: CyberBot): Int = bot match
    case _: StrategicBot => 0 // видит ловушки на несколько шагов вперёд
    case _: ReflexBot    => 1 // смотрит на один шаг но гарантированно не бьётся об первый срез
    case _               => 2 // GreedyBot и остальные гонятся за монетами поэтому приоритет самый низкий

  private val ranked: List[CyberBot] = bots.sortBy(rank) // сортируем заранее, чтобы тай-брейк шёл по порядку списка

  // Safety Veto: ищем действия, выживающие на depth срезах; если впереди неизбежная ловушка — понижаем глубину до 1
  private def allowedActions(slices: List[TunnelSlice], lane: Lane, depth: Int): List[Action] =
    (depth to 1 by -1).view
      .map(d => Physics.viableActions(slices.take(d), lane, d))
      .find(_.nonEmpty) // берём самую большую глубину, где ещё остались живые действия
      .getOrElse(Nil)

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None => Action.KeepRunning
      case Some(_) =>
        val depth   = Physics.searchDepth(observation.timeBudgetNanos) // глубина вето зависит от бюджета времени
        val allowed = allowedActions(observation.upcoming, observation.hero.lane, depth) // фильтр Safety Veto

        // опрашиваем ботов в порядке приоритета и сразу выкидываем голоса, нарушающие Safety Veto
        val votes = ranked.map(_.decide(observation)).filter(allowed.contains)

        votes.distinct // уникальные кандидаты уже идут в порядке приоритета ботов
          .maxByOption(candidate => votes.count(_ == candidate)) // побеждает большинство, при ничьей — первый (приоритетный)
          .orElse(allowed.headOption)    // если все голоса отсеяны вето — берём первое безопасное действие
          .getOrElse(Action.KeepRunning) // если безопасных действий нет совсем — fallback