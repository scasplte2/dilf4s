package xyz.kd5ujc.jlvm

/**
 * What a path pays to search one map (docs/specs/jlvm.md §7, "Map searches"), by the rule's own arithmetic: `get`'s
 * rates, a level's and a level's for each 128 UTF-16 units of the key, over the `ceil(log2(entries + 1)) + 1` levels.
 */
object PathSearch {
  def of(schedule: GasSchedule, entries: Int, key: String = "k"): Long =
    schedule
      .cost(Op.Get)
      .search
      .fold(0L)(s => (s.perLevel.value + s.perBlock.value * (key.length / 128)) * (33L - java.lang.Integer.numberOfLeadingZeros(entries)))
}
