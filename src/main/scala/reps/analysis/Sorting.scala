package reps.analysis

import reps.domain.EnergyReading

object Sorting {

  def sortByField[B: Ordering](by: EnergyReading => B)
                              (data: Seq[EnergyReading]): Seq[EnergyReading] =
    data.sortBy(by)
}
