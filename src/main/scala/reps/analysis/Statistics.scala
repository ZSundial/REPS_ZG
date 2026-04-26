package reps.analysis

import scala.annotation.tailrec

object Statistics {

  private def sanitize(values: Seq[Double]): Seq[Double] = {
    values.filter(v => !v.isNaN && !v.isInfinite)
  }

  @tailrec
  private def frequencies(xs: Seq[Double], acc: Map[Double, Int]): Map[Double, Int] = {
    xs match {
      case Seq()  => acc
      case h +: t => frequencies(t, acc.updated(h, acc.getOrElse(h, 0) + 1))
    }
  }

  @tailrec
  private def minMax(xs: Seq[Double], lo: Double, hi: Double): (Double, Double) = {
    xs match {
      case Seq()  => (lo, hi)
      case h +: t => minMax(t, math.min(lo, h), math.max(hi, h))
    }
  }

  def mean(values: Seq[Double]): Option[Double] = {
    val clean = sanitize(values)
    if (clean.isEmpty) None
    else Some(clean.foldLeft(0.0)(_ + _) / clean.size)
  }

  def median(values: Seq[Double]): Option[Double] = {
    val clean = sanitize(values)
    if (clean.isEmpty) None
    else {
      val sorted = clean.sorted(Ordering.Double.TotalOrdering)
      val n = sorted.size
      if (n % 2 == 1) Some(sorted(n / 2))
      else Some((sorted(n / 2 - 1) + sorted(n / 2)) / 2.0)
    }
  }

  def mode(values: Seq[Double]): Option[List[Double]] = {
    val clean = sanitize(values)
    if (clean.isEmpty) None
    else {
      val freq = frequencies(clean, Map.empty)
      val maxCount = freq.values.max
      Some(freq.collect { case (v, c) if c == maxCount => v }.toList.sorted)
    }
  }

  def range(values: Seq[Double]): Option[Double] = {
    val clean = sanitize(values)
    if (clean.isEmpty) None
    else {
      val (lo, hi) = minMax(clean.tail, clean.head, clean.head)
      Some(hi - lo)
    }
  }

  def midrange(values: Seq[Double]): Option[Double] = {
    val clean = sanitize(values)
    if (clean.isEmpty) None
    else {
      val (lo, hi) = minMax(clean.tail, clean.head, clean.head)
      Some((lo + hi) / 2.0)
    }
  }
}
