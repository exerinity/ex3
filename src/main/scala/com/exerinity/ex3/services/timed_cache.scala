package com.exerinity.ex3.services

final class TimedCache[A]:

  @volatile private var cached: Option[(A, Long)] = None

  def get_or_load(load: => Option[(A, Long)]): Option[A] =
    cached.filter((_, expires_at) => System.currentTimeMillis() < expires_at).map(_._1).orElse {
      load.map { (value, lifetime_ms) =>
        cached = Some((value, System.currentTimeMillis() + lifetime_ms))
        value
      }
    }
