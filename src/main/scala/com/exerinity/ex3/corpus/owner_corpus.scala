package com.exerinity.ex3.corpus

object OwnerCorpus:

  def isOwner(ctx: Corpus, userId: Long): Boolean =
    ctx.config.ownerUserIds.contains(userId)
