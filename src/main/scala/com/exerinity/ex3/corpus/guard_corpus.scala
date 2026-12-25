package com.exerinity.ex3.corpus

import com.exerinity.ex3.corpus.ReplyCorpus.deny
import net.dv8tion.jda.api.interactions.callbacks.IReplyCallback

import java.util.Optional
import scala.jdk.OptionConverters.*

object GuardCorpus:

  val GuildOnly: String = "This command can only be used in a server I am in :no_entry:"

  def require_guild(event: IReplyCallback, text: String = GuildOnly): Boolean =
    if !event.isFromGuild then deny(event, text, ephemeral = true)
    event.isFromGuild

  def require_guild_or_invite(event: IReplyCallback): Boolean =
    require_guild(event, s"$GuildOnly [Invite me?](${LinkCorpus.invite(event.getJDA.getSelfUser.getId)})")

  def with_key(
      event: IReplyCallback,
      key: Optional[String],
      label: String,
      ephemeral: Boolean = false
  )(body: String => Unit): Unit =
    key.toScala match
      case None        => deny(event, s"$label is not configured :x:", ephemeral)
      case Some(value) => body(value)

  def with_credentials(
      event: IReplyCallback,
      id: Optional[String],
      secret: Optional[String],
      label: String,
      ephemeral: Boolean = false
  )(body: (String, String) => Unit): Unit =
    (id.toScala, secret.toScala) match
      case (Some(i), Some(s)) => body(i, s)
      case _                  => deny(event, s"$label credentials are not configured :x:", ephemeral)

  def with_cloudflare(event: IReplyCallback, ctx: Corpus, ephemeral: Boolean = false)(
      body: (String, String) => Unit
  ): Unit =
    with_credentials(event, ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId, "Cloudflare", ephemeral)(body)
