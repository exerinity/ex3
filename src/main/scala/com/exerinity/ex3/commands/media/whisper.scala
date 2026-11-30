package com.exerinity.ex3.commands.media

import com.exerinity.ex3.commands.SlashCommand
import com.exerinity.ex3.corpus.Corpus
import com.exerinity.ex3.corpus.ExerinityCorpus
import com.exerinity.ex3.services.HttpJson
import net.dv8tion.jda.api.EmbedBuilder
import net.dv8tion.jda.api.events.interaction.command.SlashCommandInteractionEvent
import net.dv8tion.jda.api.interactions.commands.OptionType
import net.dv8tion.jda.api.interactions.commands.build.{Commands, OptionData}
import net.dv8tion.jda.api.interactions.commands.Command
import net.dv8tion.jda.api.utils.FileUpload
import net.dv8tion.jda.api.utils.data.DataObject

import java.awt.Color
import java.util.Base64

object WhisperCommand extends SlashCommand:

  def name: String = "whisper"

  private val acceptedTypes = Set(
    "audio/mpeg",
    "audio/ogg",
    "audio/aac",
    "audio/mp4",
    "audio/x-m4a",
    "audio/m4a",
    "audio/wav",
    "audio/webm",
    "video/mp4",
    "video/quicktime",
    "video/x-m4v",
    "video/mpeg",
    "video/webm",
    "video/ogg",
    "audio/flac",
    "audio/x-wav",
    "video/3gpp",
    "video/3gp"
  )

  private val maxFileSize = 7 * 1024 * 1024
  private val maxDisplay = 700

  def data =
    Commands
      .slash(name, "🟪 MEDIA: transcribe uploaded audio file using Whisper")
      .addOptions(
        OptionData(
          OptionType.ATTACHMENT,
          "audio",
          "audio file to transcribe (mp3, ogg, aac, m4a, wav, flac, mp4...)",
          true
        ),
        OptionData(OptionType.STRING, "task", "transcribe or translate the audio (default: transcribe)")
          .addChoices(
            new Command.Choice("transcribe", "transcribe"),
            new Command.Choice("translate", "translate")
          ),
        OptionData(OptionType.STRING, "language", "language code, e.g. \"en\", \"de\", \"fr\" (auto-detected if omitted)"),
        OptionData(OptionType.BOOLEAN, "vad_filter", "remove silence with voice activity detection (default: false)"),
        OptionData(OptionType.STRING, "initial_prompt", "context prompt to guide the transcription"),
        OptionData(OptionType.STRING, "prefix", "text prepended to the transcription output"),
        OptionData(
          OptionType.INTEGER,
          "beam_size",
          "beam search width, higher = more accurate (default: 5 | min: 1 | max: 10)"
        ).setMinValue(1).setMaxValue(10),
        OptionData(
          OptionType.BOOLEAN,
          "condition_on_previous_text",
          "use prior text as context, disable to reduce loops (default: true)"
        ),
        OptionData(
          OptionType.NUMBER,
          "no_speech_threshold",
          "skip segments above this no-speech probability (default: 0.6 | min: 0 | max: 1)"
        ).setMinValue(0).setMaxValue(1),
        OptionData(
          OptionType.NUMBER,
          "compression_ratio_threshold",
          "filter segments above this compression ratio (default: 2.4 | min: 0)"
        ).setMinValue(0),
        OptionData(OptionType.NUMBER, "log_prob_threshold", "filter segments below this avg log probability (default: -1)"),
        OptionData(
          OptionType.NUMBER,
          "hallucination_silence_threshold",
          "skip silent periods longer than this in seconds (min: 0)"
        ).setMinValue(0)
      )

  def execute(event: SlashCommandInteractionEvent, ctx: Corpus): Unit =
    (ctx.config.cloudflareApiKey, ctx.config.cloudflareAccountId) match
      case (None, _) | (_, None) =>
        event.replyEmbeds(red("Cloudflare credentials are not configured :x:")).queue()
      case (Some(apiKey), Some(accountId)) =>
        val file = event.getOption("audio").getAsAttachment
        val contentType = Option(file.getContentType).getOrElse("")
        if !acceptedTypes.contains(contentType) then
          event.replyEmbeds(red("Accepted file types are: mp3, ogg, aac, m4a, wav, flac, mp4, mov, 3gp :no_entry:")).queue()
        else if file.getSize > maxFileSize then
          event.replyEmbeds(red("File size exceeds 7MB limit :no_entry:")).queue()
        else
          event.deferReply().queue(
            _ =>
              try
                val start = System.currentTimeMillis()
                event.getHook
                  .editOriginalEmbeds(EmbedBuilder().setColor(Color.YELLOW).setDescription("Transcribing...").build())
                  .queue()
                val audioBytes = HttpJson.getBytes(file.getUrl).body()
                val body = buildBody(event, audioBytes)
                val url =
                  s"https://api.cloudflare.com/client/v4/accounts/$accountId/ai/run/@cf/openai/whisper-large-v3-turbo"
                val resp = HttpJson.postJsonWithResponse(
                  url,
                  body.toString,
                  headers = Map("Authorization" -> s"Bearer $apiKey")
                )
                val elapsed = System.currentTimeMillis() - start
                if resp.statusCode() >= 300 then throw new RuntimeException("whisper")
                val data = DataObject.fromJson(resp.body())
                val text = data.getObject("result").getString("text", "").trim
                if text.isEmpty then throw new RuntimeException("empty")
                if text.length > maxDisplay then
                  val upload = FileUpload.fromData(text.getBytes("UTF-8"), "transcription.txt")
                  event.getHook
                    .editOriginal(
                      s"To avoid cluttering this channel, here is the transcription in a text file:\n-# took $elapsed ms"
                    )
                    .setFiles(upload)
                    .queue()
                else
                  val embed = EmbedBuilder()
                    .setColor(ExerinityCorpus.Accent)
                    .setDescription(text)
                    .setFooter(s"took $elapsed ms")
                    .build()
                  event.getHook.editOriginalEmbeds(embed).queue()
              catch
                case _: Throwable =>
                  event.getHook.editOriginalEmbeds(red("Transcription failed :no_entry:")).queue()
            ,
            _.printStackTrace()
          )

  private def buildBody(event: SlashCommandInteractionEvent, audio: Array[Byte]): DataObject =
    val body = DataObject.empty().put("audio", Base64.getEncoder.encodeToString(audio))
    putOptString(body, "task", event.getOption("task"))
    putOptString(body, "language", event.getOption("language"))
    putOptBoolean(body, "vad_filter", event.getOption("vad_filter"))
    putOptString(body, "initial_prompt", event.getOption("initial_prompt"))
    putOptString(body, "prefix", event.getOption("prefix"))
    putOptInt(body, "beam_size", event.getOption("beam_size"))
    putOptBoolean(body, "condition_on_previous_text", event.getOption("condition_on_previous_text"))
    putOptDouble(body, "no_speech_threshold", event.getOption("no_speech_threshold"))
    putOptDouble(body, "compression_ratio_threshold", event.getOption("compression_ratio_threshold"))
    putOptDouble(body, "log_prob_threshold", event.getOption("log_prob_threshold"))
    putOptDouble(body, "hallucination_silence_threshold", event.getOption("hallucination_silence_threshold"))
    body

  private def putOptString(
      body: DataObject,
      key: String,
      opt: net.dv8tion.jda.api.interactions.commands.OptionMapping
  ): Unit =
    if opt != null then body.put(key, opt.getAsString)

  private def putOptBoolean(
      body: DataObject,
      key: String,
      opt: net.dv8tion.jda.api.interactions.commands.OptionMapping
  ): Unit =
    if opt != null then body.put(key, opt.getAsBoolean)

  private def putOptInt(
      body: DataObject,
      key: String,
      opt: net.dv8tion.jda.api.interactions.commands.OptionMapping
  ): Unit =
    if opt != null then body.put(key, opt.getAsInt)

  private def putOptDouble(
      body: DataObject,
      key: String,
      opt: net.dv8tion.jda.api.interactions.commands.OptionMapping
  ): Unit =
    if opt != null then body.put(key, opt.getAsDouble)

  private def red(text: String) = EmbedBuilder().setColor(Color.RED).setDescription(text).build()
