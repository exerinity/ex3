package com.exerinity.ex3.corpus

import com.exerinity.ex3.commands.{CommandRegistration, ContextMenuCommand, SlashCommand}
import com.exerinity.ex3.commands.important.{ActivityCommand, PrivacyCommand, StopCommand}
import com.exerinity.ex3.commands.misc.{
  AboutCommand,
  ColourCommand,
  CreditsCommand,
  DaysCommand,
  DaysLeftOfTheYearCommand,
  InviteCommand,
  PingCommand,
  RepeatCommand,
  ServerTimeCommand,
  StatsCommand,
  UptimeCommand
}
import com.exerinity.ex3.commands.tools.{
  BotCommand,
  ChannelCommand,
  CommandsCommand,
  ConvertTimezoneCommand,
  EpochCommand,
  DeadMembersCommand,
  DictionaryCommand,
  ExchangeCommand,
  GithubCommand,
  GuildCommand,
  IpCommand,
  MastodonCommand,
  MembersCommand,
  MorseCommand,
  NumberCommand,
  PopulationCommand,
  RemindCommand,
  SummariseCommand,
  TimeCommand,
  TranslateCommand,
  TranslateToEnglishContextCommand,
  UserCommand,
  WeatherCommand,
  WhoisCommand
}
import com.exerinity.ex3.commands.`fun`.{
  AiGenCommand,
  BeamngCommand,
  DadjokeCommand,
  RoastMusicTasteCommand,
  MinecraftCommand,
  MockCommand,
  MockTextContextCommand,
  MistranslateCommand,
  PaydayCommand,
  RandomMemberCommand,
  RandomScreenshotCommand,
  ResnetCommand,
  RockPaperScissorsCommand,
  UrbanCommand
}
import com.exerinity.ex3.commands.media.{
  AnimalCommand,
  BlueskyCommand,
  CountryCommand,
  HackernewsCommand,
  IncompetechCommand,
  MakeItABannerCommand,
  NewsCommand,
  RobloxCommand,
  SteamCommand,
  ThumbnailCommand,
  TtsCommand,
  UnsplashCommand,
  WhisperCommand,
  WikipediaCommand,
  YoutubeCommand
}
import com.exerinity.ex3.commands.music.{LastfmCommand, LyricsCommand, SpotifyCommand}
import com.exerinity.ex3.commands.moderation.{
  BanCommand,
  KickCommand,
  PurgeCommand,
  SlowmodeCommand,
  UnbanCommand
}
import net.dv8tion.jda.api.utils.data.DataArray

object CommandCorpus:

  def slashCommands: Seq[SlashCommand] = Seq(
    ActivityCommand,
    AiGenCommand,
    AboutCommand,
    AnimalCommand,
    BanCommand,
    BeamngCommand,
    BlueskyCommand,
    BotCommand,
    ChannelCommand,
    ColourCommand,
    CommandsCommand,
    ConvertTimezoneCommand,
    CountryCommand,
    CreditsCommand,
    DadjokeCommand,
    DaysCommand,
    DaysLeftOfTheYearCommand,
    DeadMembersCommand,
    DictionaryCommand,
    ExchangeCommand,
    EpochCommand,
    GithubCommand,
    GuildCommand,
    HackernewsCommand,
    IncompetechCommand,
    InviteCommand,
    IpCommand,
    RoastMusicTasteCommand,
    KickCommand,
    LastfmCommand,
    LyricsCommand,
    MakeItABannerCommand,
    MastodonCommand,
    MembersCommand,
    MinecraftCommand,
    MistranslateCommand,
    MockCommand,
    MorseCommand,
    NewsCommand,
    NumberCommand,
    PaydayCommand,
    PingCommand,
    PopulationCommand,
    PrivacyCommand,
    PurgeCommand,
    RandomMemberCommand,
    RandomScreenshotCommand,
    RemindCommand,
    RepeatCommand,
    ResnetCommand,
    RobloxCommand,
    RockPaperScissorsCommand,
    ServerTimeCommand,
    SlowmodeCommand,
    SpotifyCommand,
    StatsCommand,
    SteamCommand,
    StopCommand,
    SummariseCommand,
    TimeCommand,
    ThumbnailCommand,
    TranslateCommand,
    TtsCommand,
    UnbanCommand,
    UnsplashCommand,
    UrbanCommand,
    UptimeCommand,
    UserCommand,
    WeatherCommand,
    WhoisCommand,
    WhisperCommand,
    WikipediaCommand,
    YoutubeCommand
  )

  def contextCommands: Seq[ContextMenuCommand] =
    Seq(TranslateToEnglishContextCommand, MockTextContextCommand)

  def totalRegistered: Int = slashCommands.size + contextCommands.size

  val slashByName: Map[String, SlashCommand] =
    slashCommands.groupBy(_.name).view.mapValues(_.head).toMap

  val contextByName: Map[String, ContextMenuCommand] =
    contextCommands.groupBy(_.name).view.mapValues(_.head).toMap

  def toDeployPayload: DataArray =
    val payload = DataArray.empty()
    slashCommands.foreach(cmd => payload.add(CommandRegistration.augment(cmd.data)))
    contextCommands.foreach(cmd => payload.add(CommandRegistration.augment(cmd.data)))
    payload
