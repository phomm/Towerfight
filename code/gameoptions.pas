unit GameOptions;

{$mode delphi}

interface

uses Classes, generics.collections;  

type
  NDifficulty = (gdTutorial, gdEasy, gdNormal, gdHard, gdInsane);

/// <summary>
/// Current Difficulty, default is Easy
/// </summary>
function Difficulty(): NDifficulty;
/// <summary>
/// Current Music Level 0..100, default is 20
/// </summary>
function MusicLevel(): Byte;
procedure SetMusicLevel(AValue: Byte);
function MusicLevelToVolume(): Single;
/// <summary>
/// Current Sound Level 0..100, default is 100
/// </summary>
function SoundLevel(): Byte;
procedure SetSoundLevel(AValue: Byte);
function SoundLevelToVolume(): Single;
procedure SetDifficulty(AValue: NDifficulty);
function DifficultyName(AValue: NDifficulty): string;
/// <summary>
/// Current Fullscreen state, default is False
/// </summary>
function Fullscreen(): Boolean;
procedure SetFullscreen(AValue: Boolean);

function UseTimer(): Boolean;
procedure SetUseTimer(AValue: Boolean);

function UserName(): string;
procedure SetUserName(const AValue: string);

function UserGuid(): string;
procedure SetUserGuid(const AValue: string);

function IsSchool(): Boolean;
procedure SetIsSchool(AValue: Boolean);

function IsAnalytics(): Boolean;
procedure SetIsAnalytics(AValue: Boolean);

function FirstStart(): Boolean;
procedure SetFirstStart(AValue: Boolean);

implementation

uses 
// System
  SysUtils, typinfo,
// Castle
  CastleConfig, castlelog, CastleWindow, CastleApplicationProperties,
// Own  
  Common, gameloghandler;

const
  DifficultyDefault = gdEasy;
  DifficultyKey = 'Difficulty';
  MusicKey = 'Music';
  MusicLevelDefault = 20;
  SoundKey = 'Sound';
  SoundLevelDefault = 100;
  FullscreenKey = 'Fullscreen';
  FullscreenDefault = False;
  UseTimerKey = 'UseTimer';
  UseTimerDefault = False;
  UserNameKey = 'UserName';
  UserGuidKey = 'UserGuid';
  IsSchoolKey = 'IsSchool';
  IsSchoolDefault = False;
  AnalyticsKey = 'Analytics';
  AnalyticsDefault = True;
  FirstStartKey = 'FirstStart';
  FirstStartDefault = True;

procedure SetValue<T>(const AKey: string; AValue: T);
begin
  UserConfig.SetValue(AKey, AValue);
  if UserConfig.Modified then
    UserConfig.Save();
end;

function Difficulty(): NDifficulty;
begin
  Result := NDifficulty(EnumValue(TypeInfo(NDifficulty), UserConfig.GetValue(DifficultyKey, '')));
  if Ord(Result) in [0..254] then
    Exit;
  Result := DifficultyDefault;
  SetValue<string>(DifficultyKey, EnumName(TypeInfo(NDifficulty), Ord(Result)));
end;

function MusicLevel(): Byte;
begin
  Result := UserConfig.GetValue(MusicKey, MusicLevelDefault);
end;

procedure SetMusicLevel(AValue: Byte);
begin
  SetValue<Integer>(MusicKey, AValue);
end;

function MusicLevelToVolume(): Single;
begin
  Result := MusicLevel() / 100;
end;

function SoundLevel(): Byte;
begin
  Result := UserConfig.GetValue(SoundKey, SoundLevelDefault);
end;

procedure SetSoundLevel(AValue: Byte);
begin
  SetValue<Integer>(SoundKey, AValue);
end;

function SoundLevelToVolume(): Single;
begin
  Result := SoundLevel() / 100;
end;

procedure SetDifficulty(AValue: NDifficulty);
begin
  SetValue<string>(DifficultyKey, DifficultyName(AValue));
end;

function DifficultyName(AValue: NDifficulty): string;
begin
  Result := EnumName(TypeInfo(NDifficulty), Ord(AValue));
end;

function Fullscreen(): Boolean;
begin
  Result := UserConfig.GetValue(FullscreenKey, FullscreenDefault);
end;

procedure SetFullscreen(AValue: Boolean);
begin
  SetValue<Boolean>(FullscreenKey, AValue);
  Application.MainWindow.FullScreen := AValue;
end;

function UseTimer(): Boolean;
begin
  Result := UserConfig.GetValue(UseTimerKey, UseTimerDefault);
end;

procedure SetUseTimer(AValue: Boolean);
begin
  SetValue<Boolean>(UseTimerKey, AValue);
end;

function UserName(): string;
begin
  Result := UserConfig.GetValue(UserNameKey, '');
end;

procedure SetUserName(const AValue: string);
begin
  SetValue<string>(UserNameKey, AValue);
end;

function UserGuid(): string;
begin
  Result := UserConfig.GetValue(UserGuidKey, '');
end;

procedure SetUserGuid(const AValue: string);
begin
  SetValue<string>(UserGuidKey, AValue);
end;

function IsSchool(): Boolean;
begin
  Result := UserConfig.GetValue(IsSchoolKey, IsSchoolDefault);
end;

procedure SetIsSchool(AValue: Boolean);
begin
  SetValue<Boolean>(IsSchoolKey, AValue);
end;

function IsAnalytics(): Boolean;
begin
  Result := UserConfig.GetValue(AnalyticsKey, AnalyticsDefault);
end;

procedure SetIsAnalytics(AValue: Boolean);
begin
  SetValue<Boolean>(AnalyticsKey, AValue);
  ApplicationProperties.OnLog.Add(TLogHandler.Instance.LogCallback);
end;

function FirstStart(): Boolean;
begin
  Result := UserConfig.GetValue(FirstStartKey, FirstStartDefault);
end;

procedure SetFirstStart(AValue: Boolean);
begin
  SetValue<Boolean>(FirstStartKey, AValue);
end;

end.