unit GameViewScore;

{$mode delphi}

interface

uses 
// system
  Classes, sysutils,
// castle
  CastleVectors, CastleUIControls, CastleControls, CastleKeysMouse, CastleScene, CastleViewport, CastleSoundEngine,
// own
  Behaviors;

type
  TViewScore = class(TCastleView)
  published
    { Components designed using CGE editor.
      These fields will be automatically initialized at Start. }
    TimerClose: TCastleTimer;
    SoundScore: TCastleSound;
    TextScore: TCastleText;
    ViewportScore: TCastleViewport;  
  private const SecondsToCenter = 1.0;
  private
    FCounter: Integer;
    FTimeout, FSeconds: Single;
    FPosition, FOrigin: TVector2;
    FPlayingSound: TCastlePlayingSound;
    FScalingBehavior: TScalingBehavior;
    procedure TimerCloseTick(Sender: TObject);
    function GetIsShown(): Boolean;
    procedure PrintScore();
  public
    constructor Create(AOwner: TComponent); override;
    procedure Start; override;
    procedure Update(const SecondsPassed: Single; var HandleInput: boolean); override;
    procedure Show(AAnimTime: Single; const AOrigin, APosition: TVector2);
    procedure UpdateScore();
    procedure StopScaling(AllowSoundStop: Boolean = True);
    property IsShown: Boolean read GetIsShown;
  end;

var
  ViewScore: TViewScore;

implementation

uses
// castle
  CastleColors, CastleFonts,
// Own
  GameViewWin, gameentities, gameoptions;

constructor TViewScore.Create(AOwner: TComponent);
begin
  inherited;
  DesignUrl := 'castle-data:/gameviewscore.castle-user-interface';
  FScalingBehavior := TScalingBehavior.Create(Self);
  DesignPreload := True;
end;

procedure TViewScore.Start;
var
  LTextColor: TCastleColor;
begin
  inherited;
  InterceptInput := True;
  TimerClose.OnTimer := TimerCloseTick;
  TimerClose.IntervalSeconds := FTimeout;
  ViewportScore.Translation := FOrigin;

  FPlayingSound := TCastlePlayingSound.Create(Self);
  FPlayingSound.Sound := SoundScore;
  FPlayingSound.Loop := True;
  FPlayingSound.Pitch := 10;
  FPlayingSound.Volume := SoundLevelToVolume();
  if ViewWin.Score <> TMap.Map.Hero.Level then
  begin
    // store 1 additional level, as level bonues for seconds start count after timer
    TMap.Map.Hero.IncLevel();
    SoundEngine.Play(FPlayingSound);    
  end;

  LTextColor := TextScore.Color;
  TextScore.CustomFont := Container.DefaultFont as TCastleFont;
  TextScore.Color := LTextColor;
  FScalingBehavior.ScaleAdd := Vector3(50, 50, 50);
  TextScore.AddBehavior(FScalingBehavior);
  TimerClose.Exists := False;
  PrintScore();
end;

procedure TViewScore.Show(AAnimTime: Single; const AOrigin, APosition: TVector2);
begin
  FTimeout := AAnimTime;
  FOrigin := AOrigin;
  FPosition := APosition;
  FCounter := 0;
  FSeconds := 0;
  Container.PushView(Self);
end;

procedure TViewScore.PrintScore();
begin
  TextScore.Caption := Format('Score: %d', [TMap.Map.Hero.Level]);
end;

procedure TViewScore.UpdateScore();
begin
  PrintScore();
  TMap.Map.Hero.IncLevel();
  Inc(FCounter);
  if FCounter >= 150 then
    StopScaling(False);
end;

procedure TViewScore.StopScaling(AllowSoundStop: Boolean = True);
begin
  FScalingBehavior.SpeedMultiplier := 0;
  if AllowSoundStop then
    FPlayingSound.Stop();
end;

procedure TViewScore.TimerCloseTick(Sender: TObject);
begin
  Container.View := ViewWin;
  FScalingBehavior.Reset();
end;

function TViewScore.GetIsShown(): Boolean;
begin
  Result := Container.CurrentFrontView = Self;
end;

procedure TViewScore.Update(const SecondsPassed: Single; var HandleInput: boolean);
var
  LFactor: Single;
begin
  inherited;
  if TimerClose.Exists then
    Exit;

  FSeconds := FSeconds + SecondsPassed;
  if FSeconds >= SecondsToCenter then
    TimerClose.Exists := True
  else
  begin
    LFactor := FSeconds / SecondsToCenter;
    ViewportScore.Translation := Lerp(LFactor, FOrigin, FPosition);
    ViewportScore.Translation := ViewportScore.Translation - Vector2(0, Sin(LFactor * Pi) * 200);
  end;
end;

end.
