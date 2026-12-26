unit GameViewGame;

{$mode delphi}

interface

uses 
// System
  Classes,
// Castle
  CastleVectors, CastleUIControls, CastleControls, CastleKeysMouse, CastleComponentSerialize, 
  CastleScene, CastleScenecore, castleviewport, x3dnodes, castlesoundengine, castleColors,
// Own
  gameentities, roomcomponent, gameoptions, Behaviors;

type
  TViewGame = class(TCastleView)
  published
    { Components designed using CGE editor.
      These fields will be automatically initialized at Start. }
    ButtonDefeat, ButtonGameTime, WeaponPlus, WeaponMinus, WeaponNo, WeaponMultiply: TCastleButton;
    GroupTowers: TCastleHorizontalGroup;
    FactoryTower, FactoryRoom, FactoryBonus: TCastleComponentFactory;
    BloodSplash0, BloodSplash1, BloodSplash2, SceneLessonArrow, SwordSlash: TCastleScene;
    Viewport1, HighlightPlus, HighlightMinus, HighlightMultiply, ViewportLevelUp, ViewportRoot: TCastleViewport;
    ImageWeapon, ImageBonus, ImageBonusBack: TCastleImageControl;
    TimerBlood, TimerGame, TimerHint, TimerLesson: TCastleTimer;
    TextLevelUp: TCastleText;
    SoundTimer: TCastleSound;
  protected
    function GetWeapon(AIndex: NHeroWeapon): TCastleButton;
    function GetMap(): TMap;
    property Map: TMap read GetMap;
    property WeaponButton[AIndex: NHeroWeapon]: TCastleButton read GetWeapon;
  public
    constructor Create(AOwner: TComponent); override;
    procedure Start(); override;
    procedure Stop(); override;
    procedure Pause(); override;
    procedure Resume(); override;
    procedure Update(const SecondsPassed: Single; var HandleInput: boolean); override;
    function Press(const Event: TInputPressRelease): Boolean; override;
    procedure RoomFight(ARoom: TRoomComponent);
    procedure RunFight(ASender: TObject);
  private
    FPreviousRoom: TRoomComponent;
    FWeapons: array[0..3] of TCastleButton;
    FWeaponButtonHighlights: array[1..3] of TCastleViewport;
    FSkip, FPause, FInternalWeaponSwitch: Boolean;
    FPosFrom, FPosTo: TVector2;
    LevelUpColor1, LevelUpColor2: TCastleColorRGB;
    FAnimateWeaponTicks, FGameTicks: Integer;
    FRoomFight: TRoomComponent;
    FPlayingSound: TCastlePlayingSound;
    FLevelupMoveBehavior: TMoveUpBehavior;
    FLevelUpLifetimeBehavior: TLifeTimeBehavior;
    FLesson: Integer;
    Lessons: array[1..2, 1..5] of record L: string; Done: Boolean; end;
    procedure ButtonDefeatClick(Sender: TObject);
    procedure ButtonRoomClick(Sender: TObject);
    procedure ButtonWeaponClick(Sender: TObject);
    procedure RunAnimation(const AName: string; AScene: TCastleScene; ARoom: TRoomComponent);
    procedure AnimationStopped(const AScene: TCastleSceneCore; const ATimeSensorNode: TTimeSensorNode);
    procedure RunLevelUpAnim();
    procedure RunScoreAnim();
    procedure RunBattleCryAnim(ACallBackRoom: TRoomComponent);
    function RandomBloodSplash(): TCastleScene;
    function GetTower(ATowerIndex: Integer): TCastleUserInterface;
    procedure DefeatQuestionYes(Sender: TObject);
    procedure SchoolDefeatYes(Sender: TObject);
    procedure SchoolDefeatNo(Sender: TObject);
    procedure DialogLessonYes(Sender: TObject);
    procedure ShowLesson();
    procedure TimerLessonTick(ASender: TObject);
    procedure TimerBloodTick(ASender: TObject);
    procedure TimerGameTick(ASender: TObject);
    procedure TimerHintTick(ASender: TObject);
    procedure WeaponHint(ADoShow: Boolean; AWeapon: NHeroWeapon = hwNo);
    procedure VisualizeTime();
    procedure UpdateHeroRoomImage(ARoom: TRoomComponent);
    procedure UpdateRooms();
    procedure UpdateMiniBossRooms();
    procedure WeaponClick(AWeapon: NHeroWeapon; AFromUser: Boolean = False);
    procedure SwitchHeroWeaponImage(AForce: Boolean = False);
    procedure SetupBonusControl();
  private const
    TicksToFlyWeapon = 30; // animation will last 0.5 seconds (30 ticks * 16 ms)
    DangerSeconds = 30; // Timer turns red and ticking  
  end;

var
  ViewGame: TViewGame;

implementation

uses 
// System
  SysUtils, 
// Castle  
  CastleLog, castlefonts, X3DLoad,
// Own
  Common, imagescomponent, AudioComponent, bonuscomponent, gameloghandler, 
  GameViewDefeat, gameviewmain, gameviewwin, gameviewformula, 
  gameviewdialog, gameviewcredits, gameviewbanzai, gameviewscore;

const 
  LessonOrder: array[1..9] of record T, S: Integer; end = 
    ((T: 1; S: 1), (T: 1; S: 2), (T: 2; S: 1), (T: 1; S: 3), (T: 2; S: 2), (T: 2; S: 3), (T: 1; S: 4), (T: 2; S: 4), (T: 2; S: 5));

constructor TViewGame.Create(AOwner: TComponent);
begin
  inherited;
  DesignUrl := 'castle-data:/gameviewgame.castle-user-interface';
  DesignPreload := True;
end;

procedure TViewGame.Pause();
var
  WeaponButton: TCastleButton;
begin
  inherited;
  for WeaponButton in FWeapons do
  begin
    WeaponButton.Enabled := False;
    WeaponButton.Pressed := False;
  end;
  ButtonDefeat.Enabled := False;
end;

procedure TViewGame.Resume();
var
  I: Integer;
begin
  inherited;
  FPause := False;
  for I := 0 to High(FWeapons) do
  begin
    FWeapons[i].Pressed := (i = Ord(Map.Hero.Weapon)) or (i = Ord(hwNo));
    FWeapons[I].Enabled := (Map.Hero.Weapons[NHeroWeapon(I)] > 0) or (i = Ord(hwNo));
  end;
  ButtonDefeat.Enabled := True;
end;

procedure TViewGame.Start();
  procedure SetupTowers();
  var
    LRoomComponent: TRoomComponent;
    LTowerIndex, LStockIndex: Integer;
    LGroupTower, LVisualTower, LRoof, LRoomUI: TCastleUserInterface;
    LRoom: TRoom;
  begin
    GroupTowers.ClearControls();
    GroupTowers.Spacing := IIF(IsSchool(), 100, (Ord(High(NDifficulty)) - Ord(Difficulty()) - 1) * 40); 
    for LTowerIndex := 0 to Pred(Map.Towers.Count) do
    begin
      LVisualTower := FactoryTower.ComponentLoad(GroupTowers) as TCastleUserInterface;
      LGroupTower := GetTower(LTowerIndex);
      GroupTowers.InsertFront(LVisualTower);
      LStockIndex := 0;
      for LRoom in Map.Towers[LTowerIndex].Rooms do 
      begin
        LRoomComponent := TRoomComponent.Create(LGroupTower);
        LRoomUI := FactoryRoom.ComponentLoad(LGroupTower, LRoomComponent) as TCastleUserInterface; 
        LRoomComponent.InsertFront(LRoomUI); 
        LRoomComponent.Name := 'Room' + LTowerIndex.ToString + '_' + LStockIndex.ToString;
        LGroupTower.InsertFront(LRoomComponent);
        LRoomComponent.ControlRoom.OnClick := ButtonRoomClick;
        LRoomComponent.ControlRoom.Enabled := False;
        LRoomComponent.Tag := Map.GetRoomIndex(LTowerIndex, LStockIndex);
        if (LRoom.Actors.Count > 0) and Assigned(LRoom.Actors[0]) then
          LRoomComponent.SetEnemy(LRoom.Actors[0]);
        LRoomComponent.LabelLeft.Caption := '';
        if Map.IsHeroRoom(LRoomComponent.Tag) then
        begin
          LRoomComponent.LabelLeft.Caption := Map.Hero.Visual;
          LRoomComponent.ImageLeft.Url := Map.Hero.AssetId;
          LRoomComponent.SetEnemy(nil);
          FPreviousRoom := LRoomComponent;
        end;
        Inc(LStockIndex);
      end;
      LRoof := LGroupTower.Controls[0];
      LGroupTower.RemoveControl(LRoof);
      LGroupTower.InsertFront(LRoof);
    end;
  end;

  procedure SetupSchool();
  var
    LTowerIndex, LStockIndex, LIndex: Integer;
    LLessonLabel: TCastleLabel;
    LCycleBehavior: TMoveCycleBehavior;
  begin
    ClearBonuses();
    for LTowerIndex := 1 to High(Lessons) do
      for LStockindex := 1 to High(Lessons[1]) do
      begin
        LLessonLabel := DesignedComponent(Format('Lesson%d%d', [LTowerIndex, LStockIndex]), False) as TCastleLabel;
        if Assigned(LLessonLabel) then
          Lessons[LTowerIndex, LStockindex].L := LLessonLabel.Text.Text;
      end;
    LCycleBehavior := TMoveCycleBehavior.Create(SceneLessonArrow);
    LCycleBehavior.AmplitudeY := 40;
    LCycleBehavior.SpeedY:= 10;
    SceneLessonArrow.AddBehavior(LCycleBehavior);
    FLesson := 1;
    for LIndex := Low(LessonOrder) to High(LessonOrder) do
      Lessons[LessonOrder[LIndex].T, LessonOrder[LIndex].S].Done := False;
    TimerLesson.Exists := True;
    TimerLesson.OnTimer := TimerLessonTick;
  end;
begin
  inherited;
  ViewportRoot.AddScreenEffect(LoadNode('castle-data:/resources/sakura_petals.x3dv'));
  ButtonDefeat.OnClick := ButtonDefeatClick;
  ButtonDefeat.Caption := IIF(IsSchool(), 'Menu', 'SEPPUKU');
  WeaponNo.OnClick := ButtonWeaponClick;
  WeaponPlus.OnClick := ButtonWeaponClick;
  WeaponMinus.OnClick := ButtonWeaponClick;
  WeaponMultiply.OnClick := ButtonWeaponClick;
  FWeapons[0] := WeaponNo;
  FWeapons[1] := WeaponPlus;
  FWeapons[2] := WeaponMinus;
  FWeapons[3] := WeaponMultiply;
  FWeaponButtonHighlights[1] := HighlightPlus;
  FWeaponButtonHighlights[2] := HighlightMinus;
  FWeaponButtonHighlights[3] := HighlightMultiply;
  WeaponNo.DoClick(); 
  TimerBlood.Exists := False;
  TimerBlood.OnTimer := TimerBloodTick;
  TimerHint.OnTimer := TimerHintTick;
  TimerGame.OnTimer := TimerGameTick;
  TimerGame.Exists := UseTimer() and not IsSchool() and not IsEternal;
  
  FLevelupMoveBehavior := TMoveUpBehavior.Create(ViewportLevelUp);
  FLevelUpLifetimeBehavior := TLifeTimeBehavior.Create(ViewportLevelUp);
  TextLevelUp.AddBehavior(FLevelupMoveBehavior);
  TextLevelUp.AddBehavior(FLevelUpLifetimeBehavior);
  TextLevelUp.Exists := False;
  LevelUpColor1 := TextLevelUp.Color.RGB;
  LevelUpColor2 := TextLevelUp.RenderOptions.WireframeColor;
  TextLevelUp.CustomFont := Container.DefaultFont as TCastleFont;
  FPlayingSound := TCastlePlayingSound.Create(Self);
  FPlayingSound.Sound := SoundTimer;
  FPlayingSound.Loop := True;
  FPlayingSound.Volume := SoundLevelToVolume();

  FPause := True;
  FGameTicks := IIF(TimerGame.Exists, GameSeconds[Difficulty()], 0);
  VisualizeTime();
  SetupTowers();
  UpdateRooms();
  if IsSchool() then
    SetupSchool();
  SetupBonusControl();
end;

procedure TViewGame.SetupBonusControl();
var
  LBonusComponent: TBonusComponent;
  LBonusUI: TCastleUserInterface;
begin
  ImageBonus.Exists := IsNonWeaponBonus();
  ImageBonusBack.Exists := IsNonWeaponBonus();
  if IsNonWeaponBonus() then
  begin
    ImageBonus.URL := Images().GetImageUrl(Bonuses[AppliedBonus].ImageId);
    LBonusComponent := TBonusComponent.Create(ImageBonus);
    LBonusUI := FactoryBonus.ComponentLoad(ImageBonus, LBonusComponent) as TCastleUserInterface;
    LBonusComponent.Init(AppliedBonus);
    LBonusComponent.InsertFront(LBonusUI);
    LBonusComponent.Free();
    LBonusUI.Exists := False;
    ImageBonusBack.InsertFront(LBonusUI);
    LBonusUI.Translation := Vector2(ImageBonusBack.EffectiveWidth, 0);
    ImageBonusBack.TooltipControl := LBonusUI;
  end;
end;

function TViewGame.GetTower(ATowerIndex: Integer): TCastleUserInterface;
begin
  Result := GroupTowers.FindRequiredComponent('GroupTower' + ATowerIndex.ToString) as TCastleUserInterface;
end;

procedure TViewGame.ButtonWeaponClick(Sender: TObject);
var
  i: Integer; 
  LIsWeapon: Boolean;
  LWeaponButton: TCastleButton;
begin
  LWeaponButton := Sender as TCastleButton;
  for i := 0 to High(FWeapons) do
  begin
    LIsWeapon := FWeapons[i] = LWeaponButton;    
    if LIsWeapon then
    begin
      if not FInternalWeaponSwitch then
        WeaponHint(False);
      Map.Hero.Weapon := NHeroWeapon(i);
      if not FInternalWeaponSwitch then
        WeaponHint(True);
      SwitchHeroWeaponImage();
    end;
    FWeapons[i].Pressed := LIsWeapon or (i = Ord(hwNo));
    FWeapons[i].BorderColor := ColorOpacity(Black, Ord(LIsWeapon or (i = Ord(hwNo))));
    if i <> Ord(hwNo) then
    begin
      FWeapons[i].Enabled := Map.Hero.Weapons[NHeroWeapon(i)] > 0;
      FWeapons[i].Caption := Map.Hero.Weapons[NHeroWeapon(i)].ToString;
      if IsSchool() then
        FWeaponButtonHighlights[i].Exists := FWeapons[i].Enabled and not FWeapons[i].Pressed;
    end;
  end;
end;

function TViewGame.GetMap(): TMap;
begin
  Result := TMap.Map;
end;

procedure TViewGame.Stop();
begin
  inherited;
  TMap.Die();
  FPreviousRoom := nil;  
  FPause := True;
end;

procedure TViewGame.ButtonDefeatClick(Sender: TObject);
begin
  DialogYesNo(Container, 'Game will be lost| Give up?', DefeatQuestionYes, nil);
end;

procedure TViewGame.DefeatQuestionYes(Sender: TObject);
begin
  if IsSchool() then 
    Container.View := ViewMain
  else
    Container.View := ViewDefeat;
  if not IsSchool() then
    WriteAnalyticsLog('Hero lost by giving up, level ' + Map.Hero.Level.ToString);
end;

function TViewGame.GetWeapon(AIndex: NHeroWeapon): TCastleButton;
begin
  Result := FWeapons[Ord(AIndex)];
end;

procedure TViewGame.Update(const SecondsPassed: Single; var HandleInput: boolean);
begin
  inherited;
  if (FAnimateWeaponTicks > 0) then
  begin
    Dec(FAnimateWeaponTicks);
    ImageWeapon.Translation := TVector2.Lerp(1 - FAnimateWeaponTicks / TicksToFlyWeapon, FPosFrom, FPosTo);
    with ImageWeapon do
      Rotation := Rotation + 8 * SecondsPassed;
    if FAnimateWeaponTicks = 0 then
    begin
      ImageWeapon.Url := '';
      WeaponClick(hwNo);
    end;  
  end;
  if not FPause and (Map.Hero.Weapon <> hwNo) then
    with FPreviousRoom.ImageHeroWeapon do
      Rotation := Rotation + 4 * SecondsPassed;
end;

function TViewGame.Press(const Event: TInputPressRelease): Boolean;
const 
  DirKeys: array[0..7] of TKey = (keyW, keyArrowUp, keyA, keyArrowLeft, keyS, keyArrowDown, keyD, keyArrowRight);
  KeyToDelta: array[0..7] of TPoint = (
    (X: 0; Y: 1), // W, Up
    (X: 0; Y: 1),
    (X: -1; Y: 0), // A, Left
    (X: -1; Y: 0),
    (X: 0; Y: -1), // S, Down
    (X: 0; Y: -1),
    (X: 1; Y: 0), // D, Right
    (X: 1; Y: 0)
  );
  DigitKeys = [key1..key4];
  NumpadKeys = [keyNumpad1..keyNumpad4];
  WeaponKeys = DigitKeys + NumpadKeys;
var
  LKey, W: Integer;
  LGroupTower: TCastleUserInterface;
  LTowerIndex, LStockIndex: Integer;
begin
  Result := inherited;
  if Result then Exit; // allow the ancestor to handle keys
  if FPause then Exit;

  if (Event.IsKey(keyEscape) or Event.IsKey(keyBackSpace) or Event.IsKey(keyEnter)) 
    and (Container.CurrentFrontView = Self) then
  begin
    ButtonDefeat.DoClick();
    Exit(True); // key was handled
  end;

  if Event.Key in [keyE, keyPeriod] then
  begin
    W := Ord(Map.Hero.Weapon);
    repeat
      W := (W + 1) mod Length(FWeapons);
    until FWeapons[W].Enabled;        
    WeaponClick(NHeroWeapon(W), True);    
    Exit(True); // key was handled
  end;

  if Event.Key in WeaponKeys then
  begin
    W := Ord(Event.Key) - IIF(Event.Key in DigitKeys, Ord(key1), Ord(keyNumpad1));
    if FWeapons[W].Enabled then
      WeaponClick(NHeroWeapon(W), True);    
    Exit(True); // key was handled
  end;

  for LKey := 0 to High(DirKeys) do
  begin
    if Event.IsKey(DirKeys[LKey]) then
    begin
      LTowerIndex := Map.HeroTowerIndex + KeyToDelta[LKey].X;
      LStockIndex := Map.HeroStockIndex + KeyToDelta[LKey].Y;
      if Map.GetRoomIndex(LTowerIndex, LStockIndex) = -1 then
        Exit(True); // key was handled, even if hero didn't move
      LGroupTower := GetTower(LTowerIndex);
      (LGroupTower.Controls[LStockIndex] as TRoomComponent).ControlRoom.DoClick();
      Exit(True); // key was handled
    end;
  end;
end;

procedure TViewGame.ButtonRoomClick(Sender: TObject);
var
  LRoom: TRoomComponent;
  LT, LS: Integer;
begin
  if FSkip then Exit;
  if Container.CurrentFrontView <> Self then
  begin
    Container.PopView(); // close lesson message
    DialogLessonYes(nil);
  end;  
  if FPause and UseTimer() then
    FPause := False;

  LRoom := (Sender as TCastleButton).Parent as TRoomComponent;
  if IsSchool() then
  begin
    LT := LRoom.Tag div 10 + 1;
    LS := LRoom.Tag mod 10 + 1;
    if (LessonOrder[FLesson].T <> LT) or (LessonOrder[FLesson].S <> LS) then
      Exit; // block clicking on other rooms until current lesson is done
  end;
  
  if not Map.SetHeroRoom(LRoom.Tag) then
    Exit;
  if not Map.HeroRoom.HasEnemy() then
  begin
    UpdateHeroRoomImage(LRoom);
    Exit;
  end;

  if not IsSchool() and Map.HeroRoom.Actors[0].VisualHasSecret and (Map.Hero.Weapon = hwNo) then
    RunBattleCryAnim(LRoom)
  else
    RunFight(LRoom);
end;

procedure TViewGame.RunFight(ASender: TObject);
var
  LRoom: TRoomComponent;
begin
  LRoom := ASender as TRoomComponent;
  UpdateHeroRoomImage(LRoom);

  if (Map.Hero.Weapon = hwNo) or (Map.HeroRoom.Actors[0] is TBoss) then
    RoomFight(LRoom)
  else 
  begin
    ViewFormula.RoomComponent := LRoom;
    Container.PushView(ViewFormula);
    WriteAnalyticsLog('Formula opened, tower ' + (LRoom.Tag div 10 + 1).ToString + 
      ', stock ' + (LRoom.Tag mod 10 + 1).ToString + ', weapon ' + WeaponToOperation[Map.Hero.Weapon] + 
      ', level ' + Map.Hero.Level.ToString + ', formula ' + Map.HeroRoom.Actors[0].Visual);
  end;
end;

procedure TViewGame.UpdateHeroRoomImage(ARoom: TRoomComponent);
begin
  // Hide image on previously active button
  if Assigned(FPreviousRoom) and (FPreviousRoom <> ARoom) then
  begin
    FPreviousRoom.LabelLeft.Caption := '';
    FPreviousRoom.ImageLeft.Url := '';
    FPreviousRoom.ImageHeroWeapon.Url := '';
  end;

  // Show image on currently clicked button
  FPreviousRoom := ARoom;
  ARoom.ImageLeft.Url := Map.Hero.AssetId;
  ARoom.LabelLeft.Caption := Map.Hero.Visual;
  SwitchHeroWeaponImage();
end;

procedure TViewGame.RoomFight(ARoom: TRoomComponent);
var
  LActor: TActor;
  LRoom: TRoom;
  LLevelUp: Integer;
  LIsBanish: Boolean;
begin
  SceneLessonArrow.Exists := False;
  LRoom := Map.GetRoomByIndex(ARoom.Tag);
  LActor := LRoom.Actors[0];
  LActor.Reveal();
  ARoom.SetEnemy(LActor);
  if IsShinobi and not Map.HeroRoom.CanWinFight() then
  begin
    WeaponClick(hwNo); 
    ClearBonuses();
    SetupBonusControl();
    Audio.PlaySoundByName('Shinobi');
    Exit;
  end;
  LIsBanish := IsBanish;
  if Map.HeroRoom.Fight({out} LLevelUp) then
  begin
    if LIsBanish and not IsBanish then
      SetupBonusControl();
    SoundEngine.Play(Audio.RandomFightSound);
    RunAnimation('default' + Random(SwordSlash.AnimationsList.Count).ToString, SwordSlash, ARoom);
    RunAnimation('default', RandomBloodSplash(), ARoom);
    // loot
    if LRoom.Actors.Count > 0 then
      ARoom.ImageRight.Url := LRoom.Actors[0].AssetId
    else
      ARoom.ImageRight.Url := Images.ImageUrl(apBlood);
  end
  else
    ARoom.ImageLeft.Url := Map.Hero.AssetId; 

  SwitchHeroWeaponImage(True);
  FSkip := True;
  TimerBlood.Exists := True;
  FRoomFight := ARoom;
  // storing it first, as TextLevelUp could be still animated
  FRoomFight.ImageLeft.Tag := LLevelUp;
  WeaponClick(hwNo);
end;

function TViewGame.RandomBloodSplash(): TCastleScene;
begin
  case Random(3) of
    0: Result := BloodSplash0;
    1: Result := BloodSplash1;
    2: Result := BloodSplash2;
  end;
end;  

procedure TViewGame.RunAnimation(const AName: string; AScene: TCastleScene; ARoom: TRoomComponent);
var
  LAnimationParams: TPlayAnimationParameters;
begin
  Viewport1.Translation := ARoom.LocalToContainerPosition(ARoom.Size * Vector2(0.25, -1), False);
  AScene.Exists := True;
  LAnimationParams := TPlayAnimationParameters.Create();
  try
    LAnimationParams.Name := AName;
    LAnimationParams.StopNotification := AnimationStopped;
    AScene.StopAnimation(True);
    AScene.PlayAnimation(LAnimationParams);
  finally 
    FreeAndNil(LAnimationParams);
  end;
end;

procedure TViewGame.AnimationStopped(const AScene: TCastleSceneCore; const ATimeSensorNode: TTimeSensorNode);
begin
  AScene.Exists := False;
end;

procedure TViewGame.RunLevelUpAnim();
begin
  ViewportLevelUp.Translation := FRoomFight.LocalToContainerPosition(FRoomFight.Size * Vector2(0.25, -1), False);
  TextLevelUp.Translation := Vector3(0, 0, 0);
  TextLevelUp.Color := HexToColor(ColorRGBToHex(LerpRgbInHsv(Random, LevelUpColor1, LevelUpColor2)));
  TextLevelUp.Caption := '+' + FRoomFight.ImageLeft.Tag.ToString();
  FLevelupMoveBehavior.SpeedX := 400 * (Random(4) - 2);
  FLevelupMoveBehavior.SpeedY := 900;
  FLevelupMoveBehavior.Attenuation := 0.95;
  if (FLevelupMoveBehavior.SpeedX = 0) and (FLevelupMoveBehavior.SpeedY = 0) then
  begin
    FLevelupMoveBehavior.SpeedX := 400;
    FLevelupMoveBehavior.SpeedY := 900;
  end;
  FLevelUpLifetimeBehavior.Reset();
  TextLevelUp.Exists := True;
end;

procedure TViewGame.RunBattleCryAnim(ACallBackRoom: TRoomComponent);
begin
  ViewBanzai.CallbackRoomComponent := ACallBackRoom;
  Container.PushView(ViewBanzai);
end;

procedure TViewGame.TimerBloodTick(ASender: TObject);
var
  LWeapon: NHeroWeapon;
  function FindLesson(ATower, AStock: Integer; var ALesson: Integer): Boolean;
  var
    LIndex: Integer;
    function LT: Integer; begin Result := LessonOrder[LIndex].T; end;
    function LS: Integer; begin Result := LessonOrder[LIndex].S; end;
  begin
    Result := False;
    ALesson := -1;
    if not IsSchool() or (ALesson >= High(LessonOrder)) then
      Exit;
    for LIndex := Low(LessonOrder) to High(LessonOrder) do
      if (LT = ATower) and (LS = AStock) then
        Lessons[LT, LS].Done := True;
    for LIndex := Low(LessonOrder) to High(LessonOrder) do
      if not Lessons[LT, LS].Done and (Lessons[LT, LS].L <> '') then
        begin
          ALesson := LIndex;
          Exit(True);
        end;
  end;
begin
  TimerBlood.Exists := False;

  if Map.Hero.Dead then
  begin
    WriteAnalyticsLog('Hero died in tower ' + (FRoomFight.Tag div 10 + 1).ToString + 
      ', stock ' + (FRoomFight.Tag mod 10 + 1).ToString + ', level ' + Map.Hero.Level.ToString);
    if IsSchool() then 
      DialogYesNo(Container, 'You lost, you''d better|follow the guide|try tutorial again ?', SchoolDefeatYes, SchoolDefeatNo)
    else
      Container.View := ViewDefeat
  end
  else
  begin
    LWeapon := Map.GetRoomByIndex(FRoomFight.Tag).PickWeapon();
    if LWeapon <> hwNo then
    begin  
      ImageWeapon.Translation := FRoomFight.LocalToContainerPosition(FRoomFight.Size * Vector2(0.5, 1), False);
      ImageWeapon.Url := FRoomFight.ImageRight.Url;
      FAnimateWeaponTicks := TicksToFlyWeapon;
      FPosFrom := ImageWeapon.Translation;
      with FWeapons[Ord(LWeapon)] do
        FPosTo := LocalToContainerPosition(Vector2(Width / 2, Height / 2), False);
    end;
    RunLevelUpAnim();
    FRoomFight.ImageRight.Url := '';
    FRoomFight.SetEnemy(nil);
    FRoomFight.LabelLeft.Caption := Map.Hero.Visual;

    UpdateRooms();
    UpdateMiniBossRooms();
    //WriteLnLog(Format('T%d S%d L%d L%d', [Map.HeroTowerIndex, Map.HeroStockIndex, Map.LastTower, Map.LastStock]));
    if Map.IsFinalRoom(Map.HeroTowerIndex + 1, Map.HeroStockIndex + 1) then
    begin
      ViewWin.Score := Map.Score(IIF(UseTimer and not IsEternal, FGameTicks, 0));
      WriteAnalyticsLog(Format('Hero won, level %d %s', [Map.Hero.Level, 
        IIF(Map.Hero.Level = ViewWin.Score, '', ' final score ' + ViewWin.Score.ToString)]));
      if IsSchool() then
        Container.View := ViewWin
      else
        RunScoreAnim();
    end;
    if FindLesson(Map.HeroTowerIndex + 1, Map.HeroStockIndex + 1, FLesson) then  
      ShowLesson();
  end;
  FSkip := False;
end;

procedure TViewGame.TimerHintTick(ASender: TObject);
var
  LWeapon: NHeroWeapon;
begin
  for LWeapon := Low(NHeroWeapon) to High(NHeroWeapon) do
    WeaponHint(False, LWeapon);
end;

procedure TViewGame.WeaponHint(ADoShow: Boolean; AWeapon: NHeroWeapon = hwNo);
var
  LWeapon: NHeroWeapon;
begin
  TimerHint.ResetNextTimerEvent();
  TimerHint.Exists := ADoShow;
  if AWeapon = hwNo then
    LWeapon := Map.Hero.Weapon
  else
    LWeapon := AWeapon;
  FWeapons[Ord(LWeapon)].Controls[0].Exists := ADoShow;
end;

procedure TViewGame.RunScoreAnim();
const 
  SpeedupInterval = 0.01;
begin
  FPlayingSound.Stop();
  TimerGame.IntervalSeconds := SpeedupInterval; // speedup countdown if present
  ViewScore.Show(1 + FGameTicks * SpeedupInterval, FRoomFight.LocalToContainerPosition(
    FRoomFight.Size * Vector2(-1, -1), False), GroupTowers.RenderRect.Center / 2);
end;

procedure TViewGame.TimerGameTick(ASender: TObject);
begin
  if (FPause and not ViewScore.IsShown) or (FGameTicks < 0) then
    Exit;
  Dec(FGameTicks);
  if (FGameTicks = DangerSeconds) and not ViewScore.IsShown then
  begin
    ButtonGameTime.CustomTextColor := Red;
    SoundEngine.Play(FPlayingSound);
  end;
  if FGameTicks >= 0 then
    VisualizeTime();
  if ViewScore.IsShown then 
    if FGameTicks >= 0 then
      ViewScore.UpdateScore()
    else
      ViewScore.StopScaling();
  if not ViewScore.IsShown and (FGameTicks = 0) then
  begin
    TimerGame.Exists := False;
    Container.View := ViewDefeat;
    WriteAnalyticsLog('Hero lost by timeout, level ' + Map.Hero.Level.ToString);
  end; 
end;

procedure TViewGame.VisualizeTime();
begin
  if UseTimer() and not IsSchool() and not IsEternal then
    ButtonGameTime.Caption := Format('%.2d:%.2d', [FGameTicks div 60, FGameTicks mod 60])
  else
    ButtonGameTime.Caption := '';
end;

procedure TViewGame.UpdateRooms();
var
  LGroupTower: TCastleUserInterface;
  LTowerIndex, LStockIndex: Integer;
begin
  for LTowerIndex := 0 to Pred(Map.Towers.Count) do
  begin
    LGroupTower := GetTower(LTowerIndex);
    for LStockIndex := 0 to Pred(Map.Towers[LTowerIndex].Rooms.Count) do 
      (LGroupTower.Controls[LStockIndex] as TRoomComponent).ControlRoom.Enabled := Map.IsRoomReachable(LTowerIndex, LStockIndex);
  end;
end;

procedure TViewGame.UpdateMiniBossRooms();
var
  LTowerIndex: Integer;
  LRoomComponent: TRoomComponent;
  LRoom: TRoom;
begin
  for LTowerIndex := 0 to Pred(Map.Towers.Count) do
  begin
    LRoomComponent := GetTower(LTowerIndex).Controls[Pred(Map.Towers[LTowerIndex].Rooms.Count)] as TRoomComponent;
    LRoom := Map.GetRoomByIndex(LRoomComponent.Tag);
    if (LRoom.Actors.Count > 0) and (LRoom.Actors[0] is TMiniBoss) then
      LRoomComponent.SetEnemy(LRoom.Actors[0]);
  end;
end;

procedure TViewGame.WeaponClick(AWeapon: NHeroWeapon; AFromUser: Boolean = False);
begin
  FInternalWeaponSwitch := not AFromUser;
  FWeapons[Ord(AWeapon)].DoClick();
  FInternalWeaponSwitch := False;
end;

procedure TViewGame.SwitchHeroWeaponImage(AForce: Boolean = False);
begin
  if Assigned(FPreviousRoom) then
    FPreviousRoom.ImageHeroWeapon.Url := IIF((Map.Hero.Weapon = hwNo) or AForce, '', FWeapons[Ord(Map.Hero.Weapon)].Image.Url);
end;

procedure TViewGame.TimerLessonTick(ASender: TObject);
begin
  //WriteLnLog(Format('TimerLessonTick with lesson %d', [FLesson]));
  if FLesson > 0 then 
    ShowLesson();
end;

procedure TViewGame.SchoolDefeatYes(Sender: TObject);
begin
  Container.View := nil;
  Container.View := Self; // restart school
end;

procedure TViewGame.SchoolDefeatNo(Sender: TObject);
begin
  Container.View := ViewCredits;
end;

procedure TViewGame.ShowLesson();
var
  LTower, LStock: Integer;
  LRoom: TRoomComponent;
begin
  if SceneLessonArrow.Exists then
    Exit;
  WriteLnLog(Format('ShowLesson with lesson %d', [FLesson]));
  if not (FLesson in [Low(LessonOrder)..High(LessonOrder)]) then
    Exit;
  LTower := LessonOrder[FLesson].T;
  LStock := LessonOrder[FLesson].S;
  if Lessons[LTower, LStock].L = '' then
    Exit;
  LRoom := GetTower(LTower - 1).Controls[LStock - 1] as TRoomComponent;
  // Show Arrow onto Room in coords LTower, LStock 
  Viewport1.Translation := LRoom.LocalToContainerPosition(LRoom.Size * Vector2(-0.3, -0.3), False);
  SceneLessonArrow.Exists := True;
  TimerLesson.Exists := True;
  DialogYes(Container, Lessons[LTower, LStock].L, DialogLessonYes);
end;

procedure TViewGame.DialogLessonYes(Sender: TObject);
begin
  WriteLnLog(Format('DialogLessonYes with lesson %d', [FLesson]));
  TimerLesson.Exists := FLesson = 1;
  if FLesson = 1 then
  begin
    Lessons[LessonOrder[FLesson].T, LessonOrder[FLesson].S].Done := True;
    SceneLessonArrow.Exists := False;
    Inc(FLesson);  
  end;
end;

end.