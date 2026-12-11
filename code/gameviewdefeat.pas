unit GameViewDefeat;

{$mode delphi}

interface

uses 
// System
  Classes, SysUtils,
// Castle  
  CastleVectors, CastleUIControls, CastleControls, CastleKeysMouse, CastleComponentSerialize;

type
  TViewDefeat = class(TCastleView)
  published
    ButtonMenu: TCastleButton;
    GroupBonus: TCastleHorizontalGroup;
    FactoryBonus: TCastleComponentFactory;
  public
    constructor Create(AOwner: TComponent); override;
    procedure Start; override;
    function Press(const Event: TInputPressRelease): Boolean; override;
  private
    procedure ButtonMenuClick(Sender: TObject);
    procedure ButtonBonusClick(Sender: TObject);
    procedure BackToMenu();
    procedure LoadBonuses();
  end;

var
  ViewDefeat: TViewDefeat;

implementation

uses
// Castle
  CastleSoundEngine,
// Own
  gameviewmain, audiocomponent, gameoptions, gameviewcredits, bonuscomponent, gameentities, GameLogHandler;

constructor TViewDefeat.Create(AOwner: TComponent);
begin
  inherited;
  DesignUrl := 'castle-data:/gameviewdefeat.castle-user-interface';
  DesignPreload := True;
end;

procedure TViewDefeat.Start;
begin
  inherited;
  ButtonMenu.OnClick := ButtonMenuClick;
  SoundEngine.LoopingChannel[0].Sound := Audio.RandomLoseTheme;
  SoundEngine.LoopingChannel[0].Sound.Volume := 5 * MusicLevel() / 100;
  LoadBonuses();
end;

procedure TViewDefeat.LoadBonuses();
  var 
    LBonusComponent: TBonusComponent;
    LBonusUI: TCastleUserInterface;
    I: Integer;
  begin
    GroupBonus.ClearControls();
    ClearBonuses();
    for I := 1 to MaxAvailableBonuses do
      begin
        LBonusComponent := TBonusComponent.Create(GroupBonus);
        LBonusUI := FactoryBonus.ComponentLoad(GroupBonus, LBonusComponent) as TCastleUserInterface;
        LBonusComponent.Init();
        LBonusComponent.InsertFront(LBonusUI);
        LBonusComponent.OnClick := ButtonBonusClick;
        GroupBonus.InsertFront(LBonusComponent);
      end;
  end;

procedure TViewDefeat.ButtonBonusClick(Sender: TObject);
var
  I: Integer;
  LBonus: RBonus;
begin
  for I := 0 to GroupBonus.ControlsCount - 1 do
    if GroupBonus.Controls[I] is TBonusComponent then
      with TBonusComponent(GroupBonus.Controls[I]) do
        Pressed := ControlBonus = Sender;
  ApplyBonus(TComponent(Sender).Tag);
  WriteAnalyticsLog('Applied bonus: ' + AppliedBonus.ToString + ' - ' + Bonuses[AppliedBonus].Name);
  if HasBonus(sgLucky, LBonus) then
    LoadBonuses();
end;

procedure TViewDefeat.ButtonMenuClick(Sender: TObject);
begin
  BackToMenu();
end;

procedure TViewDefeat.BackToMenu();
begin
  Container.View := ViewMain;
end;

function TViewDefeat.Press(const Event: TInputPressRelease): Boolean;
begin
  Result := inherited;
  if Result then Exit; // allow the ancestor to handle keys

  if Event.IsKey(keyEscape) or Event.IsKey(keyEnter) or Event.IsKey(keyBackSpace) then
  begin
    BackToMenu();
    Exit(True); // key was handled
  end; 
end;

end.
