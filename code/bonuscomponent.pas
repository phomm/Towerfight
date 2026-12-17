unit bonuscomponent;

{$mode delphi}

interface

uses 
// System
  Classes,
// Castle  
  CastleVectors, CastleUIControls, CastleControls, CastleKeysMouse,
// Own
  gameentities;

type
  TBonusComponent = class(TCastleUserInterface)
  published
    ImageBonus: TCastleImageControl;
    LabelTitle, LabelDescription: TCastleLabel;
    ControlBonus: TCastleButton;
  protected
    procedure SetOnClick(AValue: TNotifyEvent);
    function GetOnClick(): TNotifyEvent;
    procedure SetPressed(AValue: Boolean);
    function GetPressed(): Boolean;
  public
    constructor Create(AOwner: TComponent); override;
    procedure Init(ABonusId: Integer = -1);
    property OnClick: TNotifyEvent read GetOnClick write SetOnClick;
    property Pressed: Boolean read GetPressed write SetPressed;
  end;

  NGroup = (ggNone, ggWeapon, ggKill, ggExtra, ggExp);
  NSubGroup = (sgNone, sgShuriken, sgKunai, sgStar, sgLucky, sgBanish, sgEternal, sgShinobi);

  RBonus = record
    Name, Description, ImageId: string;
    Value, Chance: Integer;
    Group: NGroup;
    Sub: NSubGroup;
  end;

const
  MaxAvailableBonuses = 3;
  Bonuses: array[1..11] of RBonus = (
    (Name: 'Shuriken'; Description: '+2 extra|shurikens'; ImageId: 'WeaponPlus'; 
      Value: 2; Chance: 30; Group: ggWeapon; Sub: sgShuriken),
    (Name: 'Kunai'; Description: '+2 extra|kunais'; ImageId: 'WeaponMinus'; 
      Value: 2; Chance: 30; Group: ggWeapon; Sub: sgKunai),
    (Name: 'Ninja|Stars'; Description: '+2 extra|stars'; ImageId: 'WeaponMultiply'; 
      Value: 2; Chance: 30; Group: ggWeapon; Sub: sgStar),
    (Name: 'Shuriken'; Description: '+5 extra|shurikens'; ImageId: 'WeaponPlus'; 
      Value: 5; Chance: 5; Group: ggWeapon; Sub: sgShuriken),
    (Name: 'Kunai'; Description: '+5 extra|kunais'; ImageId: 'WeaponMinus'; 
      Value: 5; Chance: 5; Group: ggWeapon; Sub: sgKunai),
    (Name: 'Ninja|Stars'; Description: '+5 extra|stars'; ImageId: 'WeaponMultiply'; 
      Value: 5; Chance: 5; Group: ggWeapon; Sub: sgStar),
    (Name: 'Banish'; Description: 'Kill 1|deadly enemy|and survive|if mistaken|(weaponless)';
      ImageId: 'BonusBanish'; Value: 1; Chance: 1; Group: ggKill; Sub: sgBanish),
    (Name: 'Sensei'; Description: 'Gain 5%|extra level|from enemies'; 
      ImageId: 'BonusSensei'; Value: 5; Chance: 5; Group: ggExp; Sub: sgNone),
    (Name: 'Shinobi'; Description: 'skip 1|deadly fight|but reveal|the formula';
      ImageId: 'BonusShinobi'; Value: 1; Chance: 1; Group: ggExtra; Sub: sgShinobi),
    (Name: 'Lucky'; Description: 'Reroll|all these|bonuses'; ImageId: 'BonusLucky'; 
      Value: 1; Chance: 1; Group: ggExtra; Sub: sgLucky),
    (Name: 'Eternal'; Description: 'Always|win fights|but can not|use weapons|and no timer'; 
      ImageId: 'BonusEternal'; Value: 1; Chance: 1; Group: ggKill; Sub: sgEternal)
  );

function AppliedBonus(): Integer;
procedure ApplyBonus(AValue: Integer);
procedure ClearBonuses();
function HasBonus(ASub: NSubGroup; out ABonus: RBonus; AGroup: NGroup = ggNone): Boolean;
function WeaponBonus(AWeapon: NSubGroup): Integer;
function IsNonWeaponBonus(): Boolean;
function IsEternal(): Boolean;
function IsShinobi(): Boolean;
function IsBanish(): Boolean;

implementation

uses
// System
  SysUtils, 
// Castle
  CastleUtils, 
// Own
  Common, imagescomponent;

var
  TheAppliedBonus: Integer = 0;
  PickedBonuses: array[1..MaxAvailableBonuses] of RBonus;

function AppliedBonus(): Integer;
begin
  Result := TheAppliedBonus;
end;

function HasBonus(ASub: NSubGroup; out ABonus: RBonus; AGroup: NGroup = ggNone): Boolean;
begin
  FillChar(ABonus, Sizeof(RBonus), 0);
  if TheAppliedBonus = 0 then 
    Exit(False);
  ABonus := Bonuses[TheAppliedBonus];
  Result := (ASub = ABonus.Sub) and ((AGroup = ggNone) or (AGroup = ABonus.Group));
end;

function WeaponBonus(AWeapon: NSubGroup): Integer;
var 
  LBonus: RBonus;
begin
  Result := IIF(HasBonus(AWeapon, LBonus), LBonus.Value, 0);
end;

function IsNonWeaponBonus(): Boolean;
begin
  Result := (TheAppliedBonus > 0) and (Bonuses[TheAppliedBonus].Group <> ggWeapon);
end;

function IsEternal(): Boolean;
var
  LBonus: RBonus;
begin
  Result := HasBonus(sgEternal, LBonus);
end;

function IsShinobi(): Boolean;
var
  LBonus: RBonus;
begin
  Result := HasBonus(sgShinobi, LBonus);
end;

function IsBanish(): Boolean;
var
  LBonus: RBonus;
begin
  Result := HasBonus(sgBanish, LBonus);
end;

procedure ApplyBonus(AValue: Integer);
begin
  Assert((AValue >= Low(Bonuses)) and (AValue <= High(Bonuses)), 'Invalid bonus index: ' + IntToStr(AValue));
  TheAppliedBonus := AValue;
end;

procedure ClearBonuses();
var
  I: Integer;
begin
  TheAppliedBonus := 0;
  for I := Low(PickedBonuses) to High(PickedBonuses) do
  begin
    PickedBonuses[I].Name := '';
    PickedBonuses[I].Description := '';
    PickedBonuses[I].ImageId := '';
    PickedBonuses[I].Value := 0;
    PickedBonuses[I].Chance := 0;
    PickedBonuses[I].Group := ggWeapon;
    PickedBonuses[I].Sub := sgNone;
  end;
end;

function GetRandomBonus(): Integer;
var
  I, J, PickedCount, WeaponCount, GroupCount: Integer;
  TotalChance, ChanceRoll, CandidateCount: Integer;
  Eligible: array[Low(Bonuses)..High(Bonuses)] of Boolean;
begin
  PickedCount := 0;
  WeaponCount := 0;

  for I := Low(PickedBonuses) to High(PickedBonuses) do
    if PickedBonuses[I].Name <> '' then
    begin
      Inc(PickedCount);
      if PickedBonuses[I].Group = ggWeapon then
        Inc(WeaponCount);
    end;

  if PickedCount >= MaxAvailableBonuses then
  begin
    Result := Low(Bonuses);
    Exit;
  end;

  TotalChance := 0;
  CandidateCount := 0;
  for I := Low(Bonuses) to High(Bonuses) do
  begin
    GroupCount := 0;
    for J := Low(PickedBonuses) to High(PickedBonuses) do
      if (PickedBonuses[J].Name <> '') and
        (PickedBonuses[J].Group = Bonuses[I].Group) then
        Inc(GroupCount);

    Eligible[I] := (Bonuses[I].Chance > 0) and
      (((Bonuses[I].Group = ggWeapon) and (GroupCount < 2)) or
       ((Bonuses[I].Group <> ggWeapon) and (GroupCount < 1)));

    if Eligible[I] and (Bonuses[I].Group = ggWeapon) and
      (WeaponCount = 1) then
      for J := Low(PickedBonuses) to High(PickedBonuses) do
        if (PickedBonuses[J].Name <> '') and
          (PickedBonuses[J].Group = ggWeapon) and
          (PickedBonuses[J].Sub = Bonuses[I].Sub) then
          Eligible[I] := False;

    if Eligible[I] then
    begin
      Inc(TotalChance, Bonuses[I].Chance);
      Inc(CandidateCount);
    end;
  end;

  if CandidateCount = 0 then
  begin
    Result := Low(Bonuses);
    Exit;
  end;

  ChanceRoll := Random(TotalChance);
  for I := Low(Bonuses) to High(Bonuses) do
    if Eligible[I] then
    begin
      if ChanceRoll < Bonuses[I].Chance then
      begin
        Result := I;
        Inc(PickedCount);
        PickedBonuses[Low(PickedBonuses) + PickedCount - 1] := Bonuses[Result];
        Exit;
      end;
      Dec(ChanceRoll, Bonuses[I].Chance);
    end;

  Result := Low(Bonuses);
end;

constructor TBonusComponent.Create(AOwner: TComponent);
begin
  inherited;
  AutoSizeToChildren := True;
end;

procedure TBonusComponent.Init(ABonusId: Integer = -1);
var
  LBonus: RBonus;
begin
  if (ABonusId >= Low(Bonuses)) and (ABonusId <= High(Bonuses)) then
    ControlBonus.Tag := ABonusId
  else
    ControlBonus.Tag := GetRandomBonus();
  LBonus := Bonuses[ControlBonus.Tag];
  LabelTitle.Text.Text := string.Join(NL, SplitString(LBonus.Name, '|'));
  LabelDescription.Text.Text := string.Join(NL, SplitString(LBonus.Description, '|'));
  ImageBonus.URL := Images().GetImageUrl(LBonus.ImageId);
end;

procedure TBonusComponent.SetOnClick(AValue: TNotifyEvent);
begin
  ControlBonus.OnClick := AValue;
end;

function TBonusComponent.GetOnClick(): TNotifyEvent;
begin
  Result := ControlBonus.OnClick;
end;

procedure TBonusComponent.SetPressed(AValue: Boolean);
begin
  ControlBonus.Pressed := AValue;
end;

function TBonusComponent.GetPressed(): Boolean;
begin
  Result := ControlBonus.Pressed;
end;

end.
