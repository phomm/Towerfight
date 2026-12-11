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
    procedure Init();
    property OnClick: TNotifyEvent read GetOnClick write SetOnClick;
    property Pressed: Boolean read GetPressed write SetPressed;
  end;

  NGroup = (ggNone, ggWeapon, ggKill, ggExtra, ggExp);
  NSubGroup = (sgNone, sgShuriken, sgKunai, sgStars, sgLucky);

  RBonus = record
    Name, Description, ImageId: string;
    Value, Chance: Integer;
    Group: NGroup;
    SubGroup: NSubGroup;
  end;

const
  MaxAvailableBonuses = 3;
  Bonuses: array[1..11] of RBonus = (
    (Name: 'Shuriken'; Description: '+2 extra|shurikens'; ImageId: 'WeaponPlus'; 
      Value: 2; Chance: 30; Group: ggWeapon; SubGroup: sgShuriken),
    (Name: 'Kunai'; Description: '+2 extra|kunais'; ImageId: 'WeaponMinus'; 
      Value: 2; Chance: 30; Group: ggWeapon; SubGroup: sgKunai),
    (Name: 'Ninja|Stars'; Description: '+2 extra|stars'; ImageId: 'WeaponMultiply'; 
      Value: 2; Chance: 30; Group: ggWeapon; SubGroup: sgStars),
    (Name: 'Shuriken'; Description: '+5 extra|shurikens'; ImageId: 'WeaponPlus'; 
      Value: 5; Chance: 5; Group: ggWeapon; SubGroup: sgShuriken),
    (Name: 'Kunai'; Description: '+5 extra|kunais'; ImageId: 'WeaponMinus'; 
      Value: 5; Chance: 5; Group: ggWeapon; SubGroup: sgKunai),
    (Name: 'Ninja|Stars'; Description: '+5 extra|stars'; ImageId: 'WeaponMultiply'; 
      Value: 5; Chance: 5; Group: ggWeapon; SubGroup: sgStars),
    (Name: 'Banish'; Description: 'Kill 1|usual enemy|regardless|of his power'; ImageId: 'WeaponPlus'; 
      Value: 1; Chance: 1; Group: ggKill; SubGroup: sgNone),
    (Name: 'Sensei'; Description: 'Gain 5%|extra level|from enemies'; ImageId: 'WeaponPlus'; 
      Value: 5; Chance: 5; Group: ggExp; SubGroup: sgNone),
    (Name: 'Shinobi'; Description: 'Escape|1 deadly|mistake'; ImageId: 'WeaponPlus'; 
      Value: 1; Chance: 1; Group: ggExtra; SubGroup: sgNone),
    (Name: 'Lucky'; Description: 'Reroll|all these|bonuses'; ImageId: 'WeaponPlus'; 
      Value: 1; Chance: 1; Group: ggExtra; SubGroup: sgLucky),
    (Name: 'Eternal'; Description: 'Always|win fights|but can not|use weapons'; ImageId: 'WeaponPlus'; 
      Value: 1; Chance: 1; Group: ggExtra; SubGroup: sgNone)
  );

function AppliedBonus(): Integer;
procedure ApplyBonus(AValue: Integer);
procedure ClearBonuses();

implementation

uses
// System
  SysUtils, 
// Castle
  CastleUtils, castlelog, 
// Own
  Common, imagescomponent;

var
  TheAppliedBonus: Integer = 0;
  PickedBonuses: array[1..MaxAvailableBonuses] of RBonus;

function AppliedBonus(): Integer;
begin
  Result := TheAppliedBonus;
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
    PickedBonuses[I].SubGroup := sgNone;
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
          (PickedBonuses[J].SubGroup = Bonuses[I].SubGroup) then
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

procedure TBonusComponent.Init();
var
  LBonus: RBonus;
begin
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
