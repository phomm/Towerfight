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

  RBonus = record
    Name, Description, ImageId: string;
    Value, Chance: Integer;
  end;

const
  MaxAvailableBonuses = 3;
  Bonuses: array[1..6] of RBonus = (
    (Name: 'Shuriken'; Description: '+2 extra|shurikens'; ImageId: 'WeaponPlus'; Value: 2; Chance: 30),
    (Name: 'Kunai'; Description: '+2 extra|kunais'; ImageId: 'WeaponMinus'; Value: 2; Chance: 30),
    (Name: 'Ninja Stars'; Description: '+2 extra|stars'; ImageId: 'WeaponMultiply'; Value: 2; Chance: 30),
    (Name: 'Shuriken'; Description: '+5 extra|shurikens'; ImageId: 'WeaponPlus'; Value: 5; Chance: 5),
    (Name: 'Kunai'; Description: '+5 extra|kunais'; ImageId: 'WeaponMinus'; Value: 5; Chance: 5),
    (Name: 'Ninja Stars'; Description: '+5 extra|stars'; ImageId: 'WeaponMultiply'; Value: 5; Chance: 5)
  );

var 
  AppliedBonus: Integer = 0;

implementation

uses
// System
  SysUtils, 
// Castle
  CastleUtils, castlelog, 
// Own
  Common, imagescomponent;

function GetRandomBonus(): Integer;
begin
  Result := Random(Length(Bonuses)) + Low(Bonuses);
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
  LabelTitle.Caption := LBonus.Name;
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
