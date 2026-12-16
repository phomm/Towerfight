unit Behaviors;

{$mode delphi}

interface

uses 
// System
  Classes, 
// Castle
  CastleClassUtils, CastleVectors, castletransform, castlecolors;

type

  TMoveCycleBehavior = class(TCastleBehavior)
  strict private
    FSpeedX, FSavedTranslationX, FAmplitudeX, FSpeedY, FSavedTranslationY, FAmplitudeY, FSeconds: Single;
    FActiveInEditor: Boolean;
  public
    constructor Create(AOwner: TComponent); override;
    function PropertySections(const APropertyName: String): TPropertySections; override;
    procedure Update(const SecondsPassed: Single; var RemoveMe: TRemoveType); override;
    procedure ParentAfterAttach(); override;
  published
    property SpeedX: Single read FSpeedX write FSpeedX default 0;
    property SpeedY: Single read FSpeedY write FSpeedY default 0;
    property ActiveInEditor: Boolean read FActiveInEditor write FActiveInEditor default False;
    property AmplitudeX: Single read FAmplitudeX write FAmplitudeX default 0;
    property AmplitudeY: Single read FAmplitudeY write FAmplitudeY default 0;
  end;

  TLifeTimeBehavior = class(TCastleBehavior)
  strict private
    FLifeTimeSeconds, FLife: Single;
    FSavedExists: Boolean;
    FActiveInEditor: Boolean;
  public
    LifeOver: TNotifyEvent;
    constructor Create(AOwner: TComponent); override;
    function PropertySections(const APropertyName: String): TPropertySections; override;
    procedure Update(const SecondsPassed: Single; var RemoveMe: TRemoveType); override;
    procedure Reset();
  published
    property LifeTimeSeconds: Single read FLifeTimeSeconds write FLifeTimeSeconds default 1;
    property ActiveInEditor: Boolean read FActiveInEditor write FActiveInEditor default False;
  end;

  TMoveUpBehavior = class(TCastleBehavior)
  strict private
    FSpeedX, FSpeedY, FAttenuation: Single;
    FActiveInEditor: Boolean;
  public
    constructor Create(AOwner: TComponent); override;
    function PropertySections(const APropertyName: String): TPropertySections; override;
    procedure Update(const SecondsPassed: Single; var RemoveMe: TRemoveType); override;
  published
    property SpeedX: Single read FSpeedX write FSpeedX default 0;
    property SpeedY: Single read FSpeedY write FSpeedY default 1;
    property ActiveInEditor: Boolean read FActiveInEditor write FActiveInEditor default False;
    property Attenuation: Single read FAttenuation write FAttenuation default 1;
  end;

  TScalingBehavior = class(TCastleBehavior)
  strict private
    FSeconds, FSpeedMultiplier: Single;
    FScaleAdd, FSavedScale: TVector3;
    FActiveInEditor: Boolean;
    FScaleAddPersistent: TCastleVector3Persistent;
    function GetScaleAddPersistent(): TVector3;
    procedure SetScaleAddPersistent(const AValue: TVector3);
  public
    constructor Create(AOwner: TComponent); override;
    function PropertySections(const APropertyName: String): TPropertySections; override;
    procedure Update(const SecondsPassed: Single; var RemoveMe: TRemoveType); override;
    procedure ParentAfterAttach(); override;
    procedure Reset();
    property ScaleAdd: TVector3 read FScaleAdd write FScaleAdd;
    property SpeedMultiplier: Single read FSpeedMultiplier write FSpeedMultiplier default 1;
  published
    property ScaleAddPersistent: TCastleVector3Persistent read FScaleAddPersistent;
    property ActiveInEditor: Boolean read FActiveInEditor write FActiveInEditor default False;
  end;

implementation

uses 
// System
  SysUtils,
// Castle
  CastleComponentSerialize, CastleUtils
// Own
  
  ;

constructor TMoveCycleBehavior.Create(AOwner: TComponent);
begin
  inherited;
  FSpeedX := 0;
  FSpeedY := 0;
  FAmplitudeX := 0;
  FAmplitudeY := 0;
end;

function TMoveCycleBehavior.PropertySections(const APropertyName: String): TPropertySections;
begin
  if ArrayContainsString(APropertyName, ['SpeedX', 'SpeedY', 'AmplitudeX', 'AmplitudeY', 'ActiveInEditor']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(APropertyName);
end;

procedure TMoveCycleBehavior.Update(const SecondsPassed: Single; var RemoveMe: TRemoveType);
begin
  inherited;
  if Assigned(Parent) and Parent.Exists then
{$IFDEF CASTLE_DESIGN_MODE}
    if FActiveInEditor then
{$ENDIF}
    begin
      Parent.Translation := Vector3(FSavedTranslationX + Sin(FSpeedX * FSeconds) * FAmplitudeX,
        FSavedTranslationY + Sin(FSpeedY * FSeconds) * FAmplitudeY, Parent.Translation.Z);
      FSeconds := FSeconds + SecondsPassed;
    end;
  if Assigned(Parent) and not Parent.Exists then
    FSeconds := 0;
end;

procedure TMoveCycleBehavior.ParentAfterAttach();
begin
  inherited;
  FSavedTranslationX := Parent.Translation.X;
  FSavedTranslationY := Parent.Translation.Y;
end;

constructor TLifeTimeBehavior.Create(AOwner: TComponent);
begin
  inherited;
  FLifeTimeSeconds := 1;
  FSavedExists := False;
end;

function TLifeTimeBehavior.PropertySections(const APropertyName: String): TPropertySections;
begin
  if ArrayContainsString(APropertyName, ['LifeTimeSeconds', 'ActiveInEditor']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(APropertyName);
end;

procedure TLifeTimeBehavior.Update(const SecondsPassed: Single; var RemoveMe: TRemoveType);
begin
  inherited;
{$IFDEF CASTLE_DESIGN_MODE}
  if FActiveInEditor then
{$ENDIF}
  begin
    if Parent.Exists and not FSavedExists then 
    begin
      FLife := FLifeTimeSeconds;
      FSavedExists := True;
    end;
    if Parent.Exists then 
    begin
      FLife := FLife - SecondsPassed;
      if FLife <= 0 then
      begin
        Reset();
        if Assigned(LifeOver) then
          LifeOver(Parent);
      end;
    end;
  end;
end;

procedure TLifeTimeBehavior.Reset();
begin
  FLife := FLifeTimeSeconds;
  Parent.Exists := False;
  FSavedExists := False;
end;

constructor TMoveUpBehavior.Create(AOwner: TComponent);
begin
  inherited;
  FSpeedX := 0;
  FSpeedY := 1;
  FAttenuation := 1;
end;

function TMoveUpBehavior.PropertySections(const APropertyName: String): TPropertySections;
begin
  if ArrayContainsString(APropertyName, ['SpeedX', 'SpeedY', 'Attenuation', 'ActiveInEditor']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(APropertyName);
end;

procedure TMoveUpBehavior.Update(const SecondsPassed: Single; var RemoveMe: TRemoveType);
begin
  inherited;
{$IFDEF CASTLE_DESIGN_MODE}
  if FActiveInEditor then
{$ENDIF}
    if Assigned(Parent) and Parent.Exists then
    begin
      Parent.Translation := Parent.Translation + Vector3(FSpeedX, FSpeedY, 0) * SecondsPassed;
      FSpeedX := FSpeedX * FAttenuation;
      FSpeedY := FSpeedY * FAttenuation;
    end;
end;

constructor TScalingBehavior.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FSpeedMultiplier := 1;
  FScaleAdd := Vector3(1, 1, 1);
  FScaleAddPersistent := TCastleVector3Persistent.Create(nil);
  FScaleAddPersistent.SetSubComponent(True);
  FScaleAddPersistent.InternalGetValue := GetScaleAddPersistent;
  FScaleAddPersistent.InternalSetValue := SetScaleAddPersistent;
  FScaleAddPersistent.InternalDefaultValue := FScaleAdd;
end;

function TScalingBehavior.GetScaleAddPersistent(): TVector3;
begin
  Result := FScaleAdd;
end;

procedure TScalingBehavior.SetScaleAddPersistent(const AValue: TVector3);
begin
  FScaleAdd := AValue;
end;

function TScalingBehavior.PropertySections(const APropertyName: String): TPropertySections;
begin
  if ArrayContainsString(APropertyName, ['ScaleAddPersistent', 'ActiveInEditor']) then
    Result := [psBasic]
  else
    Result := inherited PropertySections(APropertyName);
end;

procedure TScalingBehavior.Update(const SecondsPassed: Single; var RemoveMe: TRemoveType);
begin
  inherited;
  if Assigned(Parent) and Parent.Exists then
{$IFDEF CASTLE_DESIGN_MODE}
    if FActiveInEditor then
{$ENDIF}
    begin
      Parent.Scale := FSavedScale + (FScaleAdd - Vector3(1, 1, 1)) * FSeconds;
      FSeconds := FSeconds + SecondsPassed * FSpeedMultiplier;
    end;
  if Assigned(Parent) and not Parent.Exists then
  begin
    FSeconds := 0;
    FSavedScale := Vector3(1, 1, 1);
  end;
end;

procedure TScalingBehavior.ParentAfterAttach();
begin
  inherited;
  FSavedScale := Parent.Scale;
end;

procedure TScalingBehavior.Reset();
begin
  FSeconds := 0;
  FSavedScale := Vector3(1, 1, 1);
  FSpeedMultiplier := 1;
end;

end.
