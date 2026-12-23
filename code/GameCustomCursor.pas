{taken and reworked from castle_game_engine\examples\user_interface\custom_cursor\code\gamecustomcursor.pas}

unit GameCustomCursor;

{$mode delphi}

interface

uses 
// System
  SysUtils, Classes,
// Castle
  CastleUIControls, CastleKeysMouse, CastleVectors, CastleControls;

type
  NCursorType = (ctMain);

  TCustomCursor = class(TCastleUserInterface)
  strict private
    FAnimatedCursorOwner: TComponent;
    FAnimatedCursorUi: TCastleUserInterface;
    FCursorUi: TCastleUserInterface;
    FCursorDebugDot: TCastleRectangleControl;
    FCursorType: NCursorType;
    procedure SetCursorType(const Value: NCursorType);
    procedure UpdateStyle();
    procedure UpdateCursorPosition(const V: TVector2);
  private class var FInstance: TCustomCursor;
  public
    constructor Create(AOwner: TComponent); override;
    property CursorType: NCursorType read FCursorType write SetCursorType default ctMain;
    function Motion(const Event: TInputMotion): Boolean; override;
    procedure InternalSetContainer(const Value: TCastleContainer); override;
    procedure VisibleChange(const Changes: TCastleUserInterfaceChanges;
      const ChangeInitiatedByChildren: boolean = false); override;
    
    class function Instance(): TCustomCursor; 
  end;

implementation

uses
// Castle
  CastleWindow, CastleColors
// Own
  ;

class function TCustomCursor.Instance(): TCustomCursor;
begin
  if not Assigned(FInstance) then
    FInstance := TCustomCursor.Create(Application);
  Result := FInstance;  
end;

constructor TCustomCursor.Create(AOwner: TComponent);
begin
  inherited;
  KeepInFront := True;
  FullSize := True;
  //Cursor := mcForceNone;

  FAnimatedCursorOwner := TComponent.Create(Self);
  FAnimatedCursorUi := UserInterfaceLoad('castle-data:/gameviewcursor.castle-user-interface', FAnimatedCursorOwner);
  { Shift, to make cursor pivot (where the cursor is visually pointing) perfect.
    Note that this assumes that RootGroup in animated_cursor.castle-user-interface has FullSize=false. }
  FAnimatedCursorUi.Anchor(vpBottom, -90);
  FAnimatedCursorUi.Anchor(hpLeft, -20);

  { FCursorUi will contain, as child, FImageCursorUi or FAnimatedCursorUi.
    This makes it easy to implement UpdateCursorPosition that just moves FCursorUi. }
  FCursorUi := TCastleUserInterface.Create(Self);
  InsertFront(FCursorUi);

  { FCursorDebugDot is a debug UI.
    It shows you where is the (0,0) point of the FCursorUi,
    which corresponds to the Container.MousePosition.
    Looking at it, you should adjust shift of FAnimatedCursorUi and FImageCursorUi,
    such that their "visual pivot" (where they point at) is at the red dot.
    For actual game, you should hide this. }
  FCursorDebugDot := TCastleRectangleControl.Create(Self);
  FCursorDebugDot.Exists := False; // hide this for the actual game
  FCursorDebugDot.Color := Red;
  FCursorDebugDot.Width := 1;
  FCursorDebugDot.Height := 1;
  //FCursorUi.InsertFront(FCursorDebugDot); this will be done in each UpdateStyle

  // initialize default CursorType
  FCursorType := ctMain;
  UpdateStyle();
end;

procedure TCustomCursor.SetCursorType(const Value: NCursorType);
begin
  if FCursorType <> Value then
  begin
    FCursorType := Value;
    UpdateStyle();
  end;
end;

procedure TCustomCursor.UpdateStyle();
begin
  FCursorUi.ClearControls;
  FCursorUi.InsertFront(FCursorDebugDot);
  case FCursorType of
    ctMain: FCursorUi.InsertFront(FAnimatedCursorUi);
  end;
end;

procedure TCustomCursor.VisibleChange(const Changes: TCastleUserInterfaceChanges;
  const ChangeInitiatedByChildren: boolean);
begin
  inherited;
  // show cursor at proper place when you toggle Exists to true
  if (chExists in Changes) and (Container <> nil) then
  begin
    UpdateCursorPosition(Container.MousePosition);
  end;
end;

procedure TCustomCursor.InternalSetContainer(const Value: TCastleContainer);
begin
  if Assigned(Container) and Assigned(Container.CurrentFrontView) and not Assigned(Value) then
    Cursor := mcDefault;
  
  inherited;
  if Value <> nil then
  begin
    // show cursor at proper place before even it is moved
    UpdateCursorPosition(Value.MousePosition);
    Container.ForceCaptureInput := Self;
    Cursor := mcForceNone;
  end;
end;

function TCustomCursor.Motion(const Event: TInputMotion): Boolean;
begin
  Result := inherited;
  if Result then Exit;

  UpdateCursorPosition(Event.Position);
end;

procedure TCustomCursor.UpdateCursorPosition(const V: TVector2);
begin
  FCursorUi.Anchor(hpLeft, V.X / UIScale);
  FCursorUi.Anchor(vpBottom, V.Y / UIScale);
end;

end.
