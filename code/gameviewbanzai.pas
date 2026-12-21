unit GameViewBanzai;

{$mode delphi}

interface

uses 
// system
  Classes,
// castle
  CastleVectors, CastleUIControls, CastleControls, CastleKeysMouse, CastleScene, castlesoundengine,
// Own
  RoomComponent, Behaviors;

type
  TViewBanzai = class(TCastleView)
  published
    { Components designed using CGE editor.
      These fields will be automatically initialized at Start. }
    TimerClose: TCastleTimer;
    SoundBanzai: TCastleSound;
    ImageBanzai: TCastleImageTransform;
  public
    CallbackRoomComponent: TRoomComponent;
    constructor Create(AOwner: TComponent); override;
    procedure Start; override;
  private
    FScalingBehavior: TScalingBehavior;
    FOriginalVolume: Single;
    procedure TimerCloseTick(Sender: TObject);
  end;

var
  ViewBanzai: TViewBanzai;

implementation

uses
// Own
  gameviewgame, gameoptions;

constructor TViewBanzai.Create(AOwner: TComponent);
begin
  inherited;
  DesignUrl := 'castle-data:/gameviewbanzai.castle-user-interface';
  FScalingBehavior := TScalingBehavior.Create(Self);
  DesignPreload := True;
end;

procedure TViewBanzai.Start;
begin
  inherited;
  InterceptInput := True;
  TimerClose.OnTimer := TimerCloseTick;  
  FScalingBehavior.ScaleAdd := Vector3(2, 2, 2);
  ImageBanzai.AddBehavior(FScalingBehavior);
  if FOriginalVolume = 0 then
    FOriginalVolume := SoundBanzai.Volume;
  SoundBanzai.Volume := FOriginalVolume * SoundLevelToVolume();
  SoundEngine.Play(SoundBanzai);
end;

procedure TViewBanzai.TimerCloseTick(Sender: TObject);
var
  LRoomComponent: TRoomComponent;
begin
  FScalingBehavior.Reset();
  Container.PopView();
  if Assigned(CallbackRoomComponent) then
  begin
    LRoomComponent := CallbackRoomComponent;
    CallbackRoomComponent := nil;
    ViewGame.RunFight(LRoomComponent);
  end;
end;

end.
