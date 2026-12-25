unit GameEntities;

{$mode delphi}

interface

uses 
// System
  Classes, generics.collections,
// ThirdParty
  PathFind,    
// Own
  gameoptions;

type
  TActor = class(TComponent)
  private
    FLevel: Integer;
    FAssetId: string;
  protected
    FRevealed: Boolean;
    procedure SetLevel(AValue: Integer); virtual;
    function GetVisual(): string; virtual;
    function GetVisualHasSecret(): Boolean; virtual;
  public
    property Level: Integer read FLevel write SetLevel;
    property Visual: string read GetVisual;
    property AssetId: string read FAssetId write FAssetId;
    procedure Reveal();
    property VisualHasSecret: Boolean read GetVisualHasSecret;
  end;

  NHeroWeapon = (hwNo, hwPlus, hwMinus, hwMultiply);
  THero = class(TActor)
  private
    FDead: Boolean;
    FWeapons: array[NHeroWeapon] of Byte;
    FWeapon: NHeroWeapon;
    procedure Die();
    function GetWeapon(AIndex: NHeroWeapon): Byte;
  protected
    function GetVisual(): string; override;
  public
    constructor Create(AOwner: TComponent); override;
    property Dead: Boolean read FDead;
    property Weapon: NHeroWeapon read FWeapon write FWeapon;
    property Weapons[AIndex: NHeroWeapon]: Byte read GetWeapon;
    procedure UseWeapon();
    procedure GiveWeapon(AWeapon: NHeroWeapon);
    procedure IncLevel(AValue: Integer = 1);
  end;

  TEnemy = class(TActor)
  private
    FFormula: string;
  protected
    function CalcLevel(ATower, AStock: Integer): Integer; virtual;
    function GetVisual(): string; override; 
    procedure CreateFormula(ATower, AStock: Integer);
  public
    constructor Create(AOwner: TComponent; ATower, AStock: Integer); overload;
    property Formula: string read FFormula write FFormula;
  end;

  TMiniBoss = class(TEnemy)
  protected
    FVisualFormula: string;
    function GetVisual(): string; override;
    function CalcLevel(ATower, AStock: Integer): Integer; override;
    function GetVisualHasSecret(): Boolean; override;
  public
    constructor Create(AOwner: TComponent; ATower, AStock: Integer); overload;
  end;

  TBoss = class(TEnemy)
  protected
    function CalcLevel(ATower, AStock: Integer): Integer; override;
    function GetVisual(): string; override;
    function GetVisualHasSecret(): Boolean; override;
  public
    constructor Create(AOwner: TComponent; ATower, AStock: Integer); overload;
  end;

  TWeaponLoot = class(TActor)
  private
    FWeapon: NHeroWeapon;
  public
    constructor Create(AOwner: TComponent; AWeapon: NHeroWeapon); reintroduce; overload;
    property Weapon: NHeroWeapon read FWeapon;
    function GetVisual(): string; override;
  end;

  TRoom = class(TComponent)
  private
    FActors: TObjectList<TActor>;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;
    function Fight(out ALevelUp: Integer): Boolean;
    property Actors: TObjectList<TActor> read FActors;
    function HasEnemy(): Boolean;
    function PickWeapon(): NHeroWeapon;
    function CanWinFight(): Boolean;
  end;

  TTower = class(TComponent)
  private
    FRooms: TObjectList<TRoom>;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;
    property Rooms: TObjectList<TRoom> read FRooms;
  end;
  
  TMap = class(TComponent)
  private
    FTowers: TObjectList<TTower>;
    FDifficulty: Integer;
    FLastTower, FLastStock, FHeroTowerIndex, FHeroStockIndex, FTargetTower, FTargetStock: Integer;
    FHero: THero;
    FHeroRoom: TRoom;
    FPathMap: TPathMap;
    FBoss: TBoss;
    function PathFindCost(T, S, Direction: Smallint) : Smallint;
    procedure EnemiesWeakened();
  class var FMap: TMap;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;
    property Towers: TObjectList<TTower> read FTowers;
    property Hero: THero read FHero;
    property LastTower: Integer read FLastTower;
    property LastStock: Integer read FLastStock;
    property HeroStockIndex: Integer read FHeroStockIndex;
    property HeroTowerIndex: Integer read FHeroTowerIndex;
    property HeroRoom: TRoom read FHeroRoom;
    function IsLastTower(ATowerIndex: Integer): Boolean;
    function IsLastStock(AStockIndex: Integer): Boolean;
    function IsFinalRoom(ATowerIndex, AStockIndex: Integer): Boolean;
    function SetHeroRoom(ARoomIndex: Integer): Boolean;
    function IsHeroRoom(ARoomIndex: Integer): Boolean;
    function GetRoomIndex(ATowerIndex, AStockIndex: Integer): Integer;
    function GetRoomByIndex(ARoomIndex: Integer): TRoom;
    function IsRoomReachable(ATowerIndex, AStockIndex: Integer): Boolean;
    function Score(ATimeLeft: Integer): Integer;
    function BossCap(): Integer;
  class function Map(): TMap;
  class procedure Die();
  end;

const
  GameSeconds: array[NDifficulty] of Integer = (0, 120, 240, 360, 480);
  WeaponToOperation: array[NHeroWeapon] of string = ('', '+', '-', '*');

implementation

uses 
// System
  SysUtils, typinfo, Math,
// Castle  
  castlelog,
// Own  
  Common, gameviewgame, imagescomponent, bonuscomponent;

const
  SchoolLevel = 8;
  SchoolBossLevel = 100;
  SchoolBossVisual = '10?';
  SchoolRooms: array[1..2, 1..4] of record L, F: Integer; W: NHeroWeapon; end = 
  (((L: 0; F: 0; W: hwNo), (L: 7; F: 0; W: hwNo), (L: 12; F: 1; W: hwMinus), (L: 40; F: 4; W: hwPlus)), 
  ((L: 15; F: 0; W: hwNo), (L: 35; F: 0; W: hwMultiply), (L: 54; F: 2; W: hwNo), (L: 50; F: 1; W: hwNo)));

procedure TActor.SetLevel(AValue: Integer);
begin
  FLevel := AValue;
end;

function TActor.GetVisual(): string;
begin
  Result := FLevel.ToString();
end;

procedure TActor.Reveal();
begin
  FRevealed := True;
end;

function TActor.GetVisualHasSecret(): Boolean;
begin
  Result := False;
end;

constructor TRoom.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FActors := TObjectList<TActor>.Create(True);
end;

destructor TRoom.Destroy();
begin
  FreeAndNil(FActors);
  inherited Destroy();
end;

function TRoom.CanWinFight(): Boolean;
begin
  Result := IIF(IsEternal, True, TMap.Map.Hero.Level >= FActors[0].Level);
end;

function TRoom.Fight(out ALevelUp: Integer): Boolean;
var
  LHeroArmed: Boolean;
  LLootWeapon, LLootChanceModifier: Integer;
  LIsMiniBoss: Boolean;
  function LevelUp(AValue: Integer): Integer;
  var
    LBonus: RBonus;
  begin
    Result := AValue;
    if HasBonus(sgNone, LBonus, ggExp) then
      Result := Ceil(AValue * (100 + LBonus.Value) / 100);
  end;
begin
  if not HasEnemy() then
    Exit(True);
  LIsMiniBoss := FActors[0] is TMiniBoss;
  LHeroArmed := TMap.Map.Hero.Weapon <> hwNo;
  Result := CanWinFight() or (IsBanish and not LHeroArmed);
  if Result then
  begin
    if not CanWinFight() and IsBanish then
      ClearBonuses();
    //WritelnLog(Format('Hero level %d defeated enemy level %d in tower %d stock %d', 
    //  [TMap.Map.Hero.Level, FActors[0].Level, TMap.Map.HeroTowerIndex, TMap.Map.HeroStockIndex]));
    ALevelUp := LevelUp(FActors[0].Level div Max(1, TMap.Map.HeroTowerIndex * 2));
    TMap.Map.Hero.IncLevel(ALevelUp);
    LLootChanceModifier := IIF(IsEternal or (FActors[0] is TBoss), 0, IIF(LIsMiniBoss, 100, 1));
    FActors.Delete(0);
    // 25% chance to spawn random weapon loot if not armed, 50% to spawn same weapon if armed
    if (Random(100) < (25 + 25 * Ord(LHeroArmed)) * LLootChanceModifier) and not IsSchool() then
    begin    
      LLootWeapon := IIF(LHeroArmed, Ord(TMap.Map.Hero.Weapon), Random(3) + 1);
      FActors.Add(TWeaponLoot.Create(nil, NHeroWeapon(LLootWeapon)));
    end;
    if IsSchool() and not TMap.Map.IsFinalRoom(TMap.Map.HeroTowerIndex + 1, TMap.Map.HeroStockIndex + 1)
      and (SchoolRooms[TMap.Map.HeroTowerIndex + 1, TMap.Map.HeroStockIndex + 1].W <> hwNo) then
      FActors.Add(TWeaponLoot.Create(nil, SchoolRooms[TMap.Map.HeroTowerIndex + 1, TMap.Map.HeroStockIndex + 1].W));
    if LIsMiniBoss then
      TMap.Map.EnemiesWeakened();
  end
  else
    TMap.Map.Hero.Die();
end;

function TRoom.HasEnemy(): Boolean;
begin
  Result := (FActors.Count > 0) and Assigned(FActors[0]) and (FActors[0] is TEnemy);
end;

function TRoom.PickWeapon(): NHeroWeapon;
var
  LWeapon: TWeaponLoot;
begin
  Result := hwNo;
  if FActors.Count > 0 then
  begin
    LWeapon := FActors[0] as TWeaponLoot;
    TMap.Map.Hero.GiveWeapon(LWeapon.Weapon);
    Result := LWeapon.Weapon;
    FActors.Delete(0);
  end;
end;

constructor TTower.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FRooms := TObjectList<TRoom>.Create(True);
end;

destructor TTower.Destroy();
begin
  FreeAndNil(FRooms);
  inherited Destroy();
end;

constructor TMap.Create(AOwner: TComponent);
var
  T, R: Integer;
  LTower: TTower;
  LRoom: TRoom;
begin
  inherited Create(AOwner);
  FMap := Self;
  FHero := THero.Create(nil);
  FTowers := TObjectList<TTower>.Create(True);
  FDifficulty := Ord(Difficulty()) - 1;
  FLastTower := IIF(IsSchool(), 2, 3 + FDifficulty);
  FLastStock := Min(LastTower + 3, 8);
  FBoss := TBoss.Create(nil, LastTower, FLastStock);
  for T := 1 to LastTower do
  begin
    LTower := TTower.Create(nil);
    FTowers.Add(LTower);
    FLastStock := Min(T + 3, 8);
    for R := 1 to FLastStock do
    begin
      LRoom := TRoom.Create(nil);
      LTower.FRooms.Add(LRoom);
      if IsFinalRoom(T, R) then
        LRoom.Actors.Add(FBoss)
      else if (T <> LastTower) and ((T <> 1) or IsSchool) and (R = FLastStock) then
        LRoom.Actors.Add(TMiniBoss.Create(nil, T, R))
      else if (T <> 1) or (R <> 1) then
        LRoom.Actors.Add(TEnemy.Create(nil, T, R))     
    end;
  end;
  SetHeroRoom(0);
end;

destructor TMap.Destroy();
begin
  FreeAndNil(FHero);
  FreeAndNil(FTowers);
  inherited Destroy();
end;

class function TMap.Map(): TMap;
begin
  if FMap = nil then
    FMap := TMap.Create(ViewGame);
  Result := FMap;
end;

class procedure TMap.Die();
begin
  FreeAndNil(FMap);
end;

function TMap.IsLastTower(ATowerIndex: Integer): Boolean;
begin
  Result := ATowerIndex = FLastTower;
end;

function TMap.IsLastStock(AStockIndex: Integer): Boolean;
begin
  Result := AStockIndex = FLastStock;
end;

function TMap.IsFinalRoom(ATowerIndex, AStockIndex: Integer): Boolean;
begin
  Result := IsLastTower(ATowerIndex) and IsLastStock(AStockIndex);
end;

function TMap.SetHeroRoom(ARoomIndex: Integer): Boolean;
var
  LTowerIndex, LStockIndex: Integer;
begin
  LTowerIndex := ARoomIndex div 10;
  LStockIndex := ARoomIndex mod 10;
  FPathMap := nil;
  //WriteLnLog(Format('SX%d SY%d TX%d TY%d', [FHeroTowerIndex, FHeroStockIndex, LTowerIndex, LStockIndex]));
  if not IsRoomReachable(LTowerIndex, LStockIndex) then
    Exit(False);
  FHeroRoom := FTowers[LTowerIndex].Rooms[LStockIndex];
  FHeroTowerIndex := LTowerIndex;
  FHeroStockIndex := LStockIndex;
  Result := True;
  FTargetTower := FHeroTowerIndex;
  FTargetStock := FHeroStockIndex;
  FPathMap := MakePathMap(FTowers.Count, FTowers.Last.Rooms.Count, FHeroTowerIndex, FHeroStockIndex, PathFindCost);
end;

function TMap.IsHeroRoom(ARoomIndex: Integer): Boolean;
begin
  Result := FHeroRoom = GetRoomByIndex(ARoomIndex);
end;

function TMap.GetRoomIndex(ATowerIndex, AStockIndex: Integer): Integer;
begin
  Result := ATowerIndex * 10 + AStockIndex;
  if (ATowerIndex < 0) or (ATowerIndex >= FTowers.Count) or 
    (AStockIndex < 0) or (AStockIndex >= FTowers[ATowerIndex].Rooms.Count) then
    Result := -1;
end;

function TMap.GetRoomByIndex(ARoomIndex: Integer): TRoom;
begin
  Result := FTowers[ARoomIndex div 10].Rooms[ARoomIndex mod 10];
end;

function TMap.PathFindCost(T, S, Direction: Smallint) : Smallint;
var
  LT, LS: Integer;
begin
  LT := T - DirToDX(Direction);
  LS := S - DirToDY(Direction);
  Result := Ord((Direction mod 2 = 0) and (T >= 0) and (S >= 0) and (T < FTowers.Count) and (S < FTowers[T].Rooms.Count) 
    and (((LT = FTargetTower) and (LS = FTargetStock))
    or (not FTowers[T].Rooms[S].HasEnemy() or not FTowers[LT].Rooms[LS].HasEnemy()))) * 2 - 1;
end;

function TMap.IsRoomReachable(ATowerIndex, AStockIndex: Integer): Boolean;
begin
  FTargetTower := ATowerIndex;
  FTargetStock := AStockIndex;  
  if Assigned(FPathMap) then
    Result := FindPathOnMap(FPathMap, ATowerIndex, AStockIndex) <> nil
  else
    Result := FindPath(FTowers.Count, FTowers.Last.Rooms.Count, FHeroTowerIndex, FHeroStockIndex, ATowerIndex, AStockIndex, PathFindCost) <> nil;
end;

procedure TMap.EnemiesWeakened();
var
  T, Q, I: Integer;
  LActor: TActor;
  LActors: TArray<TActor>;
begin
  Setlength(LActors, 32);
  Q := 0;
  for T := 0 to Towers.Count - 1 do
    for LActor in Towers[T].Rooms[Towers[T].Rooms.Count - 1].Actors do
      if LActor is TMiniBoss then
        for I := 1 to Length(LActor.Visual) do
          if LActor.Visual[I] = '?' then
            LActors[PostInc(Q)] := LActor;
  if Q > 1 then
    LActor := LActors[Random(Q)]
  else if Q = 1 then
    LActor := LActors[0]
  else
    Exit;
  for I := Length(LActor.Visual) downto 1 do
    if LActor.Visual[I] = '?' then
    begin  
      (LActor as TMiniBoss).FVisualFormula[I] := (LActor as TMiniBoss).Formula[I];
      if Random(2) = 0 then
        Break;
    end;
end;

function TMap.Score(ATimeLeft: Integer): Integer;
begin
  Result := Hero.Level + ATimeLeft;
end;

function TMap.BossCap(): Integer;
begin
  Result := FBoss.Level * 95 div 100 - (Random(5) + 5) * (FDifficulty + 1)
end;

constructor TEnemy.Create(AOwner: TComponent; ATower, AStock: Integer);
begin
  inherited Create(AOwner);
  FLevel := CalcLevel(ATower, AStock);
  FAssetId := Images.ImageUrl(NActorPicture(Ord(apEnemy1) + Random(3)));
  CreateFormula(ATower, AStock);
end;

function TEnemy.CalcLevel(ATower, AStock: Integer): Integer;
begin
  Result := (ATower + Random(AStock)) * Max(ATower + 1, AStock + Random(10) - ATower)
    * (ATower + Random(Ord(ATower > 1) + 1)) * (ATower - Random(Ord(ATower > 1) + 1)) 
    + Ord(ATower > 1) * (Random(Max(7, 2 * ATower + 2 * AStock - 11)) + 17);
  if ATower = 1 then
    Result := TMap.Map.Hero.Level * (AStock - 1) - Random(AStock)
  else
    Result := Min(TMap.Map.BossCap(), Result);
  if IsSchool() then
    Result := SchoolRooms[ATower, AStock].L;
end;

constructor TWeaponLoot.Create(AOwner: TComponent; AWeapon: NHeroWeapon);
begin
  inherited Create(AOwner);
  FWeapon := AWeapon;
  FAssetId := Images.WeaponUrl(Ord(AWeapon));
end;

function TWeaponLoot.GetVisual(): string;
begin
  Result := '';
end;

procedure TEnemy.CreateFormula(ATower, AStock: Integer);
var
  LOp: Integer;
  a1, a2: Integer;
begin
  LOp := 0;
  a1 := Min(16, (Ord(Difficulty()) + 1) * 4);
  while a1 > 1 do
  begin
    if Level mod a1 = 0 then
      Break;
    a1 := a1 - 1;
  end;
  if (a1 > 1) and (ATower > 1) and (Random(2) = 0) then
    LOp := a1 
  else
    LOp := Random(2);
  if IsSchool() and (ATower <= High(SchoolRooms)) and (AStock <= High(SchoolRooms[ATower])) then
  begin  
    //WriteLnLog(Atower.ToString() + AStock.ToString()); 
    LOp := SchoolRooms[ATower, AStock].F;
  end;

  if LOp = 0 then
  begin
    a1 := IIF(IsSchool(), 5, Max(Min(1, FLevel div 10), Min(Random(FLevel * 2 div 3), FLevel div 2)));
    a2 := FLevel - a1;
    FFormula := Format('%d+%d', [a2, a1]);
  end
  else if LOp = 1 then
  begin
    a1 := IIF(IsSchool(), 5, Max(1, Random(FLevel div 2)));
    a2 := FLevel + a1;
    FFormula := Format('%d-%d', [a2, a1]);
  end
  else
  begin
    a2 := FLevel div LOp;
    FFormula := Format('%d*%d', [a2, LOp]);
  end;
end;

function TEnemy.GetVisual(): string;
begin
  Result := IIF(FRevealed, FLevel.ToString, FFormula);
end;

function TBoss.CalcLevel(ATower, AStock: Integer): Integer;
begin
  if IsSchool() then
    Exit(SchoolBossLevel);
  case Difficulty() of
    gdEasy: Result := 444;
    gdNormal: Result := 1000 + Random(5) * 100 + 40 + ValueOrZero(4); 
    gdHard: Result := 2400 + Random(5) * 10 + ValueOrZero(4); 
    gdInsane: Result := 4000 + Random(5) * 100 + ValueOrZero(40) + ValueOrZero(4);  
  end;
end;

function TBoss.GetVisual(): string;
begin
  if IsSchool() then
    Exit(IIF(FRevealed, FLevel.ToString, SchoolBossVisual));
  if FRevealed then
    Exit(FLevel.ToString);
  Result := IIF(Level div 1000 = 0, '', (Level div 1000).ToString);
  Result := Result + IIF(Level mod 1000 div 100 = 4, '4', '?');
  Result := Result + IIF(Level mod 1000 mod 100 div 10 = 4, '4', '?');
  Result := Result + IIF(Level mod 10 = 4, '4', '?');
end;

function TBoss.GetVisualHasSecret(): Boolean;
begin
  Result := True;
end;

constructor TBoss.Create(AOwner: TComponent; ATower, AStock: Integer);
begin
  inherited Create(AOwner, ATower, AStock);
  FAssetId := Images.ImageUrl(apBoss);
end;

constructor THero.Create(AOwner: TComponent);
var
  LAntiDifficulty: Integer;
begin
  inherited Create(AOwner);
  FAssetId := Images.ImageUrl(apHero);
  if IsSchool() then
    FLevel := SchoolLevel
  else
  begin
    LAntiDifficulty := Ord(High(NDifficulty)) - Ord(Difficulty());
    FLevel := 8 + Random(4 + LAntiDifficulty);
    FWeapons[hwPlus] := Ord(not IsEternal) * (2 + Random(2 + LAntiDifficulty div 2) + WeaponBonus(sgShuriken));
    FWeapons[hwMinus] := Ord(not IsEternal) * (1 + Random(2 + LAntiDifficulty div 2) + WeaponBonus(sgKunai));
    FWeapons[hwMultiply] := Ord(not IsEternal) * (1 + Random(2 + LAntiDifficulty div 2) + WeaponBonus(sgStar));
  end;
end;

procedure THero.Die();
begin
  FDead := True;
  AssetId := Images.ImageUrl(apBlood);
end;

function THero.GetWeapon(AIndex: NHeroWeapon): Byte;
begin
  Result := FWeapons[AIndex];
end;

procedure THero.UseWeapon();
begin
  FWeapons[FWeapon] := Max(0, FWeapons[FWeapon] - 1);
end;

procedure THero.GiveWeapon(AWeapon: NHeroWeapon);
begin
  Inc(FWeapons[AWeapon]);
end;

procedure THero.IncLevel(AValue: Integer = 1);
begin
  Inc(FLevel, AValue);
end;

function THero.GetVisual(): string;
begin
  Result := IIF(IsEternal, '', inherited);
end;

constructor TMiniBoss.Create(AOwner: TComponent; ATower, AStock: Integer);
var
  I, LReroll: Integer;
begin
  inherited Create(AOwner, ATower, AStock);
  FAssetId := Images.ImageUrl(NActorPicture(Ord(apMiniBoss1) + Random(2)));
  FVisualFormula := Formula;
  LReroll := 0;
  if not IsSchool() then
  for I := 2 to Length(FVisualFormula) do
    if (Formula[I] in ['0'..'9']) then
    begin
      if Random(Ord(High(NDifficulty)) - Ord(Difficulty()) + 2) = 0 then
      begin
        FVisualFormula[I] := '?';
        LReroll := 0;
      end  
      else
        Inc(LReroll);
      if (LReroll > 2) or (I = Length(FVisualFormula)) then
      begin
        FVisualFormula[I] := '?';
        LReroll := 0;
      end;
    end;
end;

function TMiniBoss.GetVisual(): string;
begin
  Result := IIF(FRevealed, FLevel.ToString, FVisualFormula);
end;

function TMiniBoss.GetVisualHasSecret(): Boolean;
begin
  Result := not FRevealed and FVisualFormula.Contains('?');
end;

function TMiniBoss.CalcLevel(ATower, AStock: Integer): Integer;
begin
  Result := inherited CalcLevel(ATower, AStock);
  if not IsSchool() then
    Inc(Result, (100 + Random(50)) * ATower);
  Result := Min(TMap.Map.BossCap(), Result);
end;

end.