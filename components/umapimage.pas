unit uMapImage;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, Fgl, Controls, Forms, Graphics, ExtDlgs, DOM, XMLRead,
  XMLWrite, System.UITypes, BGRABitmap, BGRABitmapTypes, uSciDM3,
  uCoordinates, uMarker, uImageViewer, uMapScale, uMapFeatures, uMapRaster,
  uColorBar, uParticles;

type
  TMapTool = (mtNone, mtSelect, mtScaleBar, mtReference, mtPoint, mtPolyline,
              mtPolygon, mtDistance, mtAngle, mtProfile, mtColorBar, mtRegion,
              mtParticle);

  TScaleBarPickedEvent = procedure(Sender: TObject; const P1, P2: TCurvePoint) of object;
  TReferencePickedEvent = procedure(Sender: TObject; const ImgPts: TScalePoints) of object;
  TFeatureEvent = procedure(Sender: TObject; Feature: TMapFeature) of object;

  TProfilePoint = record
    S, X, Y: Double;
    Value: Double;
    Z: Double;
    R, G, B: Byte;
  end;
  TProfileData = array of TProfilePoint;

  // Undo state: features and particle outlines
  TMapSnapshot = class(TObject)
  public
    Features: TMapFeatureList;
    Particles: TParticleArray;
    constructor Create;
    destructor Destroy; override;
  end;
  TFeatureSnapshots = specialize TFPGObjectList<TMapSnapshot>;

  // Calibrated 2D image (map, micrograph) with measurements and features
  TMapImage = class(TImageViewer)
  protected
    FMapScale: TMapScale;
    FFeatures: TMapFeatureList;
    FUndo: TFeatureSnapshots;
    FRedo: TFeatureSnapshots;
    FRaster: TMapRaster;
    FColorBar: TColorBar;
    FParticles: TParticleAnalysis;
    FShowParticles: Boolean;
    FSourceFile: TFileName;

    FTool: TMapTool;
    FPending: TMapFeature;
    FRubber: TCurvePoint;
    FHasRubber: Boolean;
    FSelected: Integer;
    FDragUndoDone: Boolean;
    FKeyMarker: TMarker;
    FSelParticles: TIntegerDynArray;
    FCutting: Boolean;
    FCutStart: TCurvePoint;
    FHoverParticle: Integer;
    FFeatureColor: TColor;

    FOnScaleBarPicked: TScaleBarPickedEvent;
    FOnReferencePicked: TReferencePickedEvent;
    FOnColorBarPicked: TScaleBarPickedEvent;
    FOnFeatureAdded: TFeatureEvent;
    FOnSelectionChanged: TNotifyEvent;

    procedure SetTool(Value: TMapTool);
    procedure SetSelected(Value: Integer);
    function GetSelectedFeature: TMapFeature;
    function GetCanUndo: Boolean;
    function GetCanRedo: Boolean;
    function GetHasRaster: Boolean;
    procedure MapScaleChanged(Sender: TObject);

    function ToolKind(ATool: TMapTool): TFeatureKind;
    function ImagePoint(X, Y: Integer): TCurvePoint;
    procedure CompletePending;
    procedure PushUndo;
    procedure DropUndo;
    function TakeSnapshot: TMapSnapshot;
    procedure ApplySnapshot(Snap: TMapSnapshot);
    procedure PrepareParticles;
    function IsParticleSelected(Id: Integer): Boolean;
    procedure SelectParticle(Id: Integer; Add: Boolean);
    procedure ParticleMessage(const Msg: String);
    function ReadDM3(const FileName: TFileName; LoadDisplay: Boolean): Boolean;
    function ParticleCancel: Boolean;
    procedure ParticleProgress(Percent: Integer);
    procedure SetShowParticles(Value: Boolean);
    function ParticleHint(Id: Integer): String;
    procedure RepaintParticle(Id: Integer);
    procedure SetHoverParticle(Id: Integer);
    procedure MouseLeave; override;
    procedure DoOnShowHint(HintInfo: PHintInfo); override;
    function CanStartRegion(Shift: TShiftState): Boolean; override;

    procedure SetEditingBox(Value: Boolean); override;
    procedure ImageSizeChanged; override;
    procedure ScaleContent(Factor: Double); override;
    procedure SyncMarkersFromModel; override;
    procedure DrawContent(const PaintRect: TRect); override;
    function MarkerRemoving(Marker: TMarker; RealDelete: Boolean): Boolean; override;
    function HandleMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean; override;
    function HandleMouseMove(Shift: TShiftState; X, Y: Integer): Boolean; override;
    function HandleMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean; override;
    function RubberRect: TRect;
    procedure AfterMarkerMove(Marker: TMarker; NewPos: TCurvePoint); override;
    procedure MarkerDropDone; override;
    procedure DblClick; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    procedure Reset; override;
    procedure ShiftActiveMarker(Delta: TPoint); override;

    function LoadImageFile(const FileName: TFileName): Boolean;
    function LoadDM3(const FileName: TFileName): Boolean;

    procedure FinishFeature;
    procedure CancelFeature;
    procedure DeleteSelectedFeature;
    procedure ClearFeatures;
    procedure Undo;
    procedure Redo;

    function MapCoordAt(X, Y: Integer): TCurvePoint;
    function ImageValue(const P: TCurvePoint): Double;
    function ValueAt(X, Y: Integer): Double;
    function Profile(Feature: TMapFeature): TProfileData;
    procedure SaveProfileCSV(Feature: TMapFeature; const FileName: String);

    procedure SetColorBar(const P1, P2: TCurvePoint; V1, V2: Double;
                          ALogScale: Boolean; const AUnits: String);
    procedure ClearColorBar;
    function ColorValue(const P: TCurvePoint): Double;
    function ZAt(X, Y: Integer): Double;
    function SaveZGridCSV(Region: TRect; Step: Integer; const FileName: String): Boolean;

    function AnalyzeParticles(Region: TRect): Boolean;
    procedure DeleteSelectedParticles;
    function SplitSelectedParticle: Boolean;
    function MergeSelectedParticles: Boolean;
    procedure ClearParticleSelection;
    procedure DeleteAllParticles;
    function SmoothParticles: Boolean;
    function ParticleUnder(X, Y: Integer): Integer;
    function ParticleInfo(Id: Integer): String;

    function SaveToXML(FileName: TFileName): Boolean;
    function LoadFromXML(FileName: TFileName; PictureDlg: TOpenPictureDialog = nil): Boolean;

    property MapScale: TMapScale read FMapScale;
    property Features: TMapFeatureList read FFeatures;
    property Raster: TMapRaster read FRaster;
    property ColorBar: TColorBar read FColorBar;
    property Particles: TParticleAnalysis read FParticles;
    property SelectedParticles: TIntegerDynArray read FSelParticles;
    property ShowParticles: Boolean read FShowParticles write SetShowParticles;
    property HasRaster: Boolean read GetHasRaster;
    property SourceFile: TFileName read FSourceFile;
    property Tool: TMapTool read FTool write SetTool;
    property PendingFeature: TMapFeature read FPending;
    property SelectedIndex: Integer read FSelected write SetSelected;
    property SelectedFeature: TMapFeature read GetSelectedFeature;
    property CanUndo: Boolean read GetCanUndo;
    property CanRedo: Boolean read GetCanRedo;
  published
    property FeatureColor: TColor read FFeatureColor write FFeatureColor default clRed;
    property OnScaleBarPicked: TScaleBarPickedEvent read FOnScaleBarPicked write FOnScaleBarPicked;
    property OnReferencePicked: TReferencePickedEvent read FOnReferencePicked write FOnReferencePicked;
    property OnColorBarPicked: TScaleBarPickedEvent read FOnColorBarPicked write FOnColorBarPicked;
    property OnFeatureAdded: TFeatureEvent read FOnFeatureAdded write FOnFeatureAdded;
    property OnSelectionChanged: TNotifyEvent read FOnSelectionChanged write FOnSelectionChanged;
  end;

implementation

const
  MaxUndo = 50;
  HitTolerance = 6;

// Empty CSV field for undefined values
function CSVFloat(Value: Double): String;
begin
  if IsNan(Value) then
    Result := ''
  else
    Result := XMLFloat(Value);
end;

//=============================|TMapImage|====================================//
constructor TMapSnapshot.Create;
begin
  inherited Create;
  Features := TMapFeatureList.Create;
  SetLength(Particles, 0);
end;


destructor TMapSnapshot.Destroy;
begin
  Features.Free;
  inherited Destroy;
end;


constructor TMapImage.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FMapScale := TMapScale.Create;
  FFeatures := TMapFeatureList.Create;
  FUndo := TFeatureSnapshots.Create;
  FRedo := TFeatureSnapshots.Create;
  FColorBar := TColorBar.Create;
  FParticles := TParticleAnalysis.Create;
  FParticles.OnCancel := @ParticleCancel;
  FParticles.OnProgress := @ParticleProgress;
  FShowParticles := True;
  FFeatureColor := clRed;
  FSelected := -1;
end;


destructor TMapImage.Destroy;
begin
  FPending.Free;
  FParticles.Free;
  FColorBar.Free;
  FRaster.Free;
  FRedo.Free;
  FUndo.Free;
  FFeatures.Free;
  FMapScale.Free;

  inherited Destroy;
end;


procedure TMapImage.Reset;
begin
  FMapScale.OnChange := nil;
  FMapScale.Clear;
  FMapScale.OnChange := @MapScaleChanged;

  FFeatures.Clear;
  FUndo.Clear;
  FRedo.Clear;
  FreeAndNil(FPending);
  FreeAndNil(FRaster);
  FColorBar.Clear;
  FParticles.Clear;
  FParticles.ReleaseImage;
  SetLength(FSelParticles, 0);
  FCutting := False;
  FHoverParticle := 0;
  FSourceFile := '';
  FHasRubber := False;
  FSelected := -1;

  inherited Reset;
end;


procedure TMapImage.MapScaleChanged(Sender: TObject);
begin
  // Particle sizes follow the calibration
  if FParticles.Ready then
    FParticles.Remeasure;
  IsChanged := True;
  RepaintAll;
end;


function TMapImage.GetHasRaster: Boolean;
begin
  Result := Assigned(FRaster) and (FRaster.Width = PlotImg.Width) and
            (FRaster.Height = PlotImg.Height);
end;


function TMapImage.ImagePoint(X, Y: Integer): TCurvePoint;
begin
  Result := TCurvePoint.Create(X/Zoom, Y/Zoom);
end;


function TMapImage.MapCoordAt(X, Y: Integer): TCurvePoint;
begin
  Result := FMapScale.ImgToMap(ImagePoint(X, Y));
end;


function TMapImage.ImageValue(const P: TCurvePoint): Double;
begin
  if HasRaster then
    Result := FRaster.Sample(P.X, P.Y)
  else if ImageIsLoaded then
    Result := Luminance(PlotImg.GetPixel(Single(P.X), Single(P.Y)))
  else
    Result := NaN;
end;


function TMapImage.ValueAt(X, Y: Integer): Double;
begin
  Result := ImageValue(ImagePoint(X, Y));
end;


function TMapImage.ReadDM3(const FileName: TFileName; LoadDisplay: Boolean): Boolean;
var
  DM3: TSciDM3;
  Bmp: TBGRABitmap;
  Stream: TMemoryStream;
  AxX, AxY: TTriple;
begin
  Result := False;
  DM3 := TSciDM3.CreateFile(nil, FileName);
  try
    try
      DM3.ParseDM3;
      if not DM3.IsParsed then Exit;
      if (DM3.ImageHeight < 2) then
        raise Exception.CreateFmt('"%s" holds a 1D spectrum or profile, not an image.',
                                  [ExtractFileName(FileName)]);

      FreeAndNil(FRaster);
      FRaster := TMapRaster.Create;
      FRaster.LoadFromDM3(DM3, -1);

      if LoadDisplay then
      begin
        // DM display limits, except for summed spectrum images
        if (DM3.ImageDepth > 1) then
        begin
          Bmp := FRaster.ToBitmap(FRaster.MinValue, FRaster.MaxValue);
          if Assigned(OnPrintMessage) then
            OnPrintMessage(Self, Format('%s: sum of %d slices', [ExtractFileName(FileName),
              DM3.ImageDepth]), mtInformation);
        end
        else
          Bmp := FRaster.ToBitmap(DM3.LowLimit, DM3.HighLimit);
        Stream := TMemoryStream.Create;
        try
          Bmp.SaveToStreamAsPng(Stream);
          LoadImage(Stream);
        finally
          Stream.Free;
          Bmp.Free;
        end;
        FImageName := FileName;

        // Calibration from the file
        AxX := DM3.Axis[0];
        AxY := DM3.Axis[1];
        if (AxX.PixelSize > 0) and (AxY.PixelSize > 0) and (AxX.Units <> '') then
          FMapScale.SetAxes(TCurvePoint.Create(AxX.Origin, AxY.Origin),
                            TCurvePoint.Create(AxX.PixelSize, AxY.PixelSize), AxX.Units);
      end;

      FSourceFile := FileName;
      Result := True;
    except
      on E: Exception do
      begin
        FreeAndNil(FRaster);
        if Assigned(OnPrintMessage) then
          OnPrintMessage(Self, E.Message, mtError);
      end;
    end;
  finally
    DM3.Free;
  end;
end;


function TMapImage.LoadDM3(const FileName: TFileName): Boolean;
begin
  Reset;
  Result := ReadDM3(FileName, True);
  IsChanged := True;
end;


function TMapImage.LoadImageFile(const FileName: TFileName): Boolean;
begin
  if SameText(ExtractFileExt(FileName), '.dm3') then
    Exit(LoadDM3(FileName));

  Reset;
  ImageName := FileName;
  Result := ImageIsLoaded;
end;


procedure TMapImage.ImageSizeChanged;
begin
  inherited ImageSizeChanged;
  FMapScale.ImageHeight := PlotImg.Height;
end;


procedure TMapImage.ScaleContent(Factor: Double);
var
  i: Integer;
begin
  for i := 0 to FFeatures.Count - 1 do
    FFeatures[i].ScalePoints(Factor);
  FMapScale.ScaleImage(Factor);
  FColorBar.ScaleImage(Factor);
  FParticles.Clear;
  FParticles.ReleaseImage;
  SetLength(FSelParticles, 0);
  FHoverParticle := 0;
  FreeAndNil(FPending);
  FUndo.Clear;
  FRedo.Clear;
  // Raw data no longer matches the resampled image
  FreeAndNil(FRaster);

  // Box and grid mask
  inherited ScaleContent(Factor);
end;


procedure TMapImage.SetTool(Value: TMapTool);
begin
  // Any drawing tool leaves the box editing
  if (Value <> mtNone) and FEditingBox then
  begin
    FEditingBox := False;
    SyncMarkersFromModel;
  end;

  if (Value <> FTool) then
  begin
    FreeAndNil(FPending);
    FHasRubber := False;
    FCutting := False;
    if (FTool = mtParticle) then
      SetLength(FSelParticles, 0);
    FTool := Value;
    if (FTool in [mtNone, mtSelect]) then
      Cursor := crDefault
    else
      Cursor := crCross;
    if (FTool <> mtSelect) then
      SetSelected(-1);
    RepaintAll;
  end;
end;


procedure TMapImage.SetSelected(Value: Integer);
begin
  if (Value < -1) or (Value >= FFeatures.Count) then
    Value := -1;
  if (Value <> FSelected) then
  begin
    FSelected := Value;
    SyncMarkersFromModel;
    RepaintAll;
    if Assigned(FOnSelectionChanged) then
      FOnSelectionChanged(Self);
  end;
end;


function TMapImage.GetSelectedFeature: TMapFeature;
begin
  if (FSelected >= 0) and (FSelected < FFeatures.Count) then
    Result := FFeatures[FSelected]
  else
    Result := nil;
end;


function TMapImage.ToolKind(ATool: TMapTool): TFeatureKind;
begin
  case ATool of
    mtPoint: Result := fkPoint;
    mtPolyline, mtReference: Result := fkPolyline;
    mtPolygon: Result := fkPolygon;
    mtAngle: Result := fkAngle;
    mtProfile: Result := fkProfile;
    else Result := fkDistance;
  end;
end;


procedure TMapImage.PushUndo;
begin
  FUndo.Add(TakeSnapshot);
  if (FUndo.Count > MaxUndo) then
    FUndo.Delete(0);
  FRedo.Clear;
end;


procedure TMapImage.DropUndo;
begin
  // The last step changed nothing
  if (FUndo.Count > 0) then
    FUndo.Delete(FUndo.Count - 1);
end;


function TMapImage.TakeSnapshot: TMapSnapshot;
begin
  Result := TMapSnapshot.Create;
  Result.Features.Assign(FFeatures);
  Result.Particles := FParticles.Snapshot;
end;


procedure TMapImage.ApplySnapshot(Snap: TMapSnapshot);
begin
  FFeatures.Assign(Snap.Features);
  FParticles.Restore(Snap.Particles);
  SetLength(FSelParticles, 0);
end;


function TMapImage.GetCanUndo: Boolean;
begin
  Result := FUndo.Count > 0;
end;


function TMapImage.GetCanRedo: Boolean;
begin
  Result := FRedo.Count > 0;
end;


procedure TMapImage.Undo;
begin
  if (FUndo.Count = 0) then Exit;
  FRedo.Add(TakeSnapshot);
  ApplySnapshot(FUndo.Last);
  FUndo.Delete(FUndo.Count - 1);
  FSelected := -1;
  SyncMarkersFromModel;
  IsChanged := True;
  RepaintAll;
end;


procedure TMapImage.Redo;
begin
  if (FRedo.Count = 0) then Exit;
  FUndo.Add(TakeSnapshot);
  ApplySnapshot(FRedo.Last);
  FRedo.Delete(FRedo.Count - 1);
  FSelected := -1;
  SyncMarkersFromModel;
  IsChanged := True;
  RepaintAll;
end;


procedure TMapImage.CompletePending;
var
  i: Integer;
  Pts: TScalePoints;
  F: TMapFeature;
begin
  if not Assigned(FPending) then Exit;
  FHasRubber := False;

  if not FPending.IsComplete then
  begin
    FreeAndNil(FPending);
    RepaintAll;
    Exit;
  end;

  case FTool of
    mtScaleBar: begin
      if Assigned(FOnScaleBarPicked) then
        FOnScaleBarPicked(Self, FPending[0], FPending[1]);
      FreeAndNil(FPending);
    end;
    mtColorBar: begin
      if Assigned(FOnColorBarPicked) then
        FOnColorBarPicked(Self, FPending[0], FPending[1]);
      FreeAndNil(FPending);
    end;
    mtReference: begin
      for i := 1 to 3 do
        Pts[i] := FPending[i - 1];
      if Assigned(FOnReferencePicked) then
        FOnReferencePicked(Self, Pts);
      FreeAndNil(FPending);
    end;
    else begin
      PushUndo;
      F := FPending;
      FPending := nil;
      F.Name := FFeatures.NextName(F.Kind);
      FFeatures.Add(F);
      IsChanged := True;
      if Assigned(FOnFeatureAdded) then
        FOnFeatureAdded(Self, F);
    end;
  end;

  RepaintAll;
end;


procedure TMapImage.FinishFeature;
begin
  if not Assigned(FPending) then Exit;
  // A double click may repeat the last vertex
  while (FPending.Count > 1) and
    (FPending[FPending.Count - 1].DistanceTo(FPending[FPending.Count - 2]) < 0.5) do
    FPending.DeletePoint(FPending.Count - 1);
  CompletePending;
end;


procedure TMapImage.CancelFeature;
begin
  FreeAndNil(FPending);
  FHasRubber := False;
  RepaintAll;
end;


procedure TMapImage.DeleteSelectedFeature;
begin
  if (FSelected < 0) then Exit;
  PushUndo;
  FFeatures.Delete(FSelected);
  FSelected := -1;
  SyncMarkersFromModel;
  IsChanged := True;
  RepaintAll;
  if Assigned(FOnSelectionChanged) then
    FOnSelectionChanged(Self);
end;


procedure TMapImage.ClearFeatures;
begin
  if (FFeatures.Count = 0) then Exit;
  PushUndo;
  FFeatures.Clear;
  FSelected := -1;
  SyncMarkersFromModel;
  IsChanged := True;
  RepaintAll;
end;


procedure TMapImage.SetEditingBox(Value: Boolean);
begin
  // The box is edited with no drawing tool
  if Value then
  begin
    FreeAndNil(FPending);
    FHasRubber := False;
    FTool := mtNone;
    Cursor := crDefault;
    FSelected := -1;
  end;

  inherited SetEditingBox(Value);
end;


procedure TMapImage.SyncMarkersFromModel;
var
  i: Integer;
  F: TMapFeature;
  Marker: TMarker;
begin
  FKeyMarker := nil;
  ClearMarkers;
  if IsEditingBox then
  begin
    AddBoxMarkers;
    Exit;
  end;

  F := GetSelectedFeature;
  if not Assigned(F) then Exit;
  // One draggable marker per vertex of the selected feature
  for i := 0 to F.Count - 1 do
  begin
    Marker := TMarker.Create(CreateMarker(TPoint.Create(11, 11), 'q', F.Color, 2),
                             Zoom*F[i], False);
    Marker.DigitMarkerIndex := i;
    AddMarker(Marker, False);
  end;
  // No vertex is active until the user clicks one
  ActiveMarker := nil;
end;


function TMapImage.MarkerRemoving(Marker: TMarker; RealDelete: Boolean): Boolean;
var
  F: TMapFeature;
  Idx: Integer;
begin
  Result := inherited MarkerRemoving(Marker, RealDelete);
  if not RealDelete or IsEditingBox then Exit;
  F := GetSelectedFeature;
  Idx := Marker.DigitMarkerIndex;
  if Assigned(F) and (Idx >= 0) and (Idx < F.Count) then
  begin
    Result := True;
    // Keep the minimum number of vertices of the feature
    if (F.Count <= F.MinPoints) then Exit;
    PushUndo;
    F.DeletePoint(Idx);
    Markers.Remove(Marker);
    SyncMarkersFromModel;
    IsChanged := True;
    RepaintAll;
  end;
end;


procedure TMapImage.AfterMarkerMove(Marker: TMarker; NewPos: TCurvePoint);
var
  F: TMapFeature;
  Idx: Integer;
begin
  // Box vertices and edges
  if IsEditingBox then
  begin
    inherited AfterMarkerMove(Marker, NewPos);
    Exit;
  end;

  F := GetSelectedFeature;
  Idx := Marker.DigitMarkerIndex;
  if Assigned(F) and (Idx >= 0) and (Idx < F.Count) then
  begin
    if not FDragUndoDone then
    begin
      PushUndo;
      FDragUndoDone := True;
    end;
    F[Idx] := NewPos/Zoom;
    RepaintAll;
  end;
end;


procedure TMapImage.MarkerDropDone;
begin
  inherited MarkerDropDone;
  FDragUndoDone := False;
end;


procedure TMapImage.ShiftActiveMarker(Delta: TPoint);
begin
  // A run of key presses on one vertex is a single undo step
  FDragUndoDone := Assigned(FKeyMarker) and (FKeyMarker = ActiveMarker);
  inherited ShiftActiveMarker(Delta);
  FKeyMarker := ActiveMarker;
end;


function TMapImage.HandleMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean;
var
  i: Integer;
  P: TCurvePoint;
begin
  Result := False;
  FKeyMarker := nil;
  P := ImagePoint(X, Y);

  case FTool of
    // The base class selects the region
    mtNone, mtRegion: Exit;
    mtParticle: begin
      // Click or drag, decided when the button is released
      FCutting := True;
      FCutStart := P;
      FRubber := P;
      Result := True;
    end;
    mtSelect: begin
      // Vertex markers are dragged by the base class
      for i := 0 to Markers.Count - 1 do
        if Markers[i].HitTest(TPoint.Create(X, Y)) then
          Exit;
      SetSelected(FFeatures.FeatureAt(P, HitTolerance/Zoom));
      Result := True;
    end;
    else begin
      Result := True;
      // Second press of a double click: DblClick finishes the feature
      if (ssDouble in Shift) then Exit;

      if not Assigned(FPending) then
        FPending := TMapFeature.Create(ToolKind(FTool), '', FFeatureColor);
      FPending.AddPoint(P);

      if ((FPending.MaxPoints > 0) and (FPending.Count >= FPending.MaxPoints)) or
         ((FTool = mtReference) and (FPending.Count >= 3)) then
        CompletePending
      else
        RepaintAll;
    end;
  end;
end;


function TMapImage.RubberRect: TRect;
var
  A, B: TCurvePoint;
begin
  // Screen area of the rubber band or cut line
  if FCutting then
    A := Zoom*FCutStart
  else if Assigned(FPending) and (FPending.Count > 0) then
    A := Zoom*FPending[FPending.Count - 1]
  else
    A := Zoom*FRubber;
  B := Zoom*FRubber;
  Result := TRect.Create(Floor(Min(A.X, B.X)) - 4, Floor(Min(A.Y, B.Y)) - 4,
                         Ceil(Max(A.X, B.X)) + 5, Ceil(Max(A.Y, B.Y)) + 5);
end;


function TMapImage.HandleMouseMove(Shift: TShiftState; X, Y: Integer): Boolean;
var
  R: TRect;
  Id: Integer;
begin
  Result := False;
  // Particle under the cursor, for the highlight and the hint
  if Dragging or (Shift*[ssLeft, ssRight, ssMiddle] <> []) then
    Id := 0
  else
    Id := ParticleUnder(X, Y);
  if (Id <> FHoverParticle) then
  begin
    SetHoverParticle(Id);
    // The hint restarts with the data of the new particle
    Application.ActivateHint(Mouse.CursorPos);
  end;

  if FCutting or Assigned(FPending) then
  begin
    // Only the area of the old and new line is repainted
    if FCutting or FHasRubber then
      R := RubberRect
    else
      R := TRect.Create(0, 0, 0, 0);
    FRubber := ImagePoint(X, Y);
    if not FCutting then
      FHasRubber := True;
    if R.IsEmpty then
      R := RubberRect
    else
      R.Union(RubberRect);
    RepaintRegion(R);
    Result := True;
  end;
end;


function TMapImage.HandleMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean;
var
  A, B: TPoint;
  Id: Integer;
begin
  Result := False;
  if not FCutting or (Button <> mbLeft) then Exit;
  FCutting := False;
  Result := True;
  PrepareParticles;
  A := Point(Round(FCutStart.X), Round(FCutStart.Y));
  B := Point(Round(ImagePoint(X, Y).X), Round(ImagePoint(X, Y).Y));

  if (Sqr(B.X - A.X) + Sqr(B.Y - A.Y) > 9) then
  begin
    // Drag: cut the particle crossed by the line
    Id := FParticles.ParticleOnLine(A, B);
    if (Id > 0) then
    begin
      PushUndo;
      if FParticles.Cut(Id, A, B) then
      begin
        SetLength(FSelParticles, 0);
        IsChanged := True;
      end
      else
      begin
        DropUndo;
        ParticleMessage('The line does not cut the particle in two.');
      end;
    end;
  end
  else
  begin
    // Click: select a particle, or grow a new one from the background
    Id := FParticles.ParticleAt(A.X, A.Y);
    if (Id > 0) then
      SelectParticle(Id, (ssShift in Shift) or (ssCtrl in Shift))
    else
    begin
      PushUndo;
      Id := FParticles.AddAt(A.X, A.Y);
      if (Id > 0) then
      begin
        SetLength(FSelParticles, 1);
        FSelParticles[0] := Id;
        IsChanged := True;
      end
      else
      begin
        DropUndo;
        ParticleMessage('No particle found at this point.');
      end;
    end;
  end;
  RepaintAll;
end;


procedure TMapImage.DblClick;
begin
  inherited DblClick;
  if Assigned(FPending) then
    FinishFeature;
end;


procedure TMapImage.DrawContent(const PaintRect: TRect);
var
  i, k: Integer;
  Pts: array of TPointF;
  Last: TCurvePoint;
  c, Fill: TBGRAPixel;
begin
  // Colour bar sampling line
  if FColorBar.Defined or FColorBar.NeedsRebuild then
  begin
    c := BGRA(255, 0, 255);
    WhiteBoard.PenStyle := psDash;
    WhiteBoard.DrawLineAntialias(Zoom*FColorBar.StartPoint.X, Zoom*FColorBar.StartPoint.Y,
      Zoom*FColorBar.EndPoint.X, Zoom*FColorBar.EndPoint.Y, c, 1);
    WhiteBoard.PenStyle := psSolid;
  end;

  // Particle outlines, always shown while editing them
  if FShowParticles or (FTool = mtParticle) then
    for i := 0 to FParticles.Count - 1 do
      with FParticles.Particles[i] do
        if (Length(Contour) > 1) then
        begin
          // The smoothed outline when there is one
          if (Length(Outline) > 2) then
          begin
            SetLength(Pts, Length(Outline));
            for k := 0 to High(Outline) do
              Pts[k] := PointF(Zoom*Outline[k].X, Zoom*Outline[k].Y);
          end
          else
          begin
            SetLength(Pts, Length(Contour));
            for k := 0 to High(Contour) do
              Pts[k] := PointF(Zoom*Contour[k].X, Zoom*Contour[k].Y);
          end;
          // Slight colouring of the particle under the cursor
          if (Id = FHoverParticle) then
            Fill := BGRA(0, 255, 255, 64)
          else
            Fill := BGRAPixelTransparent;
          if IsParticleSelected(Id) then
            WhiteBoard.DrawPolygonAntialias(Pts, BGRA(255, 220, 0), 2, Fill)
          else
            WhiteBoard.DrawPolygonAntialias(Pts, BGRA(0, 255, 255), 1, Fill);
        end;

  // Cut line
  if FCutting then
  begin
    WhiteBoard.PenStyle := psDash;
    WhiteBoard.DrawLineAntialias(Zoom*FCutStart.X, Zoom*FCutStart.Y, Zoom*FRubber.X, Zoom*FRubber.Y,
      BGRA(255, 220, 0), 1);
    WhiteBoard.PenStyle := psSolid;
  end;

  for i := 0 to FFeatures.Count - 1 do
    FFeatures[i].Draw(WhiteBoard, Zoom, FMapScale, i = FSelected);

  if Assigned(FPending) then
  begin
    FPending.Draw(WhiteBoard, Zoom, FMapScale, True);
    if FHasRubber and (FPending.Count > 0) then
    begin
      Last := Zoom*FPending[FPending.Count - 1];
      c := ColorToBGRA(FPending.Color);
      WhiteBoard.PenStyle := psDash;
      WhiteBoard.DrawLineAntialias(Last.X, Last.Y, Zoom*FRubber.X, Zoom*FRubber.Y, c, 1);
      WhiteBoard.PenStyle := psSolid;
    end;
  end;

  // Box
  inherited DrawContent(PaintRect);
end;


function TMapImage.Profile(Feature: TMapFeature): TProfileData;
var
  i, k, n, Count: Integer;
  P, Prev: TCurvePoint;
  M: TCurvePoint;
  S: Double;
  c: TBGRAPixel;
  Data: TProfileData;

  procedure AddSample(const Q: TCurvePoint);
  begin
    if (Count > 0) then
      S := S + FMapScale.Distance(Prev, Q);
    M := FMapScale.ImgToMap(Q);
    c := PlotImg.GetPixel(Single(Q.X), Single(Q.Y));
    if (Count >= Length(Data)) then
      SetLength(Data, 2*Count + 16);
    Data[Count].S := S;
    Data[Count].X := M.X;
    Data[Count].Y := M.Y;
    Data[Count].Value := ImageValue(Q);
    Data[Count].Z := ColorValue(Q);
    Data[Count].R := c.red;
    Data[Count].G := c.green;
    Data[Count].B := c.blue;
    Inc(Count);
    Prev := Q;
  end;

begin
  SetLength(Result, 0);
  SetLength(Data, 0);
  if (not Assigned(Feature)) or (Feature.Count < 2) or (not ImageIsLoaded) then Exit;

  Count := 0;
  S := 0;
  Prev := Feature[0];
  AddSample(Feature[0]);
  // About one sample per image pixel along each segment
  for i := 1 to Feature.Count - 1 do
  begin
    n := Max(1, Ceil(Feature[i - 1].DistanceTo(Feature[i])));
    for k := 1 to n do
    begin
      P := Feature[i - 1] + (k/n)*(Feature[i] - Feature[i - 1]);
      AddSample(P);
    end;
  end;
  SetLength(Data, Count);
  Result := Data;
end;


procedure TMapImage.SaveProfileCSV(Feature: TMapFeature; const FileName: String);
var
  i: Integer;
  Data: TProfileData;
  Lines: TStringList;
  ValueName: String;
begin
  Data := Profile(Feature);
  if HasRaster then
    ValueName := 'value'
  else
    ValueName := 'luminance';
  if HasRaster and (FRaster.Units <> '') then
    ValueName := ValueName + '_' + FRaster.Units;

  Lines := TStringList.Create;
  try
    Lines.Add(Format('s_%s,x_%s,y_%s,%s,R,G,B,z',
      [FMapScale.Units, FMapScale.Units, FMapScale.Units, ValueName]));
    for i := 0 to High(Data) do
      Lines.Add(Format('%s,%s,%s,%s,%d,%d,%d,%s',
        [XMLFloat(Data[i].S), XMLFloat(Data[i].X), XMLFloat(Data[i].Y),
         XMLFloat(Data[i].Value), Data[i].R, Data[i].G, Data[i].B, CSVFloat(Data[i].Z)]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
end;


procedure TMapImage.SetColorBar(const P1, P2: TCurvePoint; V1, V2: Double;
  ALogScale: Boolean; const AUnits: String);
begin
  FColorBar.Define(PlotImg, P1, P2, V1, V2, ALogScale, AUnits);
  IsChanged := True;
  RepaintAll;
end;


procedure TMapImage.ClearColorBar;
begin
  FColorBar.Clear;
  IsChanged := True;
  RepaintAll;
end;


function TMapImage.ColorValue(const P: TCurvePoint): Double;
var
  px, py: Integer;
begin
  Result := NaN;
  if not ImageIsLoaded then Exit;
  if FColorBar.NeedsRebuild then
    FColorBar.Rebuild(PlotImg);
  px := Round(P.X);
  py := Round(P.Y);
  if FColorBar.Defined and (px >= 0) and (py >= 0) and
     (px < PlotImg.Width) and (py < PlotImg.Height) then
    Result := FColorBar.ValueOfColor(PlotImg.GetPixel(px, py));
end;


function TMapImage.ZAt(X, Y: Integer): Double;
begin
  Result := ColorValue(ImagePoint(X, Y));
end;


function TMapImage.SaveZGridCSV(Region: TRect; Step: Integer; const FileName: String): Boolean;
var
  x, y, Rows, Row: Integer;
  M: TCurvePoint;
  Lines: TStringList;
begin
  Result := False;
  if not ImageIsLoaded then Exit;
  if FColorBar.NeedsRebuild then
    FColorBar.Rebuild(PlotImg);
  if not FColorBar.Defined then Exit;

  if Region.IsEmpty then
    Region := TRect.Create(0, 0, PlotImg.Width, PlotImg.Height);
  Region.Intersect(TRect.Create(0, 0, PlotImg.Width, PlotImg.Height));
  Step := Max(Step, 1);

  RunningAction := True;
  CancelAction := False;
  Lines := TStringList.Create;
  try
    Lines.Add(Format('x_%s,y_%s,z_%s', [FMapScale.Units, FMapScale.Units, FColorBar.Units]));
    Rows := Max(1, Region.Height div Step);
    Row := 0;
    y := Region.Top;
    while (y < Region.Bottom) do
    begin
      x := Region.Left;
      while (x < Region.Right) do
      begin
        M := FMapScale.ImgToMap(TCurvePoint.Create(x, y));
        Lines.Add(Format('%s,%s,%s', [XMLFloat(M.X), XMLFloat(M.Y),
          CSVFloat(FColorBar.ValueOfColor(PlotImg.GetPixel(x, y)))]));
        Inc(x, Step);
      end;
      Inc(y, Step);
      Inc(Row);
      if Assigned(OnShowProgress) then
        OnShowProgress(Self, Min(100, Round(100*Row/Rows)), 'Extracting values...');
      if CheckCancelStatus then Exit;
    end;
    Lines.SaveToFile(FileName);
    Result := True;
  finally
    Lines.Free;
    RunningAction := False;
    if Assigned(OnHideProgress) then
      OnHideProgress(Self);
  end;
end;


function TMapImage.CanStartRegion(Shift: TShiftState): Boolean;
begin
  Result := (FTool = mtRegion);
end;


function TMapImage.ParticleCancel: Boolean;
begin
  Result := CheckCancelStatus;
end;


procedure TMapImage.ParticleProgress(Percent: Integer);
begin
  if Assigned(OnShowProgress) then
    OnShowProgress(Self, Percent, 'Analysing particles...');
end;


procedure TMapImage.SetShowParticles(Value: Boolean);
begin
  if (Value <> FShowParticles) then
  begin
    FShowParticles := Value;
    RepaintAll;
  end;
end;


function TMapImage.ParticleUnder(X, Y: Integer): Integer;
var
  P: TCurvePoint;
begin
  // Only while the outlines are shown and nothing is being drawn
  Result := 0;
  if not (FShowParticles or (FTool = mtParticle)) or FCutting or Assigned(FPending) or
    not ImageIsLoaded then Exit;
  P := ImagePoint(X, Y);
  Result := FParticles.ParticleAt(Round(P.X), Round(P.Y));
end;


function TMapImage.ParticleInfo(Id: Integer): String;
var
  i: Integer;
begin
  // One line for the status bar
  Result := '';
  i := FParticles.IndexOf(Id);
  if (i < 0) then Exit;
  with FParticles.Particles[i] do
  begin
    Result := Format('Particle %d: A = %.4g %s, r = %.4g %s', [Id, Area, FMapScale.AreaUnits,
      EqDiameter/2, FMapScale.Units]);
    if (FeretMin > 0) then
      Result := Result + Format(', AR = %.3g', [Aspect]);
  end;
end;


procedure TMapImage.DeleteAllParticles;
var
  Ids: TIntegerDynArray;
  i: Integer;
begin
  if (FParticles.Count = 0) then Exit;
  PrepareParticles;
  SetLength(Ids, FParticles.Count);
  for i := 0 to High(Ids) do
    Ids[i] := FParticles.Particles[i].Id;
  PushUndo;
  FParticles.Delete(Ids);
  SetLength(FSelParticles, 0);
  FHoverParticle := 0;
  IsChanged := True;
  RepaintAll;
end;


function TMapImage.SmoothParticles: Boolean;
var
  Ids: TIntegerDynArray;
  i: Integer;
begin
  Result := False;
  if (FParticles.Count = 0) then Exit;
  PrepareParticles;
  // The selection, or every particle when nothing is selected
  if (Length(FSelParticles) > 0) then
    Ids := Copy(FSelParticles)
  else
  begin
    SetLength(Ids, FParticles.Count);
    for i := 0 to High(Ids) do
      Ids[i] := FParticles.Particles[i].Id;
  end;
  PushUndo;
  Result := FParticles.SmoothOutlines(Ids, FParticles.Params.OutlineSmoothing) > 0;
  if Result then
  begin
    IsChanged := True;
    RepaintAll;
  end
  else
  begin
    DropUndo;
    ParticleMessage('No outline could be smoothed.');
  end;
end;


function TMapImage.ParticleHint(Id: Integer): String;
var
  i: Integer;
begin
  Result := '';
  i := FParticles.IndexOf(Id);
  if (i < 0) then Exit;
  with FParticles.Particles[i] do
  begin
    Result := Format('Particle %d', [Id]) + LineEnding +
      Format('Area: %.4g %s', [Area, FMapScale.AreaUnits]) + LineEnding +
      Format('Equivalent radius: %.4g %s', [EqDiameter/2, FMapScale.Units]) + LineEnding;
    if (FeretMin > 0) then
      Result := Result + Format('Aspect ratio: %.3g', [Aspect])
    else
      Result := Result + 'Aspect ratio: -';
  end;
end;


procedure TMapImage.RepaintParticle(Id: Integer);
var
  i, m: Integer;
  R: TRect;
begin
  i := FParticles.IndexOf(Id);
  if (i < 0) then Exit;
  R := FParticles.Particles[i].Bounds;
  m := Ceil(Zoom) + 2;
  RepaintRegion(TRect.Create(Floor(Zoom*R.Left) - m, Floor(Zoom*R.Top) - m,
    Ceil(Zoom*R.Right) + m, Ceil(Zoom*R.Bottom) + m));
end;


procedure TMapImage.SetHoverParticle(Id: Integer);
begin
  if (Id = FHoverParticle) then Exit;
  RepaintParticle(FHoverParticle);
  FHoverParticle := Id;
  RepaintParticle(FHoverParticle);
end;


procedure TMapImage.MouseLeave;
begin
  SetHoverParticle(0);
  inherited MouseLeave;
end;


procedure TMapImage.DoOnShowHint(HintInfo: PHintInfo);
var
  Id: Integer;
begin
  inherited DoOnShowHint(HintInfo);
  Id := ParticleUnder(HintInfo^.CursorPos.X, HintInfo^.CursorPos.Y);
  if (Id > 0) then
    HintInfo^.HintStr := ParticleHint(Id);
end;


procedure TMapImage.PrepareParticles;
var
  x, y, W, H: Integer;
  Grey: array of Single;
  Raw: Boolean;
begin
  if FParticles.Ready or not ImageIsLoaded then Exit;
  // Raw DM3 values when available, luminance otherwise
  Raw := HasRaster;
  W := PlotImg.Width;
  H := PlotImg.Height;
  SetLength(Grey, W*H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      if Raw then
        Grey[y*W + x] := FRaster[x, y]
      else
        Grey[y*W + x] := Luminance(PlotImg.GetPixel(x, y));
  FParticles.SetImage(Grey, W, H, FMapScale);
end;


function TMapImage.AnalyzeParticles(Region: TRect): Boolean;
var
  Whole: Boolean;
begin
  Result := False;
  if not ImageIsLoaded then Exit;
  // The whole image replaces every particle, a region only those inside it
  Whole := Region.IsEmpty;
  if Whole then
    Region := TRect.Create(0, 0, PlotImg.Width, PlotImg.Height);

  RunningAction := True;
  CancelAction := False;
  try
    PrepareParticles;
    PushUndo;
    Result := FParticles.Run(Region, Whole);
    if not Result then
      DropUndo
    else if (FParticles.Warning <> '') then
      ParticleMessage(FParticles.Warning);
  finally
    RunningAction := False;
    if Assigned(OnHideProgress) then
      OnHideProgress(Self);
  end;
  SetLength(FSelParticles, 0);
  IsChanged := True;
  RepaintAll;
end;


function TMapImage.IsParticleSelected(Id: Integer): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to High(FSelParticles) do
    if (FSelParticles[i] = Id) then
      Exit(True);
end;


procedure TMapImage.SelectParticle(Id: Integer; Add: Boolean);
var
  i, j: Integer;
begin
  if not Add then
  begin
    SetLength(FSelParticles, 1);
    FSelParticles[0] := Id;
  end
  else if IsParticleSelected(Id) then
  begin
    // Shift-click toggles
    j := 0;
    for i := 0 to High(FSelParticles) do
      if (FSelParticles[i] <> Id) then
      begin
        FSelParticles[j] := FSelParticles[i];
        Inc(j);
      end;
    SetLength(FSelParticles, j);
  end
  else
  begin
    SetLength(FSelParticles, Length(FSelParticles) + 1);
    FSelParticles[High(FSelParticles)] := Id;
  end;
  if Assigned(FOnSelectionChanged) then
    FOnSelectionChanged(Self);
  RepaintAll;
end;


procedure TMapImage.ClearParticleSelection;
begin
  SetLength(FSelParticles, 0);
  RepaintAll;
end;


procedure TMapImage.ParticleMessage(const Msg: String);
begin
  if Assigned(OnPrintMessage) then
    OnPrintMessage(Self, Msg, mtWarning);
end;


procedure TMapImage.DeleteSelectedParticles;
begin
  if (Length(FSelParticles) = 0) then Exit;
  PrepareParticles;
  PushUndo;
  FParticles.Delete(FSelParticles);
  SetLength(FSelParticles, 0);
  IsChanged := True;
  RepaintAll;
end;


function TMapImage.SplitSelectedParticle: Boolean;
begin
  Result := False;
  if (Length(FSelParticles) <> 1) then Exit;
  PrepareParticles;
  PushUndo;
  Result := FParticles.Split(FSelParticles[0]);
  if Result then
  begin
    SetLength(FSelParticles, 0);
    IsChanged := True;
    RepaintAll;
  end
  else
  begin
    DropUndo;
    ParticleMessage('The particle cannot be split automatically; drag a line across it to cut it.');
  end;
end;


function TMapImage.MergeSelectedParticles: Boolean;
var
  Id: Integer;
begin
  Result := False;
  if (Length(FSelParticles) < 2) then Exit;
  PrepareParticles;
  PushUndo;
  Id := FParticles.Merge(FSelParticles);
  Result := (Id > 0);
  if Result then
  begin
    SetLength(FSelParticles, 1);
    FSelParticles[0] := Id;
    IsChanged := True;
    RepaintAll;
  end
  else
  begin
    DropUndo;
    ParticleMessage('Only touching particles can be merged.');
  end;
end;


function TMapImage.SaveToXML(FileName: TFileName): Boolean;
var
  XMLDoc: TXMLDocument;
  RootNode, DocNode, MapNode: TDOMElement;
begin
  Result := False;
  XMLDoc := TXMLDocument.Create;
  try
    RootNode := XMLDoc.CreateElement('digitization');
    RootNode.SetAttribute('version', '2.0');
    XMLDoc.AppendChild(RootNode);

    DocNode := XMLDoc.CreateElement('document');
    DocNode.SetAttribute('ImageIsLoaded', UTF8Decode(BoolToStr(ImageIsLoaded, True)));
    DocNode.SetAttribute('Type', 'map');
    if ImageIsLoaded then
      DocNode.AppendChild(ImageToXML(XMLDoc));
    RootNode.AppendChild(DocNode);

    MapNode := XMLDoc.CreateElement('map');
    MapNode.SetAttribute('SourceFile', UTF8Decode(FSourceFile));
    MapNode.AppendChild(FMapScale.ExportToXML(XMLDoc));
    MapNode.AppendChild(FFeatures.ExportToXML(XMLDoc));
    MapNode.AppendChild(FColorBar.ExportToXML(XMLDoc));
    MapNode.AppendChild(FParticles.ExportToXML(XMLDoc));
    MapNode.AppendChild(Box.ExportToXML(XMLDoc));
    if GridMask.IsValid then
      MapNode.AppendChild(GridMask.ExportToXML(XMLDoc));
    RootNode.AppendChild(MapNode);

    WriteXMLFile(XMLDoc, FileName);
    FIsChanged := False;
    Result := True;
  finally
    XMLDoc.Free;
  end;
end;


function TMapImage.LoadFromXML(FileName: TFileName; PictureDlg: TOpenPictureDialog = nil): Boolean;
var
  XMLDoc: TXMLDocument;
  Child, DocChild, MapChild: TDOMNode;
  ImgPath, ImgName, Src: String;
  TmpOnChange: TNotifyEvent;
begin
  Result := False;
  TmpOnChange := OnChange;
  OnChange := nil;
  XMLDoc := nil;
  try
    Reset;
    ReadXMLFile(XMLDoc, FileName);
    ImgPath := '';
    ImgName := '';
    Src := '';

    Child := XMLDoc.DocumentElement.FirstChild;
    while Assigned(Child) do
    begin
      if (Child.CompareName('document') = 0) then
      begin
        DocChild := Child.FirstChild;
        while Assigned(DocChild) do
        begin
          if (DocChild.CompareName('image') = 0) then
            ImageFromXML(DocChild, ImgPath, ImgName);
          DocChild := DocChild.NextSibling;
        end;
      end;

      if (Child.CompareName('map') = 0) then
      begin
        Src := GetXMLAttr(Child, 'SourceFile');
        MapChild := Child.FirstChild;
        while Assigned(MapChild) do
        begin
          if (MapChild.CompareName('scale') = 0) then
            FMapScale.ImportFromXML(MapChild);
          if (MapChild.CompareName('features') = 0) then
            FFeatures.ImportFromXML(MapChild);
          if (MapChild.CompareName('colorbar') = 0) then
            FColorBar.ImportFromXML(MapChild);
          if (MapChild.CompareName('particles') = 0) then
            FParticles.ImportFromXML(MapChild);
          if (MapChild.CompareName('box') = 0) then
            Box.ImportFromXML(MapChild);
          if (MapChild.CompareName('grid') = 0) then
            GridMask.ImportFromXML(MapChild);
          MapChild := MapChild.NextSibling;
        end;
      end;

      Child := Child.NextSibling;
    end;

    // No embedded image: look for the original file
    if not ImageIsLoaded then
    begin
      if FileExists(ImgPath + ImgName) then
        ImageName := ImgPath + ImgName
      else if FileExists(ExtractFilePath(FileName) + ImgName) then
        ImageName := ExtractFilePath(FileName) + ImgName
      else if Assigned(PictureDlg) then
      begin
        PictureDlg.InitialDir := ExtractFilePath(FileName);
        if PictureDlg.Execute then
          ImageName := PictureDlg.FileName;
      end;
    end
    else
      FImageName := ImgPath + ImgName;

    // Raw data comes back from the DM3 file when it is still there
    if (Src <> '') and FileExists(Src) then
      ReadDM3(Src, False)
    else
      FSourceFile := Src;

    FMapScale.ImageHeight := PlotImg.Height;
    // Saved outlines become pixels again, with fresh measurements
    if (FParticles.Count > 0) then
      PrepareParticles;
    SyncMarkersFromModel;
    RepaintAll;
    Result := True;
  finally
    XMLDoc.Free;
    OnChange := TmpOnChange;
    FIsChanged := False;
  end;
end;

end.
