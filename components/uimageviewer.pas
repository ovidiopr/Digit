unit uImageViewer;

{$mode objfpc}{$H+}

interface

uses {$ifdef windows}Windows,{$endif} Forms, Classes, Controls, Graphics,
  SysUtils, Types, Math, DOM, XMLRead, Base64, BGRABitmap, BGRABitmapTypes, BGRAreadTiff,
  uUtils, uCoordinates, uMarker, uPolygons, uGrid;

const
  ZoomLevels: array [1..17] of Double = (1/10, 1/8, 1/6, 1/5, 1/4, 1/3, 1/2,
                                         2/3, 1, 3/2, 2, 3, 4, 5, 6, 8, 10);

type
  TSelectRegionEvent = procedure(Sender: TObject; RegionRect: TRect) of object;
  TMarkerDraggedEvent = procedure(Sender: TObject; Marker: TMarker; Zoom: Boolean) of object;
  TZoomChangeEvent = procedure(Sender: TObject; Zoom: Double) of object;
  TDragAction = (daNone, daVertex, daEdge, daAngle, daRotate);

  // Zoomable image with markers, region selection and change tracking
  TImageViewer = class(TCustomControl)
  protected
    FOldCursor: TCursor;

    InMouseMove: Boolean;
    MouseMovePos: TPoint;

    FRunningAction: Boolean;
    FCancelAction: Boolean;
    FLastProcessMessages: QWord;

    FZoom: Double;
    FOptions: TPlotOptions;

    FImageName: TFileName;
    FPlotImg: TBGRABitmap;
    FZoomImg: TBGRABitmap;
    FWhiteBoard: TBGRABitmap;

    FMarkers: TMarkerList;
    FMarkerUnderCursor: TMarker;
    FActiveMarker: TMarker;
    FClickedMarker: TMarker;
    FClickedPoint: TPoint;
    FClickedCoord: TCurvePoint;
    FDragging: Boolean;
    FSelectingRegion: Boolean;
    FSelectionRect: TRect;

    FImageIsLoaded: Boolean;
    FIsChanged: Boolean;

    // Box (perspective quad) and grid mask
    FBox: TPlotQuad;
    FBoxMarkers: array [1..4] of TMarker;
    FEdgeMarkers: array [1..4] of TMarker;
    FDragAction: TDragAction;
    FEditingBox: Boolean;
    FGridMask: TGridMask;

    FOnChange: TNotifyEvent;
    FOnPrintMessage: TPrintMessageEvent;
    FOnShowProgress: TShowProgressEvent;
    FOnHideProgress: THideProgressEvent;
    FOnRegionSelected: TSelectRegionEvent;
    FOnMarkerDragged: TMarkerDraggedEvent;
    FOnZoomChanged: TZoomChangeEvent;

    class function GetControlClassDefaultSize: TSize; override;

    procedure SetCancelAction(Value: Boolean); virtual;
    function CheckCancelStatus: Boolean;

    procedure Paint; override;
    procedure Resize; override;

    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;

    function GetIsChanged: Boolean;
    procedure SetIsChanged(Value: Boolean);
    procedure SetZoom(Value: Double);
    procedure SetImageName(Value: TFileName);
    procedure SetMarkerUnderCursor(Marker: TMarker);
    procedure SetActiveMarker(Marker: TMarker);
    procedure SetDragging(Value: Boolean);
    procedure SetSelectingRegion(Value: Boolean);

    procedure ResetZoomImage;
    procedure ClearMarkers;
    procedure RepaintRegion(UpdateArea: TRect);
    procedure RepaintAll;

    procedure LoadImage(FileName: TFileName); overload;
    procedure LoadImage(Stream: TStream); overload;

    // Shared <image> node of the project file
    function ImageToXML(Doc: TXMLDocument): TDOMNode;
    function ImageFromXML(Node: TDOMNode; out APath, AName: String): Boolean;

    // Hooks for descendants
    function GetSourcePixel(X, Y: Integer): TBGRAPixel; virtual;
    procedure OverlayZoomImage; virtual;
    procedure ImageSizeChanged; virtual;
    procedure ScaleContent(Factor: Double); virtual;
    procedure SyncMarkersToModel; virtual;
    procedure SyncMarkersFromModel; virtual;
    procedure DrawContent(const PaintRect: TRect); virtual;
    procedure DrawForeground(const PaintRect: TRect); virtual;
    function MarkerRemoving(Marker: TMarker; RealDelete: Boolean): Boolean; virtual;
    procedure RepaintForMarkerMove(Marker: TMarker); virtual;

    function HandleMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean; virtual;
    function HandleMouseMove(Shift: TShiftState; X, Y: Integer): Boolean; virtual;
    function HandleMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean; virtual;
    procedure MarkerClicked(Marker: TMarker; Shift: TShiftState); virtual;
    procedure BeforeMarkerMove(Marker: TMarker); virtual;
    procedure AfterMarkerMove(Marker: TMarker; NewPos: TCurvePoint); virtual;
    procedure MarkerDropped(Marker: TMarker); virtual;
    procedure MarkerDropDone; virtual;
    procedure MouseHover(X, Y: Integer); virtual;
    function CanStartRegion(Shift: TShiftState): Boolean; virtual;
    function CanSelectRegion: Boolean; virtual;

    // Box and grid hooks
    function GetBox: TPlotQuad; virtual;
    function IsEditingBox: Boolean; virtual;
    procedure SetEditingBox(Value: Boolean); virtual;
    function GridBoxes: TBoxArray; virtual;
    function GridIsPolar(out Center: TCurvePoint): Boolean; virtual;
    procedure RebuildGridCurves(const Boxes: TBoxArray); virtual;
    procedure ImageReplaced; virtual;

    function BoxIsSet: Boolean;
    procedure ResetOwnBox;
    procedure AddBoxMarkers;
    procedure DrawBox(const PaintRect: TRect);
    procedure GridChange(Sender: TObject);

    function GetBoxVertex(Index: Integer): TCurvePoint;
    function GetBoxMarkers(Index: Integer): TMarker;
    function GetEdgeMarkers(Index: Integer): TMarker;
    procedure SetBoxVertex(Index: Integer; const Value: TCurvePoint);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure AfterConstruction; override;

    procedure Reset; virtual;

    // Value of the Type attribute of <document>; 'plot' when missing
    class function DocumentTypeOf(const FileName: String): String;

    function GetPixel(X, Y: Integer): Longint; overload;
    function GetPixel(X, Y: Double): Longint; overload;
    function GetPixel(P: TCurvePoint): Longint; overload;

    procedure PasteImage(Stream: TStream);

    procedure ZoomOriginal;
    procedure ZoomIn;
    procedure ZoomOut;
    procedure ZoomFitBest;
    procedure ResizeToZoom;

    procedure AddMarker(Marker: TMarker; NewMarker: Boolean = True); overload;
    procedure RepaintMarker(Marker: TMarker);
    procedure DeleteMarker(Marker: TMarker; RealDelete: Boolean = True); overload;
    procedure DeleteMarker(Index: Integer; RealDelete: Boolean = True); overload;
    procedure DeleteMarkerUnderCursor;
    procedure DeleteActiveMarker;
    procedure ShiftActiveMarker(Delta: TPoint); virtual;
    procedure RedrawMarkers;

    procedure ClearMarker(Marker: TMarker);
    procedure DrawMarker(Marker: TMarker);
    procedure MoveMarker(Marker: TMarker; Point: TCurvePoint); overload;
    procedure MoveMarker(Marker: TMarker; X, Y: Double); overload;

    function GetZoomImage(w, h: Integer; Region: TRect): TBitmap;

    procedure ResetBox;
    procedure UndistortImage;
    procedure SwitchGrid;
    procedure MergeGridMask;
    procedure RemoveGrid(LineColor1, LineColor2, BckgndColor: TColor;
                         Tolerance: Integer = 10; Threshold: Double = 0.5;
                         FixCurve: Boolean = False; MaskSize: Integer = 5);

    property Zoom: Double read FZoom write SetZoom;
    property Options: TPlotOptions read FOptions write FOptions;
    property ImageName: TFileName read FImageName write SetImageName;
    property WhiteBoard: TBGRABitmap read FWhiteBoard;
    property PlotImg: TBGRABitmap read FPlotImg;
    property Image: TBGRABitmap read FPlotImg;
    property ZoomImg: TBGRABitmap read FZoomImg;
    property Markers: TMarkerList read FMarkers;
    property MarkerUnderCursor: TMarker read FMarkerUnderCursor write SetMarkerUnderCursor;
    property ActiveMarker: TMarker read FActiveMarker write SetActiveMarker;
    property Dragging: Boolean read FDragging write SetDragging;
    property SelectingRegion: Boolean read FSelectingRegion write SetSelectingRegion;
    property SelectionRect: TRect read FSelectionRect;
    property RunningAction: Boolean read FRunningAction write FRunningAction;
    property CancelAction: Boolean read FCancelAction write SetCancelAction;
    property ImageIsLoaded: Boolean read FImageIsLoaded write FImageIsLoaded;
    property IsChanged: Boolean read GetIsChanged write SetIsChanged;

    property Box: TPlotQuad read GetBox;
    property BoxVertex[Index: Integer]: TCurvePoint read GetBoxVertex write SetBoxVertex;
    property BoxMarkers[Index: Integer]: TMarker read GetBoxMarkers;
    property EdgeMarkers[Index: Integer]: TMarker read GetEdgeMarkers;
    property EditingBox: Boolean read IsEditingBox write SetEditingBox;
    property GridMask: TGridMask read FGridMask;
  published
    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Enabled;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property Visible;
    property OnClick;
    property OnDblClick;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnResize;

    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    property OnPrintMessage: TPrintMessageEvent read FOnPrintMessage write FOnPrintMessage;
    property OnShowProgress: TShowProgressEvent read FOnShowProgress write FOnShowProgress;
    property OnHideProgress: THideProgressEvent read FOnHideProgress write FOnHideProgress;
    property OnRegionSelected: TSelectRegionEvent read FOnRegionSelected write FOnRegionSelected;
    property OnMarkerDragged: TMarkerDraggedEvent read FOnMarkerDragged write FOnMarkerDragged;
    property OnZoomChanged: TZoomChangeEvent read FOnZoomChanged write FOnZoomChanged;
  end;

implementation

//============================|TImageViewer|==================================//
constructor TImageViewer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FPlotImg := TBGRABitmap.Create;
  FZoomImg := TBGRABitmap.Create;
  FWhiteBoard := TBGRABitmap.Create;

  FMarkers := TMarkerList.Create;

  FBox := TPlotQuad.Create;
  FGridMask := TGridMask.Create(0, 0);
  FGridMask.OnChange := @GridChange;

  // Visible size in the form designer only
  if (csDesigning in ComponentState) then
    with GetControlClassDefaultSize do
      SetInitialBounds(0, 0, CX, CY);
end;


destructor TImageViewer.Destroy;
begin
  FWhiteBoard.Free;
  FZoomImg.Free;
  FPlotImg.Free;

  FMarkers.Free;

  FGridMask.Free;
  FBox.Free;

  inherited Destroy;
end;


procedure TImageViewer.AfterConstruction;
begin
  inherited AfterConstruction;
  // Descendants have created their objects by now
  Reset;
end;


class function TImageViewer.GetControlClassDefaultSize: TSize;
begin
  Result.CX := 200;
  Result.CY := 150;
end;


procedure TImageViewer.Reset;
var
  i: Integer;
begin
  FZoom := 1;

  // Drop references before the markers are freed
  FClickedMarker := nil;
  FActiveMarker := nil;
  FMarkerUnderCursor := nil;
  FMarkers.Clear;

  for i := 1 to 4 do
  begin
    FBoxMarkers[i] := nil;
    FEdgeMarkers[i] := nil;
  end;
  FDragAction := daNone;
  FBox.Reset;
  FGridMask.IsValid := False;
  FGridMask.IsActive := False;

  FOldCursor := Cursor;

  FImageIsLoaded := False;

  InMouseMove := False;

  FRunningAction := False;
  FCancelAction := False;

  FIsChanged := False;
end;


function TImageViewer.GetPixel(X, Y: Integer): Longint;
begin
  Result := ColorToRGB(GetSourcePixel(Round(X/Zoom), Round(Y/Zoom)));
end;


function TImageViewer.GetSourcePixel(X, Y: Integer): TBGRAPixel;
begin
  // The grid mask hides the grid lines
  if GridMask.IsValid and GridMask.IsActive then
  begin
    Result := GridMask.Mask.GetPixel(X, Y);

    if (Result = BGRAPixelTransparent) then
      Result := PlotImg.GetPixel(X, Y);
  end
  else
    Result := PlotImg.GetPixel(X, Y);
end;


procedure TImageViewer.ResetZoomImage;
begin
  ZoomImg.SetSize(PlotImg.Width, PlotImg.Height);
  ZoomImg.PutImage(0, 0, PlotImg, dmSet);
  OverlayZoomImage;
  if (Zoom <> 1) then
  begin
    ZoomImg.ResampleFilter := rfSpline;
    BGRAReplace(FZoomImg, ZoomImg.Resample(Width, Height, rmFineResample));
  end;
end;


procedure TImageViewer.SetZoom(Value: Double);
begin
  if (Value > 0) and (Value <> FZoom) then
  begin
    SyncMarkersToModel;

    FZoom := Value;

    Width := Round(FZoom*PlotImg.Width);
    Height := Round(FZoom*PlotImg.Height);

    ResetZoomImage;

    WhiteBoard.SetSize(Width, Height);
    WhiteBoard.PutImage(0, 0, ZoomImg, dmSet);

    SyncMarkersFromModel;

    // Notify the parent that the state has changed
    if Assigned(OnZoomChanged) then
      OnZoomChanged(Self, Value);

    Invalidate;
  end;
end;


procedure TImageViewer.ResizeToZoom;
begin
  if (Zoom <> 1) then
  begin
    ScaleContent(Zoom);

    PlotImg.ResampleFilter := rfSpline;
    BGRAReplace(FPlotImg, PlotImg.Resample(Width, Height, rmFineResample));

    Zoom := 1.0;

    RepaintAll;

    IsChanged := True;
  end;
end;


procedure TImageViewer.LoadImage(Stream: TStream);
begin
  FImageIsLoaded := False;

  try
    Stream.Position := 0;
    PlotImg.LoadFromStream(Stream);
    PlotImg.ReplaceTransparent(Options.BgndColor);

    ZoomFitBest;

    Width := Round(Zoom*PlotImg.Width);
    Height := Round(Zoom*PlotImg.Height);

    ImageSizeChanged;

    FImageIsLoaded := True;

    ResetZoomImage;

    WhiteBoard.SetSize(Width, Height);
    WhiteBoard.PutImage(0, 0, ZoomImg, dmSet);

    FMarkers.Clear;

    Invalidate;
  finally
    IsChanged := True;
    Visible := ImageIsLoaded;
  end;
end;


procedure TImageViewer.RedrawMarkers;
begin
  SyncMarkersToModel;
  SyncMarkersFromModel;
end;


procedure TImageViewer.SetCancelAction(Value: Boolean);
begin
  FCancelAction := Value;
end;


procedure TImageViewer.RepaintForMarkerMove(Marker: TMarker);
begin
  RepaintMarker(Marker);
end;


procedure TImageViewer.DeleteMarker(Marker: TMarker; RealDelete: Boolean = True);
begin
  if Assigned(Marker) then
  begin
    if (FClickedMarker = Marker) then
    begin
      FClickedMarker := nil;
      Dragging := False;
    end;

    if ActiveMarker = Marker then
      ActiveMarker := nil;

    if (MarkerUnderCursor = Marker) then
      MarkerUnderCursor := nil;

    // Descendant bookkeeping; True means the marker is already gone
    if MarkerRemoving(Marker, RealDelete) then
      Exit;

    Markers.Remove(Marker);

    if (not Assigned(ActiveMarker)) and (Markers.Count > 0) then
      ActiveMarker := Markers[0];

    if RealDelete then
      IsChanged := True;
  end;
end;


procedure TImageViewer.Paint;
var
  i: Integer;
  {$ifdef windows}
  ClipRgn: HRGN;
  {$endif}
  Rect, ClipRect, PaintRect: TRect;
begin
  inherited Paint;

  // Placeholder in the form designer
  if (csDesigning in ComponentState) and not ImageIsLoaded then
  begin
    Canvas.Brush.Color := clWhite;
    Canvas.Pen.Style := psDash;
    Canvas.Rectangle(ClientRect);
    Exit;
  end;

  Rect := TRect.Create(TPoint.Create(0, 0), Width, Height);
  ClipRect := Canvas.ClipRect;
  PaintRect := Rect*ClipRect;

  with WhiteBoard.Canvas do
  begin
    {$ifdef windows}
    ClipRgn := CreateRectRgn(PaintRect.Left, PaintRect.Top, PaintRect.Right, PaintRect.Bottom);
    SelectClipRgn(Handle, ClipRgn);
    {$endif}

    CopyMode := cmSrcCopy;
    CopyRect(PaintRect, ZoomImg.Canvas, PaintRect);
  end;

  DrawContent(PaintRect);

  for i := Markers.Count - 1 downto 0 do
    Markers[i].Draw(WhiteBoard, PaintRect);

  if Assigned(ActiveMarker) and not (ActiveMarker.Rect*PaintRect).IsEmpty then
  begin
    with WhiteBoard.Canvas do
      DrawFocusRect(ActiveMarker.Rect);
  end;

  if Assigned(MarkerUnderCursor) and (MarkerUnderCursor <> ActiveMarker) and
    not (MarkerUnderCursor.Rect*PaintRect).IsEmpty then
  begin
    with WhiteBoard.Canvas do
      DrawFocusRect(MarkerUnderCursor.Rect);
  end;

  DrawForeground(PaintRect);

  if SelectingRegion then
    WhiteBoard.Canvas.DrawFocusRect(SelectionRect);

  {$ifdef windows}
  with WhiteBoard.Canvas do
  begin
    SelectClipRgn(Handle, 0);
    DeleteObject(ClipRgn);
  end;
  {$endif}
  Canvas.CopyRect(PaintRect, WhiteBoard.Canvas, PaintRect);

  if not PaintRect.Contains(ClipRect) then
  begin
    Rect := ClientRect;
    Rect.Left := WhiteBoard.Width;
    Rect.Intersect(ClipRect);
    Canvas.CopyRect(Rect, ZoomImg.Canvas, Rect);

    Rect := ClientRect;
    Rect.Top := WhiteBoard.Height;
    Rect.Width := WhiteBoard.Width;
    Rect.Intersect(ClipRect);
    Canvas.CopyRect(Rect, ZoomImg.Canvas, Rect);
  end;
end;


procedure TImageViewer.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  i: Integer;
  Marker, HitMarker: TMarker;
begin
  if Button = mbLeft then
  begin
    // Descendant may take over the click
    if HandleMouseDown(Button, Shift, X, Y) then
    begin
      inherited MouseDown(Button, Shift, X, Y);
      Exit;
    end;

    HitMarker := nil;
    for i := 0 to Markers.Count - 1 do
    begin
      Marker := Markers[i];
      if Marker.HitTest(TPoint.Create(X, Y)) then
      begin
        HitMarker := Marker;
        FClickedPoint := TPoint.Create(X, Y);
        FClickedCoord := Marker.Position;
        Break;
      end;
    end;
    FClickedMarker := HitMarker;
    ActiveMarker := HitMarker;

    if Assigned(FClickedMarker) then
      MarkerClicked(FClickedMarker, Shift);

    // No marker under cursor: start a region selection
    if (HitMarker = nil) and CanStartRegion(Shift) then
    begin
      SelectingRegion := True;
      FSelectionRect := TRect.Create(X, Y, X, Y);
    end;
  end;

  inherited MouseDown(Button, Shift, X, Y);
end;


procedure TImageViewer.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  i: Integer;
  Marker, HitMarker: TMarker;
  TmpRect: TRect;
  NewPos: TCurvePoint;
begin
  MouseMovePos := TPoint.Create(X, Y);

  // Make sure that there are no previous events in the stack
  if InMouseMove then Exit;
  InMouseMove := True;
  try
    // No message pump here, it would repaint at mouse rate
    inherited MouseMove(Shift, MouseMovePos.X, MouseMovePos.Y);

    if HandleMouseMove(Shift, MouseMovePos.X, MouseMovePos.Y) then
      Exit;

    // Guard against FClickedMarker having been freed by a re-entrant event
    if Assigned(FClickedMarker) and (Markers.IndexOf(FClickedMarker) < 0) then
    begin
      FClickedMarker := nil;
      Dragging := False;
    end;

    if Assigned(FClickedMarker) then
    begin
      if not Dragging then
        if (Abs(MouseMovePos.X - FClickedPoint.X) > 5) or
          (Abs(MouseMovePos.Y - FClickedPoint.Y) > 5) then
          Dragging := True;

      if Dragging then
      begin
        // Erase old marker position
        RepaintForMarkerMove(FClickedMarker);
        BeforeMarkerMove(FClickedMarker);

        if ClientRect.Contains(MouseMovePos) then
          NewPos := FClickedCoord + MouseMovePos - FClickedPoint
        else
          NewPos := FClickedCoord;  //The mouse moves out of the image

        FClickedMarker.Move(NewPos);
        AfterMarkerMove(FClickedMarker, NewPos);

        // Draw marker in new position
        RepaintForMarkerMove(FClickedMarker);
        MarkerUnderCursor := FClickedMarker;

        Exit;
      end;
    end
    else
    begin
      if SelectingRegion and CanSelectRegion then
      begin
        TmpRect := FSelectionRect;
        FSelectionRect.Width := MouseMovePos.X - FSelectionRect.Left;
        FSelectionRect.Height := MouseMovePos.Y - FSelectionRect.Top;

        //Refresh the rectangle containing the old and new selection
        TmpRect.Union(FSelectionRect);
        RepaintRegion(TmpRect);

        Exit;
      end;
    end;

    HitMarker := nil;
    for i := 0 to Markers.Count - 1 do
    begin
      Marker := Markers[i];
      if Marker.HitTest(MouseMovePos) then
      begin
        HitMarker := Marker;
        Break;
      end;
    end;
    MarkerUnderCursor := HitMarker;

    MouseHover(MouseMovePos.X, MouseMovePos.Y);
  finally
    InMouseMove := False;
  end;
end;


procedure TImageViewer.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  WasDragging: Boolean;
begin
  // Make sure that there are no previous events in the stack
  InMouseMove := True;
  try
    if HandleMouseUp(Button, Shift, X, Y) then
    begin
      inherited MouseUp(Button, Shift, X, Y);
      Exit;
    end;

    WasDragging := Dragging;

    if Button = mbLeft then
    begin
      if Dragging then
      begin
        Dragging := False;

        MarkerDropped(FClickedMarker);

        // Notify that the marker has been dragged
        if Assigned(OnMarkerDragged) and Assigned(FClickedMarker) then
          OnMarkerDragged(Self, FClickedMarker, True);

        MarkerDropDone;

        IsChanged := True;
      end
      else
      begin
        if SelectingRegion and CanSelectRegion then
        begin
          FSelectionRect.Width := X - FSelectionRect.Left;
          FSelectionRect.Height := Y - FSelectionRect.Top;
          if (Zoom <> 1) then
            with FSelectionRect do
            begin
              Left := Round(Left/Zoom);
              Top := Round(Top/Zoom);
              Right := Round(Right/Zoom);
              Bottom := Round(Bottom/Zoom);
            end;
          // Ensure that the region is correct
          FSelectionRect := CorrectRectangle(FSelectionRect);

          // Notify the parent that the user has selected a region
          if Assigned(OnRegionSelected) then
            OnRegionSelected(Self, FSelectionRect);

          SelectingRegion := False;
          RepaintRegion(FSelectionRect);
        end;

        if Assigned(FClickedMarker) then
        begin
          Markers.Move(Markers.IndexOf(FClickedMarker), 0);
          RepaintMarker(FClickedMarker);
        end;
      end;

      FClickedMarker := nil;
    end;

    if not WasDragging then
      inherited MouseUp(Button, Shift, X, Y);
  finally
    InMouseMove := False;
  end;
end;


function TImageViewer.ImageToXML(Doc: TXMLDocument): TDOMNode;
var
  Stream: TMemoryStream;
  Buffer: String;
  Node: TDOMNode;
begin
  Result := Doc.CreateElement('image');
  with TDOMElement(Result) do
  begin
    SetAttribute('Width', UTF8Decode(IntToStr(PlotImg.Width)));
    SetAttribute('Height', UTF8Decode(IntToStr(PlotImg.Height)));
  end;

  Node := Doc.CreateElement('path');
  Node.AppendChild(Doc.CreateTextNode(UTF8Decode(ExtractFilePath(ImageName))));
  Result.AppendChild(Node);

  Node := Doc.CreateElement('name');
  Node.AppendChild(Doc.CreateTextNode(UTF8Decode(ExtractFileName(ImageName))));
  Result.AppendChild(Node);

  // Embedded PNG as Base64
  Stream := TMemoryStream.Create;
  try
    PlotImg.SaveToStreamAsPng(Stream);
    SetString(Buffer, Stream.Memory, Stream.Size);
    Node := Doc.CreateElement('data');
    Node.AppendChild(Doc.CreateCDATASection(UTF8Decode(EncodeStringBase64(Buffer))));
    Result.AppendChild(Node);
  finally
    Stream.Free;
  end;
end;


function TImageViewer.ImageFromXML(Node: TDOMNode; out APath, AName: String): Boolean;
var
  Child: TDOMNode;
  Buffer: String;
  Stream: TMemoryStream;
begin
  Result := False;
  APath := '';
  AName := '';
  Child := Node.FirstChild;
  while Assigned(Child) do
  begin
    if (Child.CompareName('path') = 0) and Assigned(Child.FirstChild) then
      APath := UTF8Encode(Child.FirstChild.NodeValue);

    if (Child.CompareName('name') = 0) and Assigned(Child.FirstChild) then
      AName := UTF8Encode(Child.FirstChild.NodeValue);

    if (Child.CompareName('data') = 0) and Assigned(Child.FirstChild) then
    begin
      Buffer := DecodeStringBase64(UTF8Encode(Child.FirstChild.NodeValue));
      Stream := TMemoryStream.Create;
      try
        Stream.Write(Pointer(Buffer)^, Length(Buffer));
        Stream.Position := 0;
        LoadImage(Stream);
        Result := ImageIsLoaded;
      finally
        Stream.Free;
      end;
    end;

    Child := Child.NextSibling;
  end;
end;


class function TImageViewer.DocumentTypeOf(const FileName: String): String;
var
  XMLDoc: TXMLDocument;
  Child, Attr: TDOMNode;
begin
  Result := 'plot';
  XMLDoc := nil;
  try
    try
      ReadXMLFile(XMLDoc, FileName);
      Child := XMLDoc.DocumentElement.FirstChild;
      while Assigned(Child) do
      begin
        if (Child.CompareName('document') = 0) then
        begin
          Attr := Child.Attributes.GetNamedItem('Type');
          if Assigned(Attr) and (Attr.NodeValue <> '') then
            Result := LowerCase(UTF8Encode(Attr.NodeValue));
          Break;
        end;
        Child := Child.NextSibling;
      end;
    except
      Result := '';
    end;
  finally
    XMLDoc.Free;
  end;
end;


// Default hooks: plain image viewer
procedure TImageViewer.OverlayZoomImage;
var
  Rect: TRect;
begin
  if GridMask.IsActive then
  begin
    Rect := TRect.Create(TPoint.Create(0, 0), PlotImg.Width, PlotImg.Height);
    ZoomImg.Canvas.CopyRect(Rect, GridMask.Mask.Canvas, Rect);
  end;
end;


procedure TImageViewer.ImageSizeChanged;
begin
  GridMask.SetSize(PlotImg.Width, PlotImg.Height);
  GridMask.IsValid := False;
  GridMask.IsActive := False;

  // A new image gets a box around it
  if not BoxIsSet then
    ResetOwnBox;
end;


procedure TImageViewer.ScaleContent(Factor: Double);
var
  j: Integer;
begin
  // Own box only, descendants scale theirs
  with FBox do
    for j := 0 to NumVertices - 1 do
      Vertex[j] := Factor*Vertex[j];

  GridMask.ResizeMask(Width, Height);
end;


procedure TImageViewer.SyncMarkersToModel;
begin
end;


procedure TImageViewer.SyncMarkersFromModel;
begin
end;


procedure TImageViewer.DrawContent(const PaintRect: TRect);
begin
  if IsEditingBox then
    DrawBox(PaintRect);
end;


procedure TImageViewer.DrawForeground(const PaintRect: TRect);
begin
end;


function TImageViewer.MarkerRemoving(Marker: TMarker; RealDelete: Boolean): Boolean;
var
  i: Integer;
begin
  Result := False;

  for i := 1 to 4 do
  begin
    if (FBoxMarkers[i] = Marker) then
      FBoxMarkers[i] := nil;
    if (FEdgeMarkers[i] = Marker) then
      FEdgeMarkers[i] := nil;
  end;
end;


function TImageViewer.HandleMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean;
begin
  Result := False;
end;


function TImageViewer.HandleMouseMove(Shift: TShiftState; X, Y: Integer): Boolean;
begin
  Result := False;
end;


function TImageViewer.HandleMouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean;
begin
  Result := False;
end;


procedure TImageViewer.MarkerClicked(Marker: TMarker; Shift: TShiftState);

  function IsInArray(M: TMarker; Arr: array of TMarker): Boolean;
  var
    j: Integer;
  begin
    for j := Low(Arr) to High(Arr) do
      if (M = Arr[j]) then
      begin
        Result := True;
        Exit;
      end;
    Result := False;
  end;

begin
  // Define the action to perform when dragging
  if IsEditingBox then
  begin
    if IsInArray(Marker, FBoxMarkers) then
    begin
      if (ssAlt in Shift) or (ssCtrl in Shift) then
        FDragAction := daRotate
      else if (ssShift in Shift) or (not Box.IsConvex) then
        FDragAction := daVertex
      else
        FDragAction := daAngle;
    end
    else if IsInArray(Marker, FEdgeMarkers) then
      FDragAction := daEdge;
  end;
end;


procedure TImageViewer.BeforeMarkerMove(Marker: TMarker);
begin
end;


procedure TImageViewer.AfterMarkerMove(Marker: TMarker; NewPos: TCurvePoint);
var
  i, j: Integer;
  TmpRect: TRect;
  OldPos, P1, P2: TCurvePoint;
begin
  if IsEditingBox then
    with Box do
    begin
      // Rectangle containing all the modified region
      TmpRect := Rect[Zoom];
      for i := 1 to NumVertices do
        TmpRect.Union(BoxMarkers[i].Rect);
      for i := 1 to NumEdges do
        TmpRect.Union(EdgeMarkers[i].Rect);

      for i := 1 to NumVertices do
        if (FClickedMarker = BoxMarkers[i]) then
          Break;

      case FDragAction of
        daVertex, daAngle: begin
          // Move vertex
          OldPos := Vertex[i - 1];
          if (FDragAction = daAngle) and IsConvex then
          begin
            MoveVertex(i - 1, NewPos/Zoom);
            P1 := Zoom*Vertex[NextVertIdx(i - 1)];
            P2 := Zoom*Vertex[PrevVertIdx(i - 1)];

            // Check that no marker moves out of the image
            if ClientRect.Contains(P1) and ClientRect.Contains(P2) then
            begin
              BoxMarkers[NextVertIdx(i - 1) + 1].MoveSilent(P1);
              BoxMarkers[PrevVertIdx(i - 1) + 1].MoveSilent(P2);
            end
            else
            begin
              MoveVertex(i - 1, OldPos);
              NewPos := OldPos;
            end;
          end;

          // Update vertex
          Vertex[i - 1] := NewPos/Zoom;

          // Move edges
          for j := 1 to NumEdges do
            EdgeMarkers[j].MoveSilent(Zoom*Edge[j - 1]);
        end;
        daRotate: begin
          // Rotate
          Rotate(i - 1, NewPos/Zoom);

          // Check that no marker moves out of the image
          if not ClientRect.Contains(Zoom*Vertex[0]) or
             not ClientRect.Contains(Zoom*Vertex[1]) or
             not ClientRect.Contains(Zoom*Vertex[2]) or
             not ClientRect.Contains(Zoom*Vertex[3]) then
          begin
            CancelRotation;
          end;

          for j := 1 to NumVertices do
            if (i <> j) then
              BoxMarkers[j].MoveSilent(Zoom*Vertex[j - 1]);

          for j := 1 to NumEdges do
            EdgeMarkers[j].MoveSilent(Zoom*Edge[j - 1]);

          NewPos := Zoom*Vertex[i - 1];
          FClickedMarker.MoveSilent(NewPos);
        end;
        daEdge: begin
          for i := 1 to NumEdges do
            if (FClickedMarker = EdgeMarkers[i]) then
              Break;

          if IsConvex then
          begin
            OldPos := Edge[i - 1];
            MoveEdge(i - 1, NewPos/Zoom);
            P1 := Zoom*Vertex[NextVertIdx(i - 1)];
            P2 := Zoom*Vertex[i - 1];

            // Check that no marker moves out of the image
            if ClientRect.Contains(P1) and ClientRect.Contains(P2) and
              IsConvex then
            begin
              BoxMarkers[NextVertIdx(i - 1) + 1].MoveSilent(P1);
              BoxMarkers[i].MoveSilent(P2);

              EdgeMarkers[NextVertIdx(i - 1) + 1].MoveSilent(Zoom*Edge[NextVertIdx(i - 1)]);
              EdgeMarkers[PrevVertIdx(i - 1) + 1].MoveSilent(Zoom*Edge[PrevVertIdx(i - 1)]);
            end
            else
              MoveEdge(i - 1, OldPos);
          end;

          NewPos := Zoom*Edge[i - 1];
          FClickedMarker.Move(NewPos);
        end;
      end;

      // Include the new positions in the modified rectangle
      TmpRect.Union(Rect[Zoom]);
      for i := 1 to NumVertices do
        TmpRect.Union(BoxMarkers[i].Rect);
      for i := 1 to NumEdges do
        TmpRect.Union(EdgeMarkers[i].Rect);

      RepaintRegion(TmpRect);
    end;
end;


procedure TImageViewer.MarkerDropped(Marker: TMarker);
var
  i: Integer;
begin
  // Notify that neighboring markers have moved
  if Assigned(OnMarkerDragged) and Assigned(FClickedMarker) then
  begin
    if IsEditingBox then
      with Box do
      begin
        for i := 1 to NumVertices do
          if (FClickedMarker = BoxMarkers[i]) then
            Break;

        case FDragAction of
          daAngle: begin
            OnMarkerDragged(Self, BoxMarkers[NextVertIdx(i - 1) + 1], False);
            OnMarkerDragged(Self, BoxMarkers[PrevVertIdx(i - 1) + 1], False);
          end;
          daRotate: begin
            for i := 1 to NumVertices do
            begin
              BoxMarkers[i].MoveSilent(Zoom*Vertex[i - 1]);

              if (BoxMarkers[i] <> FClickedMarker) then
                OnMarkerDragged(Self, BoxMarkers[i], False);
            end;
          end;
          daEdge: begin
            for i := 1 to NumEdges do
              if (FClickedMarker = EdgeMarkers[i]) then
                Break;

            OnMarkerDragged(Self, BoxMarkers[NextVertIdx(i - 1) + 1], False);
            OnMarkerDragged(Self, BoxMarkers[i], False);
          end;
        end;
      end;
  end;
end;


procedure TImageViewer.MarkerDropDone;
begin
  if Box.Rotated then
    Box.ApplyRotation;

  FDragAction := daNone;
end;


procedure TImageViewer.MouseHover(X, Y: Integer);
begin
end;


function TImageViewer.CanStartRegion(Shift: TShiftState): Boolean;
begin
  Result := False;
end;


function TImageViewer.CanSelectRegion: Boolean;
begin
  Result := True;
end;


function TImageViewer.GetPixel(X, Y: Double): Longint;
begin
  Result := GetPixel(Round(X), Round(Y));
end;


function TImageViewer.GetPixel(P: TCurvePoint): Longint;
begin
  Result := GetPixel(P.X, P.Y);
end;


procedure TImageViewer.ZoomOriginal;
begin
  Zoom := 1;
end;


procedure TImageViewer.ZoomIn;
var
  i: Integer;
  Zoomed: Boolean;
begin
  Zoomed := False;
  for i := Low(ZoomLevels) to High(ZoomLevels) do
    if (ZoomLevels[i] > Zoom) then
    begin
      Zoom := ZoomLevels[i];
      Zoomed := True;
      Break;
    end;

  if (not Zoomed) then
    Zoom := 2*Zoom;
end;


procedure TImageViewer.ZoomOut;
var
  i: Integer;
  Zoomed: Boolean;
begin
  Zoomed := False;
  for i := High(ZoomLevels) downto Low(ZoomLevels) do
    if (ZoomLevels[i] < Zoom) then
    begin
      Zoom := ZoomLevels[i];
      Zoomed := True;
      Break;
    end;

  if (not Zoomed) then
    Zoom := Zoom/2;
end;


procedure TImageViewer.ZoomFitBest;
begin
  // Guard against no parent or an image that has not been loaded yet
  if not Assigned(Parent) then Exit;
  if (PlotImg.Width = 0) or (PlotImg.Height = 0) then Exit;

  if ((PlotImg.Width/PlotImg.Height) > (Parent.ClientWidth/Parent.ClientHeight)) then
    Zoom := Parent.ClientWidth/PlotImg.Width
  else
    Zoom := Parent.ClientHeight/PlotImg.Height;
end;


procedure TImageViewer.PasteImage(Stream: TStream);
var
  TmpBmp: TBGRABitmap;
  NewStream: TMemoryStream;
begin
  TmpBmp := nil;
  NewStream := nil;
  try
    TmpBmp := TBGRABitmap.Create(Stream);
    NewStream := TMemoryStream.Create;

    NewStream.Clear;
    NewStream.Position := 0;
    TmpBmp.SaveToStreamAsPng(NewStream);

    LoadImage(NewStream);

  finally
    TmpBmp.Free;
    NewStream.Free;
  end;
end;


procedure TImageViewer.SetImageName(Value: TFileName);
begin
  FImageName := Value;
  LoadImage(FImageName);
end;


function TImageViewer.GetZoomImage(w, h: Integer; Region: TRect): TBitmap;
var
  TmpZoomImg: TBGRABitmap;
begin
  TmpZoomImg := nil;
  try
    Result := TBitmap.Create;
    Result.SetSize(w, h);
    Result.PixelFormat := pf24bit;

    TmpZoomImg := TBGRABitmap.Create(Region.Width, Region.Height, clWhite);
    TmpZoomImg.CanvasBGRA.CopyRect(TRect.Create(0, 0, Region.Width, Region.Height), WhiteBoard, Region);

    //BGRAReplace(TmpZoomImg, TmpZoomImg.Resample(w, h, rmSimpleStretch));
    TmpZoomImg.ResampleFilter := rfSpline;
    BGRAReplace(TmpZoomImg, TmpZoomImg.Resample(w, h, rmFineResample));
    TmpZoomImg.Draw(Result.Canvas, 0, 0, True);
  finally
    TmpZoomImg.Free;
  end;
end;


procedure TImageViewer.RepaintMarker(Marker: TMarker);
begin
  RepaintRegion(Marker.Rect);
end;


procedure TImageViewer.DeleteMarkerUnderCursor;
begin
  DeleteMarker(MarkerUnderCursor, True);
end;


procedure TImageViewer.DeleteActiveMarker;
begin
  DeleteMarker(ActiveMarker, True);
end;

procedure TImageViewer.ShiftActiveMarker(Delta: TPoint);
var
  Marker: TMarker;
  NewPos: TCurvePoint;
begin
  Marker := ActiveMarker;
  if not Assigned(Marker) then Exit;
  NewPos := Marker.Position + Delta;
  if not ClientRect.Contains(NewPos) then Exit;

  // Same steps as a mouse drag, so every marker kind is handled
  FClickedMarker := Marker;
  try
    MarkerClicked(Marker, [ssShift]);
    RepaintForMarkerMove(Marker);
    BeforeMarkerMove(Marker);
    Marker.Move(NewPos);
    AfterMarkerMove(Marker, NewPos);
    RepaintForMarkerMove(Marker);
    MarkerDropped(Marker);
    if Assigned(OnMarkerDragged) then
      OnMarkerDragged(Self, Marker, True);
    MarkerDropDone;
  finally
    FClickedMarker := nil;
  end;
  IsChanged := True;
end;


procedure TImageViewer.ClearMarkers;
var
  i: Integer;
begin
  for i := Markers.Count - 1 downto 0 do
    DeleteMarker(i, False);
end;


procedure TImageViewer.ClearMarker(Marker: TMarker);
var
  i: Integer;
begin
  if (Markers.IndexOf(Marker) > -1) then
  begin
    with WhiteBoard.CanvasBGRA do
    begin
      CopyRect(Marker.Rect, ZoomImg, Marker.Rect);
    end;

    for i := Markers.Count - 1 downto 0 do
      if (Markers[i] <> Marker) and not (Markers[i].Rect*Marker.Rect).IsEmpty then
        Markers[i].Draw(WhiteBoard, Marker.Rect);
  end;
end;


procedure TImageViewer.DrawMarker(Marker: TMarker);
begin
  if (Markers.IndexOf(Marker) > -1) then
    Marker.Draw(WhiteBoard, Marker.Rect);
end;


procedure TImageViewer.MoveMarker(Marker: TMarker; Point: TCurvePoint);
begin
  if (Markers.IndexOf(Marker) > -1) then
  begin
    ClearMarker(Marker);
    Marker.MoveSilent(Point);
    DrawMarker(Marker);

    IsChanged := True;
  end;
end;


procedure TImageViewer.MoveMarker(Marker: TMarker; X, Y: Double);
begin
  MoveMarker(Marker, TCurvePoint.Create(X, Y));
end;


procedure TImageViewer.SetMarkerUnderCursor(Marker: TMarker);
var
  OldMarker: TMarker;
begin
  if MarkerUnderCursor <> Marker then
  begin
    OldMarker := MarkerUnderCursor;
    FMarkerUnderCursor := Marker;

    if Assigned(OldMarker) then
      RepaintMarker(OldMarker);

    if Assigned(MarkerUnderCursor) then
      RepaintMarker(MarkerUnderCursor);
  end;
end;


procedure TImageViewer.SetActiveMarker(Marker: TMarker);
var
  OldMarker: TMarker;
begin
  if ActiveMarker <> Marker then
  begin
    OldMarker := ActiveMarker;
    FActiveMarker := Marker;

    if Assigned(OldMarker) then
      RepaintMarker(OldMarker);

    if Assigned(ActiveMarker) then
      RepaintMarker(ActiveMarker);
  end;
end;


procedure TImageViewer.SetDragging(Value: Boolean);
begin
  FDragging := Value;
  if FDragging then
  begin
    FOldCursor := Cursor;
    Cursor := crDrag;
  end
  else
    Cursor := FOldCursor;
end;


procedure TImageViewer.SetSelectingRegion(Value: Boolean);
begin
  FSelectingRegion := Value;
  if FSelectingRegion then
  begin
    FOldCursor := Cursor;
    Cursor := crCross;
  end
  else
    Cursor := FOldCursor;
end;


procedure TImageViewer.RepaintRegion(UpdateArea: TRect);
begin
  Canvas.ClipRect := UpdateArea;
  {$ifdef windows}
  InvalidateRect(Handle, UpdateArea, False);
  {$else}
  Invalidate;
  {$endif}
end;


procedure TImageViewer.RepaintAll;
begin
  RepaintRegion(ClientRect);
end;


function TImageViewer.CheckCancelStatus: Boolean;
begin
  // Only pump the message queue every 100 ms to keep the UI responsive
  if (GetTickCount64 - FLastProcessMessages) > 100 then
  begin
    Application.ProcessMessages;
    FLastProcessMessages := GetTickCount64;
  end;
  Result := FCancelAction;
end;


function TImageViewer.GetIsChanged: Boolean;
begin
  Result := FIsChanged;
end;


procedure TImageViewer.SetIsChanged(Value: Boolean);
begin
  if (Value <> FIsChanged) then
    FIsChanged := Value;

  // Notify the parent that the PlotImage has changed
  if FIsChanged and Assigned(OnChange) then
    OnChange(Self);
end;


procedure TImageViewer.Resize;
begin
  Invalidate;
  inherited Resize;
end;


procedure TImageViewer.DeleteMarker(Index: Integer; RealDelete: Boolean = True);
begin
  if (Index >= 0) and (Index < Markers.Count) then
    DeleteMarker(Markers[Index], RealDelete);
end;


procedure TImageViewer.AddMarker(Marker: TMarker; NewMarker: Boolean = True);
begin
  Markers.Insert(0, Marker);
  ActiveMarker := Marker;
  RepaintMarker(Marker);

  if NewMarker then
    IsChanged := True;
end;


procedure TImageViewer.LoadImage(FileName: TFileName);
var
  TmpBmp: TBGRABitmap;
  Stream: TMemoryStream;
begin
  FImageIsLoaded := False;

  if FileExists(FileName) then
  begin
    TmpBmp := nil;
    Stream := nil;
    try
      Stream := TMemoryStream.Create;

      TmpBmp := TBGRABitmap.Create(FileName);

      Stream.Clear;
      Stream.Position := 0;
      TmpBmp.SaveToStreamAsPng(Stream);

      LoadImage(Stream);
    finally
      TmpBmp.Free;
      Stream.Free;
    end;
  end
  else
  begin
    Visible := False;
    Width := 0;
    Height := 0;
  end;
end;


function TImageViewer.GetBox: TPlotQuad;
begin
  Result := FBox;
end;


function TImageViewer.IsEditingBox: Boolean;
begin
  Result := FEditingBox;
end;


procedure TImageViewer.SetEditingBox(Value: Boolean);
begin
  if (FEditingBox <> Value) then
  begin
    FEditingBox := Value;
    SyncMarkersFromModel;
    RepaintAll;
  end;
end;


function TImageViewer.GridBoxes: TBoxArray;
begin
  Result := nil;
  SetLength(Result, 1);
  Box.PolarCoordinates := False;
  Result[0] := Box;
end;


function TImageViewer.GridIsPolar(out Center: TCurvePoint): Boolean;
begin
  Center := TCurvePoint.Create(0, 0);
  Result := False;
end;


procedure TImageViewer.RebuildGridCurves(const Boxes: TBoxArray);
begin
  // Nothing to rebuild by default
end;


procedure TImageViewer.ImageReplaced;
begin
  ResetBox;
end;


function TImageViewer.BoxIsSet: Boolean;
begin
  Result := (FBox.Vertex[0].X >= 0) and (FBox.Vertex[0].Y >= 0);
end;


procedure TImageViewer.ResetOwnBox;
const
  span = 2;
begin
  FBox.Vertex[0] := TCurvePoint.Create(span, span);
  FBox.Vertex[1] := TCurvePoint.Create(PlotImg.Width - span - 1, span);
  FBox.Vertex[2] := TCurvePoint.Create(PlotImg.Width - span - 1, PlotImg.Height - span - 1);
  FBox.Vertex[3] := TCurvePoint.Create(span, PlotImg.Height - span - 1);
end;


procedure TImageViewer.AddBoxMarkers;
var
  i: Integer;
begin
  with Box do
    for i := 1 to 4 do
    begin
      FBoxMarkers[i] := TMarker.Create(CreateMarker(TPoint.Create(13, 13),
                                       '1', clBlack, 3), Zoom*Vertex[i - 1], True);
      AddMarker(FBoxMarkers[i], False);

      FEdgeMarkers[i] := TMarker.Create(CreateMarker(TPoint.Create(13, 13),
                                        '0', clBlack, 3), Zoom*Edge[i - 1], True);
      AddMarker(FEdgeMarkers[i], False);
    end;
end;


procedure TImageViewer.DrawBox(const PaintRect: TRect);
var
  PolyColor: TBGRAPixel;
begin
  with Box do
    if not (Rect[Zoom]*PaintRect).IsEmpty then
    begin
      if IsConvex then
      begin
        if IsCW then
          PolyColor := clBlue
        else
          PolyColor := clGreen;
      end
      else
        PolyColor := clRed;

      PolyColor.alpha := 80;
      WhiteBoard.DrawPolygonAntialias(DrawPoints[Zoom], BGRABlack, 1, PolyColor);
    end;
end;


procedure TImageViewer.GridChange(Sender: TObject);
begin
  IsChanged := True;
end;


function TImageViewer.GetBoxVertex(Index: Integer): TCurvePoint;
begin
  Result := Box[Index - 1];
end;


function TImageViewer.GetBoxMarkers(Index: Integer): TMarker;
begin
  if (Index in [1..4]) and Assigned(FBoxMarkers[Index]) then
    Result := FBoxMarkers[Index]
  else
    Result := nil;
end;


function TImageViewer.GetEdgeMarkers(Index: Integer): TMarker;
begin
  if (Index in [1..4]) and Assigned(FEdgeMarkers[Index]) then
    Result := FEdgeMarkers[Index]
  else
    Result := nil;
end;


procedure TImageViewer.SetBoxVertex(Index: Integer; const Value: TCurvePoint);
var
  Idx: Integer;
begin
  if (Index in [1..4]) and (Box[Index - 1] <> Value/FZoom) then
  begin
    if Assigned(FBoxMarkers[Index]) then
      FBoxMarkers[Index].Position := Value;

    Box[Index - 1] := Value/FZoom;

    if Assigned(FEdgeMarkers[Index]) then
      FEdgeMarkers[Index].Position := FZoom*Box.Edge[Index - 1];

    Idx := Box.PrevVertIdx(Index - 1) + 1;
    if Assigned(FEdgeMarkers[Idx]) then
      FEdgeMarkers[Idx].Position := FZoom*Box.Edge[Idx - 1];

    IsChanged := True;
  end;
end;


procedure TImageViewer.ResetBox;
const
  span = 2;
begin
  Box[0] := TCurvePoint.Create(span, span);
  Box[1] := TCurvePoint.Create(PlotImg.Width - span - 1, span);
  Box[2] := TCurvePoint.Create(PlotImg.Width - span - 1, PlotImg.Height - span - 1);
  Box[3] := TCurvePoint.Create(span, PlotImg.Height - span - 1);

  if IsEditingBox then
  begin
    SyncMarkersFromModel;
    Invalidate;
  end;

  IsChanged := True;
end;


procedure TImageViewer.UndistortImage;
var
  w, h: Integer;
  Stream: TMemoryStream;
  NewImg: TBGRABitmap;
  Q: ArrayOfTPointF;
  sum, dx1, dx2: TPointF;
  g, hh, denom: Double;
  Weights: array[0..3] of Single;
begin
  NewImg := nil;
  Stream := nil;
  try
    with Box do
    begin
      w := Round(Max(Vertex[0].DistanceTo(Vertex[1]), Vertex[2].DistanceTo(Vertex[3])));
      h := Round(Max(Vertex[0].DistanceTo(Vertex[3]), Vertex[1].DistanceTo(Vertex[2])));

      // Retrieve ordered corners: TL, TR, BR, BL
      Q := OrderedPoints[1];

      // Heckbert's projective decomposition of the quad
      sum := Q[0] - Q[1] + Q[2] - Q[3];
      dx1 := Q[1] - Q[2];
      dx2 := Q[3] - Q[2];
      denom := dx1.x*dx2.y - dx1.y*dx2.x;

      if Abs(denom) < 1e-10 then
      begin
        // Parallelogram: affine distortion only, equal weights suffice
        Weights[0] := 1;  Weights[1] := 1;  Weights[2] := 1;  Weights[3] := 1;
      end
      else
      begin
        g  := (sum.x*dx2.y - sum.y*dx2.x)/denom;
        hh := (dx1.x*sum.y - dx1.y*sum.x)/denom;
        Weights[0] := 1.0;
        Weights[1] := Single(1.0/(g + 1));
        Weights[2] := Single(1.0/(g + hh + 1));
        Weights[3] := Single(1.0/(hh + 1));
      end;

      NewImg := TBGRABitmap.Create(w, h, BGRABlack);
      //NewImg.FillPolyLinearMapping([PointF(0, 0), PointF(w - 1, 0),
      //                             PointF(w - 1, h - 1), PointF(0, h - 1)],
      //                             PlotImg, PolygonPoints[1], True);
      NewImg.FillPolyPerspectiveMapping([PointF(0, 0), PointF(w - 1, 0),
                                        PointF(w - 1, h - 1), PointF(0, h - 1)],
                                        [Weights[0], Weights[1], Weights[2], Weights[3]],
                                        PlotImg, Q, True);
    end;

    Stream := TMemoryStream.Create;
    Stream.Clear;
    Stream.Position := 0;

    NewImg.SaveToStreamAsPng(Stream);

    // Start again from the corrected image
    Reset;
    LoadImage(Stream);
    ImageReplaced;

    IsChanged := True;
  finally
    NewImg.Free;
    Stream.Free;
  end;
end;


procedure TImageViewer.SwitchGrid;
begin
  GridMask.IsActive := not GridMask.IsActive;

  ResetZoomImage;

  WhiteBoard.SetSize(Width, Height);
  WhiteBoard.PutImage(0, 0, ZoomImg, dmSet);
  RepaintAll;

  IsChanged := True;
end;


procedure TImageViewer.MergeGridMask;
var
  Rect: TRect;
begin
  if GridMask.IsActive then
  begin
    // Copy the mask over the original image
    Rect := TRect.Create(TPoint.Create(0, 0), PlotImg.Width, PlotImg.Height);
    PlotImg.Canvas.CopyRect(Rect, GridMask.Mask.Canvas, Rect);

    with GridMask do
    begin
      // Reset the mask
      SetSize(PlotImg.Width, PlotImg.Height);
      IsValid := False;
      IsActive := False;
    end;

    ResetZoomImage;

    WhiteBoard.SetSize(Width, Height);
    WhiteBoard.PutImage(0, 0, ZoomImg, dmSet);
    RepaintAll;
  end;
end;


procedure TImageViewer.RemoveGrid(LineColor1, LineColor2, BckgndColor: TColor;
  Tolerance: Integer = 10;
  Threshold: Double = 0.5;
  FixCurve: Boolean = False;
  MaskSize: Integer = 5);
var
  Boxes: TBoxArray;
  Center: TCurvePoint;
begin
  Boxes := nil;
  try
    GridMask.MajorGridColor := LineColor1;
    GridMask.MinorGridColor := LineColor2;
    GridMask.BckgndColor := BckgndColor;
    GridMask.Tolerance := Tolerance;
    GridMask.Threshold := Threshold;
    GridMask.FixCurve := FixCurve;
    GridMask.MaskSize := MaskSize;

    Boxes := GridBoxes;
    if GridIsPolar(Center) then
      GridMask.RemovePolarGrid(PlotImg, Boxes, Center)
    else
      GridMask.RemoveCartesianGrid(PlotImg, Boxes);

    if GridMask.FixCurve then
      RebuildGridCurves(Boxes);

    ResetZoomImage;

    WhiteBoard.SetSize(Width, Height);
    WhiteBoard.PutImage(0, 0, ZoomImg, dmSet);
    RepaintAll;
  finally
    SetLength(Boxes, 0);

    IsChanged := True;
  end;
end;

end.
