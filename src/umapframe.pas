unit uMapFrame;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, ComCtrls, ActnList, Spin, BCTrackbarUpdown, TAGraph, TASeries,
  ExtPageCtrl, uDocFrame, uImageViewer, uCoordinates, uMapScale, uMapFeatures,
  uParticles, uMapImage, uMarker, uBoxFrame, uGridFrame, uLineTrace;

type
  { TMapFrame }
  // Map document: image, option tabs and analyses
  TMapFrame = class(TDocumentFrame)
    MapLeftPanel: TPanel;
    ZoomImage: TImage;
    pcInput: TExtPageCtrl;
    tsCalibration: TExtPage;
    sbCalibration: TScrollBox;
    lblCalib: TLabel;
    chkYUp: TCheckBox;
    btnClearCalib: TButton;
    tsFeatures: TExtPage;
    sbFeatures: TScrollBox;
    lvFeatures: TListView;
    btnFinish: TButton;
    btnDelete: TButton;
    btnExportVertices: TButton;
    btnExportSummary: TButton;
    btnExportProfile: TButton;
    lblTrace: TLabel;
    lblTraceTolerance: TLabel;
    edtTraceTolerance: TBCTrackbarUpdown;
    lblTraceWidth: TLabel;
    seTraceWidth: TBCTrackbarUpdown;
    lblTraceGap: TLabel;
    seTraceGap: TBCTrackbarUpdown;
    lblTraceSmooth: TLabel;
    seTraceSmooth: TFloatSpinEdit;
    chProfile: TChart;
    srProfile: TLineSeries;
    tsColorBar: TExtPage;
    sbColorBar: TScrollBox;
    lblColorBar: TLabel;
    lblStep: TLabel;
    seStep: TBCTrackbarUpdown;
    btnExportGrid: TButton;
    btnClearColorBar: TButton;
    tsParticles: TExtPage;
    sbParticles: TScrollBox;
    lblThresholdMethod: TLabel;
    cbThreshold: TComboBox;
    lblThreshold: TLabel;
    seThreshold: TFloatSpinEdit;
    lblPolarity: TLabel;
    cbPolarity: TComboBox;
    lblSmooth: TLabel;
    seSmooth: TFloatSpinEdit;
    lblOpen: TLabel;
    seOpen: TBCTrackbarUpdown;
    lblClose: TLabel;
    seClose: TBCTrackbarUpdown;
    lblMinDiameter: TLabel;
    seMinDiameter: TFloatSpinEdit;
    lblMaxDiameter: TLabel;
    seMaxDiameter: TFloatSpinEdit;
    lblMinAspect: TLabel;
    seMinAspect: TFloatSpinEdit;
    lblMaxAspect: TLabel;
    seMaxAspect: TFloatSpinEdit;
    chkFill: TCheckBox;
    chkSplit: TCheckBox;
    lblSplitDepth: TLabel;
    seSplitDepth: TFloatSpinEdit;
    chkEdges: TCheckBox;
    chkShow: TCheckBox;
    btnAnalyze: TButton;
    btnExportParticles: TButton;
    lblEdit: TLabel;
    lblClickMode: TLabel;
    cbClickMode: TComboBox;
    lblParticleTolerance: TLabel;
    edtParticleTolerance: TBCTrackbarUpdown;
    btnDeleteParticles: TButton;
    btnDeleteAllParticles: TButton;
    btnDeleteExcluded: TButton;
    btnSplitParticle: TButton;
    btnMergeParticles: TButton;
    lblOutlineSmooth: TLabel;
    seOutlineSmooth: TFloatSpinEdit;
    btnSmoothParticles: TButton;
    lblResults: TLabel;
    chHist: TChart;
    srHist: TBarSeries;
    chAspect: TChart;
    srAspect: TBarSeries;
    tsAreas: TExtPage;
    sbAreas: TScrollBox;
    lblAreaTolerance: TLabel;
    edtAreaTolerance: TBCTrackbarUpdown;
    chkAreaFill: TCheckBox;
    lblAreaBorder: TLabel;
    seAreaBorder: TBCTrackbarUpdown;
    chkShowAreas: TCheckBox;
    lblAreaEdit: TLabel;
    btnDeleteAreas: TButton;
    btnDeleteAllAreas: TButton;
    btnMergeAreas: TButton;
    lblAreaSmooth: TLabel;
    seAreaSmooth: TFloatSpinEdit;
    btnSmoothAreas: TButton;
    btnExportAreas: TButton;
    lblAreaResults: TLabel;
    tsBox: TExtPage;
    fraBox: TBoxFrame;
    tsGrid: TExtPage;
    fraGrid: TGridFrame;
    LeftSplitter: TSplitter;
    PageControl: TPageControl;
    tsPicture: TTabSheet;
    ScrollBox: TScrollBox;
    MapImage: TMapImage;
    tsLog: TTabSheet;
    msgArea: TListBox;
    SaveDlg: TSaveDialog;
    procedure MapLeftPanelResize(Sender: TObject);
    procedure pcInputTabChanged(Sender: TObject; NewIndex: Integer);
    procedure chkYUpClick(Sender: TObject);
    procedure btnClearCalibClick(Sender: TObject);
    procedure lvFeaturesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure btnFinishClick(Sender: TObject);
    procedure btnDeleteClick(Sender: TObject);
    procedure btnExportVerticesClick(Sender: TObject);
    procedure btnExportSummaryClick(Sender: TObject);
    procedure btnExportProfileClick(Sender: TObject);
    procedure btnExportGridClick(Sender: TObject);
    procedure btnClearColorBarClick(Sender: TObject);
    procedure cbThresholdChange(Sender: TObject);
    procedure btnAnalyzeClick(Sender: TObject);
    procedure btnExportParticlesClick(Sender: TObject);
    procedure chkShowClick(Sender: TObject);
    procedure chkSplitClick(Sender: TObject);
    procedure cbClickModeChange(Sender: TObject);
    procedure btnDeleteParticlesClick(Sender: TObject);
    procedure btnSplitParticleClick(Sender: TObject);
    procedure btnMergeParticlesClick(Sender: TObject);
    procedure btnDeleteAllParticlesClick(Sender: TObject);
    procedure btnDeleteExcludedClick(Sender: TObject);
    procedure seRangeChange(Sender: TObject);
    procedure btnSmoothParticlesClick(Sender: TObject);
    procedure chkShowAreasClick(Sender: TObject);
    procedure btnDeleteAreasClick(Sender: TObject);
    procedure btnDeleteAllAreasClick(Sender: TObject);
    procedure btnMergeAreasClick(Sender: TObject);
    procedure btnSmoothAreasClick(Sender: TObject);
    procedure btnExportAreasClick(Sender: TObject);
    procedure MapImageMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure MapImageMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure MapImageMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure MapImageMouseLeave(Sender: TObject);
    procedure MapImageChange(Sender: TObject);
    procedure MapImageResize(Sender: TObject);
    procedure MapImageMarkerDragged(Sender: TObject; Marker: TMarker; Zoom: Boolean);
    procedure MapImagePrintMessage(Sender: TObject; Msg: String; MsgType: TMsgDlgType);
    procedure MapImageZoomChanged(Sender: TObject; Zoom: Double);
    procedure MapScaleBarPicked(Sender: TObject; const P1, P2: TCurvePoint);
    procedure MapReferencePicked(Sender: TObject; const ImgPts: TScalePoints);
    procedure MapColorBarPicked(Sender: TObject; const P1, P2: TCurvePoint);
    procedure MapFeatureAdded(Sender: TObject; Feature: TMapFeature);
    procedure MapSelectionChanged(Sender: TObject);
    procedure MapRegionSelected(Sender: TObject; RegionRect: TRect);
    procedure GridRemoved(Sender: TObject);
  private
    { Private declarations }
    FUpdating: Boolean;
    FShownVersion: Integer;
    FShownAreaVersion: Integer;

    function AskFile(const ATitle, AName: String): Boolean;
    procedure ParamsToMap;
    procedure ShowResults;
    procedure RunAnalysis(const Region: TRect);
    procedure UpdatePanel;
    procedure ShowProfile;

    procedure MapLoaded;
    function ConfirmReplace: Boolean;
  public
    { Public declarations }
    constructor Create(AOwner: TComponent); override;

    function Kind: TDocumentKind; override;
    function Viewer: TImageViewer; override;
    function ZoomView: TImage; override;
    function LogBox: TListBox; override;
    function BoxFrame: TBoxFrame; override;
    function GridFrame: TGridFrame; override;

    procedure InsertImage(const FileName: TFileName);
    function OpenProject(FileName: TFileName): Boolean;
    procedure SaveProject(FileName: TFileName); override;
    procedure UpdateControls; override;
    procedure Undo; override;
    procedure Redo; override;
    procedure PasteImage(Stream: TStream); override;
    procedure ParamsFromMap;
    procedure ShowAreaResults;
    procedure TraceParamsToMap;
    procedure TraceParamsFromMap;
    procedure MarkersMoveExecute(Sender: TObject);
    procedure MarkersDeleteExecute(Sender: TObject);
  end;

// Small modal form; prompts starting with '?' are check boxes
function AskValues(const ACaption: String; const Prompts: array of String;
  var Values: array of String): Boolean;

implementation

{$R *.lfm}

uses
  uMain;

function AskValues(const ACaption: String; const Prompts: array of String;
  var Values: array of String): Boolean;
var
  Dlg: TForm;
  Grid, Buttons: TPanel;
  Lbl: TLabel;
  Ctrls: array of TControl;
  i: Integer;
  Btn: TButton;
begin
  Result := False;
  Dlg := TForm.CreateNew(nil);
  try
    Dlg.Caption := ACaption;
    Dlg.BorderStyle := bsDialog;
    Dlg.Position := poMainFormCenter;
    Dlg.AutoSize := True;

    Grid := TPanel.Create(Dlg);
    Grid.Parent := Dlg;
    Grid.Align := alTop;
    Grid.BevelOuter := bvNone;
    Grid.AutoSize := True;
    Grid.BorderSpacing.Around := 8;
    Grid.ChildSizing.Layout := cclLeftToRightThenTopToBottom;
    Grid.ChildSizing.ControlsPerLine := 2;
    Grid.ChildSizing.HorizontalSpacing := 8;
    Grid.ChildSizing.VerticalSpacing := 6;

    SetLength(Ctrls, Length(Prompts));
    for i := 0 to High(Prompts) do
    begin
      Lbl := TLabel.Create(Dlg);
      Lbl.Parent := Grid;
      if (Copy(Prompts[i], 1, 1) = '?') then
      begin
        Lbl.Caption := '';
        Ctrls[i] := TCheckBox.Create(Dlg);
        TCheckBox(Ctrls[i]).Caption := Copy(Prompts[i], 2, MaxInt);
        TCheckBox(Ctrls[i]).Checked := SameText(Values[i], 'True');
      end
      else
      begin
        Lbl.Caption := Prompts[i];
        Ctrls[i] := TEdit.Create(Dlg);
        TEdit(Ctrls[i]).Text := Values[i];
        Ctrls[i].Width := 160;
      end;
      Ctrls[i].Parent := Grid;
    end;

    Buttons := TPanel.Create(Dlg);
    Buttons.Parent := Dlg;
    Buttons.Align := alTop;
    Buttons.Top := Grid.Top + Grid.Height + 1;
    Buttons.BevelOuter := bvNone;
    Buttons.AutoSize := True;
    Buttons.BorderSpacing.Around := 8;
    Buttons.ChildSizing.Layout := cclLeftToRightThenTopToBottom;
    Buttons.ChildSizing.ControlsPerLine := 2;
    Buttons.ChildSizing.HorizontalSpacing := 8;

    Btn := TButton.Create(Dlg);
    Btn.Parent := Buttons;
    Btn.Caption := 'OK';
    Btn.ModalResult := mrOK;
    Btn.Default := True;

    Btn := TButton.Create(Dlg);
    Btn.Parent := Buttons;
    Btn.Caption := 'Cancel';
    Btn.ModalResult := mrCancel;
    Btn.Cancel := True;

    if (Dlg.ShowModal = mrOK) then
    begin
      for i := 0 to High(Prompts) do
        if (Ctrls[i] is TCheckBox) then
          Values[i] := BoolToStr(TCheckBox(Ctrls[i]).Checked, True)
        else
          Values[i] := TEdit(Ctrls[i]).Text;
      Result := True;
    end;
  finally
    Dlg.Free;
  end;
end;

//==============================|TMapFrame|===================================//
constructor TMapFrame.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  MapImage.Options := DigitMainForm.PlotOptions;
  // Frame properties are not known to the designer, so they are set here
  fraBox.Viewer := MapImage;
  fraGrid.Viewer := MapImage;
  fraGrid.OnGridRemoved := @GridRemoved;
  ParamsFromMap;
  TraceParamsFromMap;
end;

function TMapFrame.Kind: TDocumentKind;
begin
  Result := dkMap;
end;
function TMapFrame.Viewer: TImageViewer;
begin
  Result := MapImage;
end;

function TMapFrame.ZoomView: TImage;
begin
  Result := ZoomImage;
end;

function TMapFrame.LogBox: TListBox;
begin
  Result := msgArea;
end;

function TMapFrame.BoxFrame: TBoxFrame;
begin
  Result := fraBox;
end;

function TMapFrame.GridFrame: TGridFrame;
begin
  Result := fraGrid;
end;

procedure TMapFrame.MapLoaded;
begin
  MapImage.Visible := MapImage.ImageIsLoaded;
  ParamsFromMap;
  // Saved particles show their statistics again
  ShowResults;
  FShownVersion := MapImage.Particles.Version;
  ShowAreaResults;
  FShownAreaVersion := MapImage.Areas.Version;
  fraBox.UpdateLimits;
  fraBox.UpdateEditors;
  fraGrid.UpdateEditors;
  UpdateControls;
end;

function TMapFrame.ConfirmReplace: Boolean;
begin
  // A new image drops the map contents
  Result := (not MapImage.ImageIsLoaded) or (MessageDlg(
    'You are about to replace the current image.' +
    ' This action cannot be undone. Continue?', mtWarning, [mbYes, mbNo], 0) = mrYes);
end;

procedure TMapFrame.InsertImage(const FileName: TFileName);
begin
  if not ConfirmReplace then Exit;

  MapImage.Options := DigitMainForm.PlotOptions;
  if MapImage.LoadImageFile(FileName) then
  begin
    if not FileExists(DigitFileName) then
      DigitFileName := ChangeFileExt(FileName, '.dig');
    IsSaved := False;
  end;
  MapLoaded;
end;
function TMapFrame.OpenProject(FileName: TFileName): Boolean;
begin
  MapImage.Options := DigitMainForm.PlotOptions;
  Result := MapImage.LoadFromXML(FileName, DigitMainForm.OpenPictureDlg);
  if Result then
  begin
    DigitFileName := FileName;
    IsSaved := True;
  end;
  MapLoaded;
end;
procedure TMapFrame.SaveProject(FileName: TFileName);
begin
  if MapImage.SaveToXML(FileName) then
  begin
    DigitFileName := FileName;
    IsSaved := True;
  end;
end;

procedure TMapFrame.UpdateControls;
var
  i: Integer;
  ImageLoaded, HasMarker: Boolean;
  Cat: String;
begin
  // A map tool leaves box editing, so leave the box tab too
  if (pcInput.ActivePage = tsBox) and (not MapImage.EditingBox) and
     (MapImage.Tool <> mtNone) then
    pcInput.PageIndex := tsFeatures.PageIndex;

  UpdatePanel;

  // Only the active document drives the shell controls
  if not IsActive then Exit;

  ImageLoaded := MapImage.ImageIsLoaded;

  // Plot actions do not apply to maps
  for i := 0 to DigitMainForm.ActionList.ActionCount - 1 do
  begin
    Cat := TAction(DigitMainForm.ActionList.Actions[i]).Category;
    if (Cat = 'Tools') or (Cat = 'Mode') or (Cat = 'Markers') or
       (Cat = 'Grid') or (Cat = 'Chart') then
      TAction(DigitMainForm.ActionList.Actions[i]).Enabled := False;
  end;
  // The active vertex or box marker can be moved with the keyboard
  HasMarker := Assigned(MapImage.ActiveMarker);
  DigitMainForm.MarkersMoveUp.Enabled := HasMarker;
  DigitMainForm.MarkersMoveDown.Enabled := HasMarker;
  DigitMainForm.MarkersMoveLeft.Enabled := HasMarker;
  DigitMainForm.MarkersMoveRight.Enabled := HasMarker;
  DigitMainForm.MarkersDelete.Enabled := HasMarker and (not MapImage.EditingBox);
  fraBox.UpdateShellActions(pcInput.ActivePage = tsBox);
  fraGrid.UpdateShellActions(pcInput.ActivePage = tsGrid);
  DigitMainForm.ToolCancelAction.Enabled := MapImage.RunningAction;

  DigitMainForm.FileSave.Enabled := ImageLoaded and (not IsSaved);
  DigitMainForm.FileSaveAs.Enabled := ImageLoaded;
  DigitMainForm.FileExport.Enabled := False;
  DigitMainForm.FileImportDigit.Enabled := False;

  DigitMainForm.EditUndo.Enabled := MapImage.CanUndo;
  DigitMainForm.EditRedo.Enabled := MapImage.CanRedo;
  DigitMainForm.EditCopyCurve.Enabled := False;
  DigitMainForm.EditShowLine.Enabled := False;
  DigitMainForm.EditShowSymbols.Enabled := False;

  DigitMainForm.tbZoom.Enabled := ImageLoaded;
  DigitMainForm.EditZoomOriginal.Enabled := ImageLoaded and (MapImage.Zoom <> 1);
  DigitMainForm.EditZoomIn.Enabled := ImageLoaded;
  DigitMainForm.EditZoomOut.Enabled := ImageLoaded;
  DigitMainForm.EditZoomFit.Enabled := ImageLoaded;
  DigitMainForm.EditZoomResize.Enabled := ImageLoaded and (MapImage.Zoom <> 1);
end;

procedure TMapFrame.UpdatePanel;
var
  i: Integer;
  Item: TListItem;
  F: TMapFeature;
  S: TMapScale;
  ListChanged: Boolean;
begin
  if not Assigned(MapImage) then Exit;
  FUpdating := True;
  try
    S := MapImage.MapScale;
    case S.Mode of
      mcScaleBar:
        lblCalib.Caption := Format('Scale bar: %.4g %s over %.1f px',
          [S.BarLength, S.Units, S.BarStart.DistanceTo(S.BarEnd)]);
      mcReference:
        lblCalib.Caption := Format('Reference points (%s)', [S.Units]);
      mcAxes:
        lblCalib.Caption := Format('From file: %.4g x %.4g %s/px',
          [S.PixelSize.X, S.PixelSize.Y, S.Units]);
      else
        lblCalib.Caption := 'Not calibrated (pixels)';
    end;
    if S.IsCalibrated then
      lblCalib.Caption := lblCalib.Caption + LineEnding +
        Format('1 px = %.4g %s', [Sqrt(S.PixelArea), S.Units]);
    chkYUp.Checked := S.YUp;
    chkYUp.Enabled := (S.Mode = mcScaleBar);

    // Feature list, rebuilt only when its contents change
    ListChanged := (lvFeatures.Items.Count <> MapImage.Features.Count);
    for i := 0 to MapImage.Features.Count - 1 do
    begin
      if ListChanged then Break;
      F := MapImage.Features[i];
      Item := lvFeatures.Items[i];
      ListChanged := (Item.Caption <> F.Name) or (Item.SubItems.Count = 0) or
        (Item.SubItems[0] <> F.Summary(S));
    end;
    if ListChanged then
    begin
      lvFeatures.Items.BeginUpdate;
      try
        lvFeatures.Items.Clear;
        for i := 0 to MapImage.Features.Count - 1 do
        begin
          F := MapImage.Features[i];
          Item := lvFeatures.Items.Add;
          Item.Caption := F.Name;
          Item.SubItems.Add(F.Summary(S));
        end;
      finally
        lvFeatures.Items.EndUpdate;
      end;
    end;
    if (MapImage.SelectedIndex >= 0) and (MapImage.SelectedIndex < lvFeatures.Items.Count) then
    begin
      if not lvFeatures.Items[MapImage.SelectedIndex].Selected then
        lvFeatures.Items[MapImage.SelectedIndex].Selected := True;
    end
    else if Assigned(lvFeatures.Selected) then
      lvFeatures.Selected := nil;
    btnFinish.Enabled := Assigned(MapImage.PendingFeature);
    btnDelete.Enabled := MapImage.SelectedIndex >= 0;
    btnExportVertices.Enabled := MapImage.Features.Count > 0;
    btnExportSummary.Enabled := MapImage.Features.Count > 0;
    btnExportProfile.Enabled := Assigned(MapImage.SelectedFeature) and (MapImage.SelectedFeature.Count > 1);

    // Colour bar
    with MapImage.ColorBar do
      if Defined or NeedsRebuild then
      begin
        lblColorBar.Caption := Format('%.4g to %.4g %s', [ValueStart, ValueEnd, Units]);
        if LogScale then
          lblColorBar.Caption := lblColorBar.Caption + ' (log)';
      end
      else
        lblColorBar.Caption := 'Not defined: pick both ends with the Colour bar tool';
    btnExportGrid.Enabled := MapImage.ColorBar.Defined or MapImage.ColorBar.NeedsRebuild;
    btnClearColorBar.Enabled := btnExportGrid.Enabled;

    btnAnalyze.Enabled := MapImage.ImageIsLoaded;
    btnExportParticles.Enabled := MapImage.Particles.Count > 0;
    lblMinDiameter.Caption := Format('Minimum diameter (%s)', [MapImage.MapScale.Units]);
    lblMaxDiameter.Caption := Format('Maximum diameter (%s, 0 = no limit)', [MapImage.MapScale.Units]);
    seSplitDepth.Enabled := chkSplit.Checked;
    edtParticleTolerance.Enabled := cbClickMode.ItemIndex = 1;
    btnDeleteParticles.Enabled := Length(MapImage.SelectedParticles) > 0;
    btnSplitParticle.Enabled := Length(MapImage.SelectedParticles) = 1;
    btnMergeParticles.Enabled := Length(MapImage.SelectedParticles) > 1;
    btnDeleteAllParticles.Enabled := MapImage.Particles.Count > 0;
    btnDeleteExcluded.Enabled := Length(MapImage.Particles.ExcludedIds) > 0;
    btnSmoothParticles.Enabled := MapImage.Particles.Count > 0;
    if (Length(MapImage.SelectedParticles) > 0) then
      btnSmoothParticles.Caption := 'Smooth selected outlines'
    else
      btnSmoothParticles.Caption := 'Smooth all outlines';
    // Statistics follow every analysis or edit
    if (MapImage.Particles.Version <> FShownVersion) then
    begin
      FShownVersion := MapImage.Particles.Version;
      ShowResults;
    end;
    seThreshold.Enabled := cbThreshold.ItemIndex = Ord(tmManual);

    // Areas
    btnDeleteAreas.Enabled := Length(MapImage.SelectedAreas) > 0;
    btnMergeAreas.Enabled := Length(MapImage.SelectedAreas) > 1;
    btnDeleteAllAreas.Enabled := MapImage.Areas.Count > 0;
    btnSmoothAreas.Enabled := MapImage.Areas.Count > 0;
    btnExportAreas.Enabled := MapImage.Areas.Count > 0;
    if (Length(MapImage.SelectedAreas) > 0) then
      btnSmoothAreas.Caption := 'Smooth selected outlines'
    else
      btnSmoothAreas.Caption := 'Smooth all outlines';
    if (MapImage.Areas.Version <> FShownAreaVersion) then
    begin
      FShownAreaVersion := MapImage.Areas.Version;
      ShowAreaResults;
    end;

    ShowProfile;
  finally
    FUpdating := False;
  end;
end;

procedure TMapFrame.ShowProfile;
var
  i: Integer;
  F: TMapFeature;
  Data: TProfileData;
begin
  // Intensity along the selected line profile
  F := MapImage.SelectedFeature;
  chProfile.Visible := Assigned(F) and (F.Kind = fkProfile) and (F.Count > 1);
  srProfile.Clear;
  if not chProfile.Visible then Exit;

  Data := MapImage.Profile(F);
  srProfile.BeginUpdate;
  try
    for i := 0 to High(Data) do
      srProfile.AddXY(Data[i].S, Data[i].Value);
  finally
    srProfile.EndUpdate;
  end;
  chProfile.BottomAxis.Title.Caption := Format('Distance (%s)', [MapImage.MapScale.Units]);
  if MapImage.HasRaster then
    chProfile.LeftAxis.Title.Caption := Trim('Value ' + MapImage.Raster.Units)
  else
    chProfile.LeftAxis.Title.Caption := 'Luminance';
end;
procedure TMapFrame.Undo;
begin
  MapImage.Undo;
  UpdateControls;
end;
procedure TMapFrame.Redo;
begin
  MapImage.Redo;
  UpdateControls;
end;

procedure TMapFrame.MarkersMoveExecute(Sender: TObject);
const
  Deltas: array[0..3] of TPoint = ((X:0;Y:-1),(X:0;Y:1),(X:-1;Y:0),(X:1;Y:0));
begin
  // Fine placement of the active vertex or box marker
  MapImage.ShiftActiveMarker(Deltas[TComponent(Sender).Tag]);
  UpdateControls;
end;

procedure TMapFrame.MarkersDeleteExecute(Sender: TObject);
begin
  MapImage.DeleteActiveMarker;
  UpdateControls;
end;
procedure TMapFrame.PasteImage(Stream: TStream);
begin
  // Maps just replace the image
  if not ConfirmReplace then Exit;

  MapImage.Reset;
  MapImage.PasteImage(Stream);
  IsSaved := False;
  MapLoaded;
end;

procedure TMapFrame.MapLeftPanelResize(Sender: TObject);
begin
  ZoomImage.Height := MapLeftPanel.Width;
  fraBox.InvalidateEditors;
  fraGrid.InvalidateEditors;
end;

procedure TMapFrame.pcInputTabChanged(Sender: TObject; NewIndex: Integer);
begin
  // Tabs can change while the frame is still being created
  if not Assigned(MapImage) then Exit;

  MapImage.EditingBox := (pcInput.ActivePage = tsBox);
  if (pcInput.ActivePage = tsBox) then
  begin
    fraBox.UpdateLimits;
    fraBox.UpdateEditors;
  end;
  if (pcInput.ActivePage = tsGrid) then
  begin
    fraGrid.UpdateEditors;
    fraGrid.UpdateShowHide;
  end;
  UpdateControls;
end;

procedure TMapFrame.MapImageMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  // Particle, area and trace edits use the current settings
  if (MapImage.Tool in [mtParticle, mtArea]) then
    ParamsToMap;
  if (MapImage.Tool = mtTrace) then
    TraceParamsToMap;
  // Grid colours are picked by the grid tab
  if (Button = mbLeft) and fraGrid.PickColor(X, Y) then
    UpdateControls;
end;

procedure TMapFrame.MapImageMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Integer);
var
  P: TCurvePoint;
  z: Double;
  S: String;
begin
  UpdateZoomImage(X, Y);

  DigitMainForm.StatusBar.Panels[1].Text := Format('%.1f, %.1f px', [X/MapImage.Zoom, Y/MapImage.Zoom]);
  if MapImage.MapScale.IsCalibrated then
  begin
    P := MapImage.MapCoordAt(X, Y);
    DigitMainForm.StatusBar.Panels[2].Text := Format('%.4g, %.4g %s', [P.X, P.Y, MapImage.MapScale.Units]);
  end
  else
    DigitMainForm.StatusBar.Panels[2].Text := '';

  S := Format('I = %.4g', [MapImage.ValueAt(X, Y)]);
  z := MapImage.ZAt(X, Y);
  if not IsNan(z) then
    S := S + Format('   z = %.4g %s', [z, MapImage.ColorBar.Units]);
  DigitMainForm.StatusBar.Panels[3].Text := S;

  // Particle under the cursor; panel 4 also shows the progress of long actions
  if not MapImage.RunningAction then
    DigitMainForm.StatusBar.Panels[4].Text := MapImage.InfoAt(X, Y);
end;

procedure TMapFrame.MapImageMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  UpdateControls;
end;

procedure TMapFrame.MapImageMouseLeave(Sender: TObject);
begin
  ClearZoomImage;

  DigitMainForm.StatusBar.Panels[1].Text := '';
  DigitMainForm.StatusBar.Panels[2].Text := '';
  DigitMainForm.StatusBar.Panels[3].Text := '';
  if not MapImage.RunningAction then
    DigitMainForm.StatusBar.Panels[4].Text := '';
end;
procedure TMapFrame.MapImageChange(Sender: TObject);
begin
  IsSaved := False;
end;

procedure TMapFrame.MapImageResize(Sender: TObject);
begin
  fraBox.UpdateLimits;
end;

procedure TMapFrame.MapImageMarkerDragged(Sender: TObject; Marker: TMarker;
  Zoom: Boolean);
begin
  if MapImage.EditingBox then
    fraBox.UpdateEditors;
  if Zoom then
    with Marker.Position do
      MapImageMouseMove(Sender, [], Round(X), Round(Y));
end;

procedure TMapFrame.GridRemoved(Sender: TObject);
begin
  UpdateControls;
end;

procedure TMapFrame.MapImagePrintMessage(Sender: TObject; Msg: String;
  MsgType: TMsgDlgType);
begin
  PrintUserMessage(Msg, MsgType);
end;
procedure TMapFrame.MapImageZoomChanged(Sender: TObject; Zoom: Double);
begin
  DigitMainForm.tbZoom.Value := Round(Zoom*100);
  UpdateControls;
end;
procedure TMapFrame.chkYUpClick(Sender: TObject);
begin
  if FUpdating or (not Assigned(MapImage)) then Exit;
  MapImage.MapScale.YUp := chkYUp.Checked;
  UpdateControls;
end;
procedure TMapFrame.btnClearCalibClick(Sender: TObject);
begin
  if not Assigned(MapImage) then Exit;
  MapImage.MapScale.Clear;
  UpdateControls;
end;
procedure TMapFrame.lvFeaturesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
begin
  if FUpdating or (not Assigned(MapImage)) or (not Selected) then Exit;
  MapImage.SelectedIndex := Item.Index;
end;
procedure TMapFrame.btnFinishClick(Sender: TObject);
begin
  if Assigned(MapImage) then
    MapImage.FinishFeature;
  UpdateControls;
end;
procedure TMapFrame.btnDeleteClick(Sender: TObject);
begin
  if Assigned(MapImage) then
    MapImage.DeleteSelectedFeature;
  UpdateControls;
end;
procedure TMapFrame.btnExportVerticesClick(Sender: TObject);
begin
  if Assigned(MapImage) and AskFile('Export feature vertices', 'features.csv') then
    MapImage.Features.SaveVerticesCSV(SaveDlg.FileName, MapImage.MapScale);
end;
procedure TMapFrame.btnExportSummaryClick(Sender: TObject);
begin
  if Assigned(MapImage) and AskFile('Export measurement summary', 'measurements.csv') then
    MapImage.Features.SaveSummaryCSV(SaveDlg.FileName, MapImage.MapScale);
end;
procedure TMapFrame.btnExportProfileClick(Sender: TObject);
begin
  if Assigned(MapImage) and Assigned(MapImage.SelectedFeature) and
     AskFile('Export line profile', MapImage.SelectedFeature.Name + '.csv') then
    MapImage.SaveProfileCSV(MapImage.SelectedFeature, SaveDlg.FileName);
end;
procedure TMapFrame.btnExportGridClick(Sender: TObject);
begin
  if Assigned(MapImage) and AskFile('Export z grid', 'zgrid.csv') then
    MapImage.SaveZGridCSV(TRect.Create(0, 0, 0, 0), seStep.Value, SaveDlg.FileName);
end;
procedure TMapFrame.btnClearColorBarClick(Sender: TObject);
begin
  if Assigned(MapImage) then
    MapImage.ClearColorBar;
  UpdateControls;
end;
procedure TMapFrame.cbThresholdChange(Sender: TObject);
begin
  seThreshold.Enabled := cbThreshold.ItemIndex = Ord(tmManual);
end;
procedure TMapFrame.btnAnalyzeClick(Sender: TObject);
begin
  RunAnalysis(TRect.Create(0, 0, 0, 0));
end;
procedure TMapFrame.btnExportParticlesClick(Sender: TObject);
begin
  if Assigned(MapImage) and AskFile('Export particles', 'particles.csv') then
    MapImage.Particles.SaveCSV(SaveDlg.FileName, MapImage.MapScale);
end;
procedure TMapFrame.chkShowClick(Sender: TObject);
begin
  if FUpdating or (not Assigned(MapImage)) then Exit;
  MapImage.ShowParticles := chkShow.Checked;
end;

procedure TMapFrame.chkSplitClick(Sender: TObject);
begin
  seSplitDepth.Enabled := chkSplit.Checked;
end;

procedure TMapFrame.cbClickModeChange(Sender: TObject);
begin
  edtParticleTolerance.Enabled := cbClickMode.ItemIndex = 1;
end;

procedure TMapFrame.btnDeleteParticlesClick(Sender: TObject);
begin
  MapImage.DeleteSelectedParticles;
  UpdateControls;
end;

procedure TMapFrame.btnSplitParticleClick(Sender: TObject);
begin
  // Uses the current settings
  ParamsToMap;
  MapImage.SplitSelectedParticle;
  UpdateControls;
end;

procedure TMapFrame.btnMergeParticlesClick(Sender: TObject);
begin
  MapImage.MergeSelectedParticles;
  UpdateControls;
end;

procedure TMapFrame.btnDeleteAllParticlesClick(Sender: TObject);
begin
  MapImage.DeleteAllParticles;
  UpdateControls;
end;

procedure TMapFrame.btnDeleteExcludedClick(Sender: TObject);
begin
  MapImage.DeleteExcludedParticles;
  UpdateControls;
end;

procedure TMapFrame.seRangeChange(Sender: TObject);
begin
  // Ranges only decide which particles are counted
  if FUpdating or (not Assigned(MapImage)) then Exit;
  ParamsToMap;
  MapImage.ApplyParticleRanges;
  UpdateControls;
end;

procedure TMapFrame.btnSmoothParticlesClick(Sender: TObject);
begin
  // Uses the current settings
  ParamsToMap;
  MapImage.SmoothParticles;
  UpdateControls;
end;

procedure TMapFrame.chkShowAreasClick(Sender: TObject);
begin
  if FUpdating or (not Assigned(MapImage)) then Exit;
  MapImage.ShowAreas := chkShowAreas.Checked;
end;

procedure TMapFrame.btnDeleteAreasClick(Sender: TObject);
begin
  MapImage.DeleteSelectedParticles(psAreas);
  UpdateControls;
end;

procedure TMapFrame.btnDeleteAllAreasClick(Sender: TObject);
begin
  MapImage.DeleteAllParticles(psAreas);
  UpdateControls;
end;

procedure TMapFrame.btnMergeAreasClick(Sender: TObject);
begin
  MapImage.MergeSelectedParticles(psAreas);
  UpdateControls;
end;

procedure TMapFrame.btnSmoothAreasClick(Sender: TObject);
begin
  // Uses the current settings
  ParamsToMap;
  MapImage.SmoothParticles(psAreas);
  UpdateControls;
end;

procedure TMapFrame.btnExportAreasClick(Sender: TObject);
begin
  if Assigned(MapImage) and AskFile('Export areas', 'areas.csv') then
    MapImage.Areas.SaveCSV(SaveDlg.FileName, MapImage.MapScale);
end;

procedure TMapFrame.TraceParamsToMap;
var
  T: TTraceParams;
begin
  T := MapImage.TraceParams;
  T.Tolerance := edtTraceTolerance.Value;
  T.MaxWidth := seTraceWidth.Value;
  T.MaxGap := seTraceGap.Value;
  T.Smoothing := seTraceSmooth.Value;
  MapImage.TraceParams := T;
end;

procedure TMapFrame.TraceParamsFromMap;
begin
  edtTraceTolerance.Value := MapImage.TraceParams.Tolerance;
  seTraceWidth.Value := MapImage.TraceParams.MaxWidth;
  seTraceGap.Value := MapImage.TraceParams.MaxGap;
  seTraceSmooth.Value := MapImage.TraceParams.Smoothing;
end;

procedure TMapFrame.ShowAreaResults;
var
  i: Integer;
  A, P: Double;
begin
  if (MapImage.Areas.Count = 0) then
  begin
    lblAreaResults.Caption := 'No areas';
    Exit;
  end;
  A := 0;
  P := 0;
  for i := 0 to MapImage.Areas.Count - 1 do
  begin
    A := A + MapImage.Areas.Particles[i].Area;
    P := P + MapImage.Areas.Particles[i].Perimeter;
  end;
  lblAreaResults.Caption := Format('N = %d' + LineEnding + 'Total area = %.4g %s' + LineEnding +
    'Total perimeter = %.4g %s', [MapImage.Areas.Count, A, MapImage.MapScale.AreaUnits,
    P, MapImage.MapScale.Units]);
end;
function TMapFrame.AskFile(const ATitle, AName: String): Boolean;
begin
  SaveDlg.Title := ATitle;
  SaveDlg.FileName := AName;
  Result := SaveDlg.Execute;
end;
procedure TMapFrame.ParamsToMap;
var
  P: TParticleParams;
begin
  P := MapImage.Particles.Params;
  P.ThresholdMethod := TThresholdMethod(EnsureRange(cbThreshold.ItemIndex, 0, Ord(High(TThresholdMethod))));
  P.Threshold := seThreshold.Value;
  P.DarkObjects := cbPolarity.ItemIndex <> 1;
  P.Smoothing := seSmooth.Value;
  P.OpenRadius := seOpen.Value;
  P.CloseRadius := seClose.Value;
  P.FillHoles := chkFill.Checked;
  P.SplitTouching := chkSplit.Checked;
  P.SplitDepth := seSplitDepth.Value;
  P.MinDiameter := seMinDiameter.Value;
  P.MaxDiameter := seMaxDiameter.Value;
  P.MinAspect := seMinAspect.Value;
  P.MaxAspect := seMaxAspect.Value;
  P.ExcludeEdges := chkEdges.Checked;
  P.OutlineSmoothing := seOutlineSmooth.Value;
  P.ColorClick := cbClickMode.ItemIndex = 1;
  P.ColourTolerance := edtParticleTolerance.Value;
  P.BorderGrowth := 0;
  MapImage.Particles.Params := P;

  P := MapImage.Areas.Params;
  P.ColourTolerance := edtAreaTolerance.Value;
  P.FillHoles := chkAreaFill.Checked;
  P.BorderGrowth := seAreaBorder.Value;
  P.OutlineSmoothing := seAreaSmooth.Value;
  MapImage.Areas.Params := P;
end;
procedure TMapFrame.ParamsFromMap;
var
  P: TParticleParams;
  Old: Boolean;
begin
  P := MapImage.Particles.Params;
  cbThreshold.ItemIndex := Ord(P.ThresholdMethod);
  seThreshold.Value := P.Threshold;
  if P.DarkObjects then
    cbPolarity.ItemIndex := 0
  else
    cbPolarity.ItemIndex := 1;
  seSmooth.Value := P.Smoothing;
  seOpen.Value := P.OpenRadius;
  seClose.Value := P.CloseRadius;
  chkFill.Checked := P.FillHoles;
  chkSplit.Checked := P.SplitTouching;
  seSplitDepth.Value := P.SplitDepth;
  seSplitDepth.Enabled := P.SplitTouching;
  // Setting the ranges must not apply them again
  Old := FUpdating;
  FUpdating := True;
  try
    seMinDiameter.Value := P.MinDiameter;
    seMaxDiameter.Value := P.MaxDiameter;
    seMinAspect.Value := P.MinAspect;
    seMaxAspect.Value := P.MaxAspect;
  finally
    FUpdating := Old;
  end;
  chkEdges.Checked := P.ExcludeEdges;
  seOutlineSmooth.Value := P.OutlineSmoothing;
  if P.ColorClick then
    cbClickMode.ItemIndex := 1
  else
    cbClickMode.ItemIndex := 0;
  edtParticleTolerance.Value := P.ColourTolerance;
  edtParticleTolerance.Enabled := P.ColorClick;
  chkShow.Checked := MapImage.ShowParticles;
  seThreshold.Enabled := cbThreshold.ItemIndex = Ord(tmManual);

  P := MapImage.Areas.Params;
  edtAreaTolerance.Value := P.ColourTolerance;
  chkAreaFill.Checked := P.FillHoles;
  seAreaBorder.Value := P.BorderGrowth;
  seAreaSmooth.Value := P.OutlineSmoothing;
  chkShowAreas.Checked := MapImage.ShowAreas;
end;
procedure TMapFrame.RunAnalysis(const Region: TRect);
begin
  if not Assigned(MapImage) then Exit;
  ParamsToMap;
  Screen.Cursor := crHourGlass;
  try
    MapImage.AnalyzeParticles(Region);
  finally
    Screen.Cursor := crDefault;
  end;
  ShowResults;
  UpdateControls;
end;
procedure TMapFrame.ShowResults;
var
  i, Bins, Excluded: Integer;
  St, Ar: TParticleStats;
  Edges, Counts: TDoubleDynArray;
  U: String;
begin
  srHist.Clear;
  srAspect.Clear;
  St := MapImage.Particles.Stats(pqDiameter);
  Ar := MapImage.Particles.Stats(pqAspect);
  Excluded := MapImage.Particles.Count - St.Count;
  U := MapImage.MapScale.Units;
  if (St.Count = 0) then
  begin
    if (Excluded > 0) then
      lblResults.Caption := Format('No particles counted (%d excluded)', [Excluded])
    else
      lblResults.Caption := 'No particles found';
    Exit;
  end;
  lblResults.Caption := Format('N = %d, threshold = %.4g' + LineEnding +
    'Eq. diameter = %.4g ± %.4g %s' + LineEnding + 'Median = %.4g %s, range %.4g-%.4g',
    [St.Count, MapImage.Particles.UsedThreshold, St.Mean, St.SD, U, St.Median, U,
     St.MinValue, St.MaxValue]);
  if (Ar.Count > 0) then
    lblResults.Caption := lblResults.Caption + LineEnding +
      Format('Aspect ratio = %.3g ± %.3g', [Ar.Mean, Ar.SD]);
  if (Excluded > 0) then
    lblResults.Caption := lblResults.Caption + LineEnding + Format('%d excluded by the ranges', [Excluded]);

  chHist.BottomAxis.Title.Caption := 'Equivalent diameter (' + U + ')';
  Bins := EnsureRange(Round(Sqrt(St.Count)), 5, 30);
  MapImage.Particles.Histogram(pqDiameter, Bins, Edges, Counts);
  for i := 0 to Bins - 1 do
    srHist.AddXY((Edges[i] + Edges[i + 1])/2, Counts[i]);

  chAspect.BottomAxis.Title.Caption := 'Aspect ratio';
  if (Ar.Count = 0) then Exit;
  Bins := EnsureRange(Round(Sqrt(Ar.Count)), 5, 30);
  MapImage.Particles.Histogram(pqAspect, Bins, Edges, Counts);
  for i := 0 to Bins - 1 do
    srAspect.AddXY((Edges[i] + Edges[i + 1])/2, Counts[i]);
end;
procedure TMapFrame.MapScaleBarPicked(Sender: TObject; const P1, P2: TCurvePoint);
var
  V: array [0..1] of String;
begin
  V[0] := '100';
  V[1] := 'nm';
  if AskValues('Scale bar', ['Length', 'Units'], V) and (ParseFloat(V[0]) > 0) then
    MapImage.MapScale.SetScaleBar(P1, P2, ParseFloat(V[0]), Trim(V[1]));
  MapImage.Tool := mtSelect;
  UpdateControls;
end;
procedure TMapFrame.MapReferencePicked(Sender: TObject; const ImgPts: TScalePoints);
var
  V: array [0..6] of String;
  MapPts: TScalePoints;
  i: Integer;
begin
  for i := 0 to 5 do
    V[i] := '0';
  V[6] := 'm';
  if AskValues('Reference points',
    ['Point 1: x', 'Point 1: y', 'Point 2: x', 'Point 2: y', 'Point 3: x', 'Point 3: y', 'Units'], V) then
  begin
    for i := 1 to 3 do
      MapPts[i] := TCurvePoint.Create(ParseFloat(V[2*i - 2]), ParseFloat(V[2*i - 1]));
    MapImage.MapScale.SetReference(ImgPts, MapPts, Trim(V[6]));
    if not MapImage.MapScale.IsValid then
      MessageDlg('The three reference points are collinear.', mtWarning, [mbOK], 0);
  end;
  MapImage.Tool := mtSelect;
  UpdateControls;
end;
procedure TMapFrame.MapColorBarPicked(Sender: TObject; const P1, P2: TCurvePoint);
var
  V: array [0..3] of String;
begin
  V[0] := '0';
  V[1] := '1';
  V[2] := '';
  V[3] := 'False';
  if AskValues('Colour bar', ['Value at first point', 'Value at second point', 'Units',
    '?Logarithmic scale'], V) then
    MapImage.SetColorBar(P1, P2, ParseFloat(V[0]), ParseFloat(V[1]),
                     SameText(V[3], 'True'), Trim(V[2]));
  MapImage.Tool := mtSelect;
  UpdateControls;
end;
procedure TMapFrame.MapFeatureAdded(Sender: TObject; Feature: TMapFeature);
begin
  UpdateControls;
end;
procedure TMapFrame.MapSelectionChanged(Sender: TObject);
begin
  UpdateControls;
end;
procedure TMapFrame.MapRegionSelected(Sender: TObject; RegionRect: TRect);
begin
  RunAnalysis(RegionRect);
end;
end.
