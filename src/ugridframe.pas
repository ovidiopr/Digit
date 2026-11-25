unit uGridFrame;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, StdCtrls, ComCtrls, Buttons,
  Dialogs, ActnList, BCTrackbarUpdown, uImageViewer;

type
  // Grid colour picked with the next click on the image
  TGridPick = (gpNone, gpMajor, gpMinor, gpBackground);

  { TGridFrame }
  // Grid removal settings, shared by plots and maps
  TGridFrame = class(TFrame)
    tbGrid: TToolBar;
    tbRemoveGrid: TToolButton;
    tbShowHideGrid: TToolButton;
    btnMergeMask: TToolButton;
    sbGrid: TScrollBox;
    lblMajorGrid: TLabel;
    btnMajorGrid: TColorButton;
    btnMajorGridColor: TSpeedButton;
    lblMinorGrid: TLabel;
    btnMinorGrid: TColorButton;
    btnMinorGridColor: TSpeedButton;
    lblBackground: TLabel;
    btnBackground: TColorButton;
    btnBackgroundColor: TSpeedButton;
    lblGridTolerance: TLabel;
    edtGridTolerance: TBCTrackbarUpdown;
    lblGridThreshold: TLabel;
    edtGridThreshold: TBCTrackbarUpdown;
    chbRebuildCurve: TCheckBox;
    lblGridMask: TLabel;
    edtGridMask: TBCTrackbarUpdown;
    procedure btnBackgroundColorChanged(Sender: TObject);
    procedure btnMajorGridColorChanged(Sender: TObject);
    procedure btnMinorGridColorChanged(Sender: TObject);
    procedure chbRebuildCurveChange(Sender: TObject);
    procedure edtGridMaskChange(Sender: TObject; AByUser: Boolean);
    procedure edtGridThresholdChange(Sender: TObject; AByUser: Boolean);
    procedure edtGridToleranceChange(Sender: TObject; AByUser: Boolean);
  private
    FViewer: TImageViewer;
    FPick: TGridPick;
    FOnGridRemoved: TNotifyEvent;
    procedure SetPick(Value: TGridPick);
  public
    procedure BindShell;
    procedure UpdateEditors;
    procedure UpdateShowHide;
    procedure UpdateShellActions(Active: Boolean);
    procedure UpdatePickAction(AAction: TObject; APick: TGridPick);
    procedure InvalidateEditors;
    procedure RemoveGrid;
    procedure ShowHideGrid;
    procedure MergeMask;
    procedure TogglePick(APick: TGridPick);
    function PickColor(X, Y: Integer): Boolean;

    property Viewer: TImageViewer read FViewer write FViewer;
    property Pick: TGridPick read FPick write SetPick;
    property OnGridRemoved: TNotifyEvent read FOnGridRemoved write FOnGridRemoved;
  end;

implementation

{$R *.lfm}

uses
  uMain;

procedure TGridFrame.btnBackgroundColorChanged(Sender: TObject);
begin
  if Assigned(FViewer) and (FViewer.GridMask.BckgndColor <> btnBackground.ButtonColor) then
    FViewer.GridMask.BckgndColor := btnBackground.ButtonColor;
end;

procedure TGridFrame.btnMajorGridColorChanged(Sender: TObject);
begin
  if Assigned(FViewer) and (FViewer.GridMask.MajorGridColor <> btnMajorGrid.ButtonColor) then
    FViewer.GridMask.MajorGridColor := btnMajorGrid.ButtonColor;
end;

procedure TGridFrame.btnMinorGridColorChanged(Sender: TObject);
begin
  if Assigned(FViewer) and (FViewer.GridMask.MinorGridColor <> btnMinorGrid.ButtonColor) then
    FViewer.GridMask.MinorGridColor := btnMinorGrid.ButtonColor;
end;

procedure TGridFrame.chbRebuildCurveChange(Sender: TObject);
begin
  if Assigned(FViewer) and (FViewer.GridMask.FixCurve <> chbRebuildCurve.Checked) then
    FViewer.GridMask.FixCurve := chbRebuildCurve.Checked;
end;

procedure TGridFrame.edtGridMaskChange(Sender: TObject; AByUser: Boolean);
begin
  if AByUser and Assigned(FViewer) and (FViewer.GridMask.MaskSize <> edtGridMask.Value) then
    FViewer.GridMask.MaskSize := edtGridMask.Value;
end;

procedure TGridFrame.edtGridThresholdChange(Sender: TObject; AByUser: Boolean);
begin
  if AByUser and Assigned(FViewer) and (FViewer.GridMask.Threshold <> edtGridThreshold.Value/100) then
    FViewer.GridMask.Threshold := edtGridThreshold.Value/100;
end;

procedure TGridFrame.edtGridToleranceChange(Sender: TObject; AByUser: Boolean);
begin
  if AByUser and Assigned(FViewer) and (FViewer.GridMask.Tolerance <> edtGridTolerance.Value) then
    FViewer.GridMask.Tolerance := edtGridTolerance.Value;
end;

procedure TGridFrame.SetPick(Value: TGridPick);
begin
  FPick := Value;
  if Assigned(FViewer) then
  begin
    if (FPick = gpNone) then
      FViewer.Cursor := crDefault
    else
      FViewer.Cursor := crHandPoint;
  end;
end;

procedure TGridFrame.BindShell;
begin
  // Shared actions and images live in the main form
  tbGrid.Images := DigitMainForm.ImageList;
  tbGrid.ImagesWidth := 32;
  tbRemoveGrid.Action := DigitMainForm.GridRemoval;
  tbShowHideGrid.Action := DigitMainForm.GridShowHide;
  btnMergeMask.Action := DigitMainForm.GridMergeMask;
  btnMajorGridColor.Action := DigitMainForm.ModeMajorGridColor;
  btnMajorGridColor.Images := DigitMainForm.ImageList;
  btnMinorGridColor.Action := DigitMainForm.ModeMinorGridColor;
  btnMinorGridColor.Images := DigitMainForm.ImageList;
  btnBackgroundColor.Action := DigitMainForm.ModeBackgroundColor;
  btnBackgroundColor.Images := DigitMainForm.ImageList;
end;

procedure TGridFrame.UpdateEditors;
begin
  if not Assigned(FViewer) then Exit;

  with FViewer.GridMask do
  begin
    btnMajorGrid.ButtonColor := MajorGridColor;
    btnMinorGrid.ButtonColor := MinorGridColor;
    btnBackground.ButtonColor := BckgndColor;
    edtGridTolerance.Value := Tolerance;
    edtGridThreshold.Value := Round(100*Threshold);
    chbRebuildCurve.Checked := FixCurve;
    edtGridMask.Value := MaskSize;
  end;
end;

procedure TGridFrame.UpdateShowHide;
begin
  if not Assigned(FViewer) then Exit;

  DigitMainForm.GridShowHide.Checked := FViewer.GridMask.IsValid and FViewer.GridMask.IsActive;
  if DigitMainForm.GridShowHide.Checked then
    DigitMainForm.GridShowHide.ImageIndex := 40
  else
    DigitMainForm.GridShowHide.ImageIndex := 39;
end;

procedure TGridFrame.UpdateShellActions(Active: Boolean);
begin
  Active := Active and Assigned(FViewer) and FViewer.ImageIsLoaded;
  if not Active and (FPick <> gpNone) then
    Pick := gpNone;

  with DigitMainForm do
  begin
    GridRemoval.Enabled := Active and not (FViewer.GridMask.IsValid and FViewer.GridMask.IsActive);
    GridShowHide.Enabled := Active and FViewer.GridMask.IsValid;
    GridMergeMask.Enabled := Active and FViewer.GridMask.IsValid and FViewer.GridMask.IsActive;
    ModeMajorGridColor.Enabled := Active;
    ModeMinorGridColor.Enabled := Active;
    ModeBackgroundColor.Enabled := Active;
  end;
end;

procedure TGridFrame.UpdatePickAction(AAction: TObject; APick: TGridPick);
var
  Btn: TSpeedButton;
begin
  TAction(AAction).Checked := (FPick = APick);

  case APick of
    gpMajor: Btn := btnMajorGridColor;
    gpMinor: Btn := btnMinorGridColor;
    else Btn := btnBackgroundColor;
  end;
  if (Btn.Action = AAction) then
    Btn.Down := TAction(AAction).Checked;
end;

procedure TGridFrame.InvalidateEditors;
begin
  {$ifdef linux}
  edtGridTolerance.Invalidate;
  edtGridThreshold.Invalidate;
  edtGridMask.Invalidate;
  {$endif}
end;

procedure TGridFrame.RemoveGrid;
begin
  if not Assigned(FViewer) then Exit;

  FViewer.RemoveGrid(btnMajorGrid.ButtonColor, btnMinorGrid.ButtonColor,
    btnBackground.ButtonColor,
    edtGridTolerance.Value, edtGridThreshold.Value/100.0,
    chbRebuildCurve.Visible and chbRebuildCurve.Checked, edtGridMask.Value);
  UpdateShowHide;

  if Assigned(FOnGridRemoved) then
    FOnGridRemoved(Self);
end;

procedure TGridFrame.ShowHideGrid;
begin
  if not Assigned(FViewer) then Exit;

  FViewer.SwitchGrid;
  UpdateShowHide;
  DigitMainForm.GridRemoval.Enabled := not FViewer.GridMask.IsActive;
end;

procedure TGridFrame.MergeMask;
begin
  if not Assigned(FViewer) then Exit;

  if (MessageDlg('You are about to merge the grid mask with the image.' +
    ' This action cannot be undone. Continue?', mtWarning, [mbYes, mbNo], 0) = mrYes) then
    FViewer.MergeGridMask;
end;

procedure TGridFrame.TogglePick(APick: TGridPick);
begin
  if (FPick = APick) then
    Pick := gpNone
  else
    Pick := APick;
end;

function TGridFrame.PickColor(X, Y: Integer): Boolean;
var
  C: TColor;
begin
  Result := (FPick <> gpNone) and Assigned(FViewer);
  if not Result then Exit;

  C := FViewer.GetPixel(X, Y);
  case FPick of
    gpMajor: btnMajorGrid.ButtonColor := C;
    gpMinor: btnMinorGrid.ButtonColor := C;
    gpBackground: btnBackground.ButtonColor := C;
  end;
  Pick := gpNone;
end;

end.
