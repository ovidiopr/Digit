unit uParticles;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, DOM, uCoordinates, uMapScale;

const
  // Largest gap (px) bridged when particles are merged
  MaxMergeGap = 10;

type
  TThresholdMethod = (tmOtsu, tmTriangle, tmManual);

  TParticleParams = record
    ThresholdMethod: TThresholdMethod;
    Threshold: Double;
    DarkObjects: Boolean;
    Smoothing: Double;
    OpenRadius: Integer;
    CloseRadius: Integer;
    FillHoles: Boolean;
    SplitTouching: Boolean;
    SplitDepth: Double;
    // Counting ranges: equivalent diameter in map units, 0 = no upper limit
    MinDiameter: Double;
    MaxDiameter: Double;
    MinAspect: Double;
    MaxAspect: Double;
    ExcludeEdges: Boolean;
    OutlineSmoothing: Double;
    // Areas grown by colour
    ColourTolerance: Integer;
    BorderGrowth: Integer;
    // A click on the background grows a particle by color, not by threshold
    ColorClick: Boolean;
  end;

  TContour = array of TPoint;
  TOutline = array of TCurvePoint;
  TContours = array of TContour;
  TOutlines = array of TOutline;

  TParticle = record
    Id: Integer;
    AreaPx: Integer;
    PerimeterPx: Double;
    Centroid: TCurvePoint;
    CentroidMap: TCurvePoint;
    Area: Double;
    Perimeter: Double;
    EqDiameter: Double;
    FeretMax: Double;
    FeretMin: Double;
    Aspect: Double;
    Circularity: Double;
    Bounds: TRect;
    // Outer contour of each 8-connected piece
    Contours: TContours;
    // Smoothed sub-pixel outlines, empty when not smoothed
    Outlines: TOutlines;
    // Inside the counting ranges
    Counted: Boolean;
  end;
  TParticleArray = array of TParticle;

  TParticleQuantity = (pqDiameter, pqAspect);

  TParticleStats = record
    Count: Integer;
    Mean, SD, Median, MinValue, MaxValue: Double;
  end;

  TCancelQuery = function: Boolean of object;
  TProgressNotify = procedure(Percent: Integer) of object;

  // Detects, edits and measures particles; each pixel knows its particle
  TParticleAnalysis = class(TObject)
  private
    FParams: TParticleParams;
    FParticles: TParticleArray;
    FUsedThreshold: Double;
    FHasThreshold: Boolean;
    FWarning: String;
    FRegion: TRect;
    FWidth: Integer;
    FHeight: Integer;
    FGrey: array of Single;
    FSmooth: array of Single;
    FRGB: array of LongWord;
    FSmoothSigma: Double;
    FLabels: TIntegerDynArray;
    FScale: TMapScale;
    FNextId: Integer;
    FVersion: Integer;
    FOnCancel: TCancelQuery;
    FOnProgress: TProgressNotify;
    function GetCount: Integer;
    function GetReady: Boolean;
    function Cancelled: Boolean;
    procedure Progress(Percent: Integer);
    procedure Changed;
    procedure UpdateSmooth;
    function IsForeground(Value: Single): Boolean;
    function ComputeThreshold(const Vals: array of Double): Double;
    function AddParticle(const Pixels: TIntegerDynArray; First, Count: Integer): Integer;
    procedure Measure(var Part: TParticle);
    procedure ClearLabels(const Part: TParticle);
    procedure RemoveAt(Index: Integer);
    procedure PaintContour(const Part: TParticle);
    procedure Rebuild;
    procedure ParticleMask(Index: Integer; out Mask: TBooleanDynArray; out R: TRect);
    function PieceMap(const Part: TParticle; out Map: TIntegerDynArray): TIntegerDynArray;
    procedure AddPieces(const R: TRect; const Lbl: TIntegerDynArray; n: Integer);
    function SmoothParticle(Index: Integer; Sigma: Double): Boolean;
    function InRanges(const Part: TParticle): Boolean;
    function QuantityOf(const Part: TParticle; Quantity: TParticleQuantity): Double;
  public
    constructor Create;

    procedure Clear;
    procedure SetImage(const Grey: array of Single; AWidth, AHeight: Integer; Scale: TMapScale);
    procedure SetColours(const RGB: array of LongWord);
    procedure ReleaseImage;
    procedure Remeasure;

    function Run(ARegion: TRect; Replace: Boolean): Boolean;
    function AddAt(X, Y: Integer): Integer;
    function AddByColour(X, Y: Integer): Integer;
    function ParticleAt(X, Y: Integer): Integer;
    function ParticleOnLine(const P1, P2: TPoint): Integer;
    function IndexOf(Id: Integer): Integer;
    procedure Delete(const Ids: array of Integer);
    function Merge(const Ids: array of Integer; MaxGap: Integer = 0; Pieces: Boolean = False): Integer;
    function Split(Id: Integer): Boolean;
    function Cut(Id: Integer; const P1, P2: TPoint): Boolean;
    function SmoothOutlines(const Ids: array of Integer; Sigma: Double): Integer;
    function Snapshot: TParticleArray;
    procedure Restore(const Data: TParticleArray);
    procedure ApplyRanges;
    function ExcludedIds: TIntegerDynArray;

    function Stats(Quantity: TParticleQuantity = pqDiameter): TParticleStats;
    procedure Histogram(Quantity: TParticleQuantity; Bins: Integer; out Edges, Counts: TDoubleDynArray);
    procedure SaveCSV(const FileName: String; Scale: TMapScale);

    function ExportToXML(Doc: TXMLDocument; const AName: String = 'particles'): TDOMNode;
    procedure ImportFromXML(Node: TDOMNode);

    property Params: TParticleParams read FParams write FParams;
    property Particles: TParticleArray read FParticles;
    property Count: Integer read GetCount;
    property UsedThreshold: Double read FUsedThreshold;
    property Warning: String read FWarning;
    property Region: TRect read FRegion write FRegion;
    property Ready: Boolean read GetReady;
    property Version: Integer read FVersion;
    property OnCancel: TCancelQuery read FOnCancel write FOnCancel;
    property OnProgress: TProgressNotify read FOnProgress write FOnProgress;
  end;

function OtsuThreshold(const Values: array of Double; Bins: Integer = 256): Double;
function TriangleThreshold(const Values: array of Double; Dark: Boolean; Bins: Integer = 256): Double;

implementation

const
  // Moore neighbourhood, clockwise with y down: E, SE, S, SW, W, NW, N, NE
  DX: array [0..7] of Integer = (1, 1, 0, -1, -1, -1, 0, 1);
  DY: array [0..7] of Integer = (0, 1, 1, 1, 0, -1, -1, -1);
  // Smallest particle kept by an analysis (pixels)
  MinPixels = 4;
  // Threshold methods in project files
  MethodNames: array [TThresholdMethod] of String = ('Otsu', 'Triangle', 'Manual');

type
  TBoolGrid = TBooleanDynArray;
  TCurvePointArray = array of TCurvePoint;
  TPixelArray = array of TPoint;


function OtsuThreshold(const Values: array of Double; Bins: Integer = 256): Double;
var
  i, k, Best: Integer;
  Lo, Hi, w0, mu, mt, sb, sbBest, Total: Double;
  Hist: array of Double;
begin
  Result := 0;
  if (Length(Values) = 0) then Exit;
  Lo := Values[0];
  Hi := Values[0];
  for i := 1 to High(Values) do
  begin
    if (Values[i] < Lo) then Lo := Values[i];
    if (Values[i] > Hi) then Hi := Values[i];
  end;
  if (Hi <= Lo) then Exit(Lo);

  SetLength(Hist, Bins);
  for i := 0 to High(Values) do
  begin
    k := Min(Bins - 1, Trunc(Bins*(Values[i] - Lo)/(Hi - Lo)));
    Hist[k] := Hist[k] + 1;
  end;

  // Maximise the between-class variance
  Total := Length(Values);
  mt := 0;
  for k := 0 to Bins - 1 do
    mt := mt + k*Hist[k]/Total;
  w0 := 0;
  mu := 0;
  sbBest := -1;
  Best := 0;
  for k := 0 to Bins - 2 do
  begin
    w0 := w0 + Hist[k]/Total;
    mu := mu + k*Hist[k]/Total;
    if (w0 <= 0) or (w0 >= 1) then Continue;
    sb := Sqr(mt*w0 - mu)/(w0*(1 - w0));
    if (sb > sbBest) then
    begin
      sbBest := sb;
      Best := k;
    end;
  end;
  Result := Lo + (Best + 1)*(Hi - Lo)/Bins;
end;

function TriangleThreshold(const Values: array of Double; Dark: Boolean; Bins: Integer = 256): Double;
var
  i, k, p, e, Best: Integer;
  Lo, Hi, d, dBest, Nrm: Double;
  Hist: array of Double;
begin
  Result := 0;
  if (Length(Values) = 0) then Exit;
  Lo := Values[0];
  Hi := Values[0];
  for i := 1 to High(Values) do
  begin
    if (Values[i] < Lo) then Lo := Values[i];
    if (Values[i] > Hi) then Hi := Values[i];
  end;
  if (Hi <= Lo) then Exit(Lo);

  SetLength(Hist, Bins);
  for i := 0 to High(Values) do
  begin
    k := Min(Bins - 1, Trunc(Bins*(Values[i] - Lo)/(Hi - Lo)));
    Hist[k] := Hist[k] + 1;
  end;

  // Background peak and the end of the tail on the particle side
  p := 0;
  for k := 1 to Bins - 1 do
    if (Hist[k] > Hist[p]) then
      p := k;
  if Dark then
  begin
    e := 0;
    while (e < Bins - 1) and (Hist[e] = 0) do
      Inc(e);
  end
  else
  begin
    e := Bins - 1;
    while (e > 0) and (Hist[e] = 0) do
      Dec(e);
  end;

  // Histogram point farthest from the line between both
  Best := p;
  if (e <> p) then
  begin
    Nrm := Hypot(Hist[e] - Hist[p], e - p);
    dBest := -1;
    for k := Min(p, e) to Max(p, e) do
    begin
      d := Abs((Hist[e] - Hist[p])*k - (e - p)*Hist[k] + e*Hist[p] - Hist[e]*p)/Nrm;
      if (d > dBest) then
      begin
        dBest := d;
        Best := k;
      end;
    end;
  end;
  Result := Lo + (Best + 0.5)*(Hi - Lo)/Bins;
end;


procedure Morph(var M: TBoolGrid; W, H, R: Integer; Dilate: Boolean);
var
  x, y, i, j, n, xx, yy: Integer;
  OffX, OffY: array of Integer;
  Src: TBoolGrid;
  v: Boolean;
begin
  if (R <= 0) then Exit;
  n := 0;
  SetLength(OffX, Sqr(2*R + 1));
  SetLength(OffY, Sqr(2*R + 1));
  for j := -R to R do
    for i := -R to R do
      if (i*i + j*j <= R*R) then
      begin
        OffX[n] := i;
        OffY[n] := j;
        Inc(n);
      end;

  Src := Copy(M);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
    begin
      v := not Dilate;
      for i := 0 to n - 1 do
      begin
        xx := x + OffX[i];
        yy := y + OffY[i];
        // Pixels outside the region are ignored
        if (xx < 0) or (yy < 0) or (xx >= W) or (yy >= H) then Continue;
        if Dilate and Src[yy*W + xx] then
        begin
          v := True;
          Break;
        end;
        if (not Dilate) and (not Src[yy*W + xx]) then
        begin
          v := False;
          Break;
        end;
      end;
      M[y*W + x] := v;
    end;
end;

function CountPieces(const M: TBoolGrid; W, H: Integer): Integer;
var
  p, q, d, x, y, Top: Integer;
  Seen: TBooleanDynArray;
  Stack: TIntegerDynArray;
begin
  // Number of 8-connected pieces of the mask
  Result := 0;
  SetLength(Seen, W*H);
  SetLength(Stack, W*H);
  for p := 0 to W*H - 1 do
    if M[p] and not Seen[p] then
    begin
      Inc(Result);
      Seen[p] := True;
      Top := 0;
      Stack[0] := p;
      while (Top >= 0) do
      begin
        q := Stack[Top];
        Dec(Top);
        for d := 0 to 7 do
        begin
          x := q mod W + DX[d];
          y := q div W + DY[d];
          if (x >= 0) and (y >= 0) and (x < W) and (y < H) and M[y*W + x] and not Seen[y*W + x] then
          begin
            Seen[y*W + x] := True;
            Inc(Top);
            Stack[Top] := y*W + x;
          end;
        end;
      end;
    end;
end;

procedure FillHoles(var M: TBoolGrid; W, H: Integer);
var
  Outside: TBoolGrid;
  Stack: array of Integer;
  Top, p, x, y, k, q: Integer;

  procedure Push(xx, yy: Integer);
  begin
    q := yy*W + xx;
    if (not M[q]) and (not Outside[q]) then
    begin
      Outside[q] := True;
      if (Top >= Length(Stack)) then
        SetLength(Stack, 2*Length(Stack) + 1024);
      Stack[Top] := q;
      Inc(Top);
    end;
  end;

begin
  SetLength(Outside, W*H);
  SetLength(Stack, 1024);
  Top := 0;
  for x := 0 to W - 1 do
  begin
    Push(x, 0);
    Push(x, H - 1);
  end;
  for y := 0 to H - 1 do
  begin
    Push(0, y);
    Push(W - 1, y);
  end;
  // 4-connected background flood fill
  while (Top > 0) do
  begin
    Dec(Top);
    p := Stack[Top];
    x := p mod W;
    y := p div W;
    if (x > 0) then Push(x - 1, y);
    if (x < W - 1) then Push(x + 1, y);
    if (y > 0) then Push(x, y - 1);
    if (y < H - 1) then Push(x, y + 1);
  end;
  for k := 0 to W*H - 1 do
    if not Outside[k] then
      M[k] := True;
end;

function Cross(const O, A, B: TCurvePoint): Double; inline;
begin
  Result := (A.X - O.X)*(B.Y - O.Y) - (A.Y - O.Y)*(B.X - O.X);
end;

function ComparePts(const A, B: TCurvePoint): Integer;
begin
  if (A.X < B.X) then Result := -1
  else if (A.X > B.X) then Result := 1
  else if (A.Y < B.Y) then Result := -1
  else if (A.Y > B.Y) then Result := 1
  else Result := 0;
end;

procedure SortPts(var P: array of TCurvePoint; L, R: Integer);
var
  i, j: Integer;
  Pivot, T: TCurvePoint;
begin
  // Quicksort by x, then y
  while (L < R) do
  begin
    i := L;
    j := R;
    Pivot := P[(L + R) div 2];
    repeat
      while ComparePts(P[i], Pivot) < 0 do Inc(i);
      while ComparePts(P[j], Pivot) > 0 do Dec(j);
      if (i <= j) then
      begin
        T := P[i]; P[i] := P[j]; P[j] := T;
        Inc(i);
        Dec(j);
      end;
    until (i > j);
    if (L < j) then SortPts(P, L, j);
    L := i;
  end;
end;

// Signed area of a closed polygon
function OutlineArea(const P: TOutline): Double;
var
  i, j: Integer;
begin
  Result := 0;
  for i := 0 to High(P) do
  begin
    j := (i + 1) mod Length(P);
    Result := Result + P[i].X*P[j].Y - P[j].X*P[i].Y;
  end;
  Result := Result/2;
end;

function OutlineLength(const P: TOutline): Double;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(P) do
    Result := Result + P[i].DistanceTo(P[(i + 1) mod Length(P)]);
end;

// Points evenly spaced along the closed pixel contour
function ResampleContour(const C: TContour; Step: Double): TOutline;
var
  i, k, n: Integer;
  Total, t, s, Seg: Double;
  A, B: TCurvePoint;
begin
  Total := 0;
  for i := 0 to High(C) do
    Total := Total + Hypot(C[(i + 1) mod Length(C)].X - C[i].X, C[(i + 1) mod Length(C)].Y - C[i].Y);
  n := Max(8, Round(Total/Step));
  SetLength(Result, n);
  i := 0;
  s := 0;
  A := C[0];
  B := C[1 mod Length(C)];
  Seg := A.DistanceTo(B);
  for k := 0 to n - 1 do
  begin
    t := k*Total/n;
    while (s + Seg < t) and (i < High(C)) do
    begin
      s := s + Seg;
      Inc(i);
      A := C[i];
      B := C[(i + 1) mod Length(C)];
      Seg := A.DistanceTo(B);
    end;
    if (Seg > 0) then
      Result[k] := A + ((t - s)/Seg)*(B - A)
    else
      Result[k] := A;
  end;
end;

// Gaussian smoothing of a closed outline, Sigma in samples
function GaussOutline(const P: TOutline; Sigma: Double): TOutline;
var
  i, j, n, r: Integer;
  W: array of Double;
  Sum: Double;
  Q: TCurvePoint;
begin
  n := Length(P);
  r := Min(n div 2 - 1, Ceil(3*Sigma));
  if (r < 1) or (Sigma <= 0) then
  begin
    Result := Copy(P);
    Exit;
  end;
  SetLength(W, 2*r + 1);
  Sum := 0;
  for j := -r to r do
  begin
    W[j + r] := Exp(-0.5*Sqr(j/Sigma));
    Sum := Sum + W[j + r];
  end;
  SetLength(Result, n);
  for i := 0 to n - 1 do
  begin
    Q := TCurvePoint.Create(0, 0);
    for j := -r to r do
      Q := Q + (W[j + r]/Sum)*P[((i + j) mod n + n) mod n];
    Result[i] := Q;
  end;
end;

// Moves every point a distance D along the outward normal
function OffsetOutline(const P: TOutline; D: Double): TOutline;
var
  i, n: Integer;
  T: TCurvePoint;
  L, Sgn: Double;
begin
  n := Length(P);
  Sgn := Sign(OutlineArea(P));
  SetLength(Result, n);
  for i := 0 to n - 1 do
  begin
    T := P[(i + 1) mod n] - P[(i + n - 1) mod n];
    L := Hypot(T.X, T.Y);
    if (L > 0) then
      Result[i] := P[i] + (Sgn*D/L)*TCurvePoint.Create(T.Y, -T.X)
    else
      Result[i] := P[i];
  end;
end;

// Project text: 'x y;x y;...' with two decimals
function OutlineToStr(const P: TOutline): String;
var
  i: Integer;
  FS: TFormatSettings;
begin
  FS := DefaultFormatSettings;
  FS.DecimalSeparator := '.';
  Result := '';
  for i := 0 to High(P) do
  begin
    if (i > 0) then
      Result := Result + ';';
    Result := Result + FloatToStrF(P[i].X, ffFixed, 15, 2, FS) + ' ' + FloatToStrF(P[i].Y, ffFixed, 15, 2, FS);
  end;
end;

function StrToOutline(const S: String): TOutline;
var
  i, n, Start: Integer;
  V: array of Double;
begin
  // Numbers separated by spaces or semicolons, taken in pairs
  SetLength(V, Length(S) div 2 + 1);
  n := 0;
  i := 1;
  while (i <= Length(S)) do
  begin
    while (i <= Length(S)) and (S[i] in [' ', ';']) do
      Inc(i);
    Start := i;
    while (i <= Length(S)) and not (S[i] in [' ', ';']) do
      Inc(i);
    if (i > Start) and (n < Length(V)) then
    begin
      V[n] := ParseFloat(Copy(S, Start, i - Start));
      Inc(n);
    end;
  end;
  n := n div 2;
  if (n < 3) then
    n := 0;
  SetLength(Result, n);
  for i := 0 to n - 1 do
    Result[i] := TCurvePoint.Create(V[2*i], V[2*i + 1]);
end;

// Insertion sort, there are few crossings per row
procedure SortValues(var A: array of Double; Count: Integer);
var
  i, j: Integer;
  t: Double;
begin
  for i := 1 to Count - 1 do
  begin
    t := A[i];
    j := i - 1;
    while (j >= 0) and (A[j] > t) do
    begin
      A[j + 1] := A[j];
      Dec(j);
    end;
    A[j + 1] := t;
  end;
end;

function ConvexHull(Pts: array of TCurvePoint): TCurvePointArray;
var
  i, n, k, t: Integer;
  H: array of TCurvePoint;
begin
  n := Length(Pts);
  SetLength(Result, 0);
  if (n = 0) then Exit;
  SortPts(Pts, 0, n - 1);
  SetLength(H, 2*n);
  k := 0;
  for i := 0 to n - 1 do
  begin
    while (k >= 2) and (Cross(H[k - 2], H[k - 1], Pts[i]) <= 0) do Dec(k);
    H[k] := Pts[i];
    Inc(k);
  end;
  t := k + 1;
  for i := n - 2 downto 0 do
  begin
    while (k >= t) and (Cross(H[k - 2], H[k - 1], Pts[i]) <= 0) do Dec(k);
    H[k] := Pts[i];
    Inc(k);
  end;
  SetLength(Result, Max(k - 1, 1));
  for i := 0 to High(Result) do
    Result[i] := H[i];
end;

procedure Ferets(const Hull: TCurvePointArray; out FMax, FMin: Double);
var
  i, j, n: Integer;
  E, Nrm: TCurvePoint;
  L, d, w: Double;
begin
  FMax := 0;
  FMin := 0;
  n := Length(Hull);
  if (n < 2) then Exit;
  for i := 0 to n - 1 do
    for j := i + 1 to n - 1 do
      FMax := Max(FMax, Hull[i].DistanceTo(Hull[j]));
  if (n < 3) then Exit;
  // Minimum caliper width over the hull edges
  FMin := Infinity;
  for i := 0 to n - 1 do
  begin
    E := Hull[(i + 1) mod n] - Hull[i];
    L := Sqrt(Sqr(E.X) + Sqr(E.Y));
    if (L = 0) then Continue;
    Nrm := TCurvePoint.Create(-E.Y/L, E.X/L);
    w := 0;
    for j := 0 to n - 1 do
    begin
      d := Abs((Hull[j].X - Hull[i].X)*Nrm.X + (Hull[j].Y - Hull[i].Y)*Nrm.Y);
      if (d > w) then w := d;
    end;
    if (w < FMin) then FMin := w;
  end;
  if IsInfinite(FMin) then FMin := 0;
end;

// Separable Gaussian blur, edges replicated
procedure GaussianSmooth(const Src: array of Single; var Dst: array of Single;
  W, H: Integer; Sigma: Double);
var
  x, y, i, R, xx, yy: Integer;
  K: array of Double;
  Tmp: array of Single;
  s, Sum: Double;
begin
  if (Sigma <= 0) then
  begin
    for i := 0 to W*H - 1 do
      Dst[i] := Src[i];
    Exit;
  end;
  R := Max(1, Ceil(3*Sigma));
  SetLength(K, 2*R + 1);
  Sum := 0;
  for i := -R to R do
  begin
    K[i + R] := Exp(-Sqr(i)/(2*Sqr(Sigma)));
    Sum := Sum + K[i + R];
  end;
  for i := 0 to 2*R do
    K[i] := K[i]/Sum;

  SetLength(Tmp, W*H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
    begin
      s := 0;
      for i := -R to R do
      begin
        xx := EnsureRange(x + i, 0, W - 1);
        s := s + K[i + R]*Src[y*W + xx];
      end;
      Tmp[y*W + x] := s;
    end;
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
    begin
      s := 0;
      for i := -R to R do
      begin
        yy := EnsureRange(y + i, 0, H - 1);
        s := s + K[i + R]*Tmp[yy*W + x];
      end;
      Dst[y*W + x] := s;
    end;
end;

// 1D squared distance (Felzenszwalb-Huttenlocher), F[0] and F[N + 1] are background
procedure DistLine(const F: array of Double; N: Integer; var D: array of Double;
  var V: array of Integer; var Z: array of Double);
var
  q, k: Integer;
  s: Double;
begin
  k := 0;
  V[0] := 0;
  Z[0] := -Infinity;
  Z[1] := Infinity;
  for q := 1 to N + 1 do
  begin
    s := ((F[q] + Sqr(q)) - (F[V[k]] + Sqr(V[k])))/(2*q - 2*V[k]);
    while (s <= Z[k]) do
    begin
      Dec(k);
      s := ((F[q] + Sqr(q)) - (F[V[k]] + Sqr(V[k])))/(2*q - 2*V[k]);
    end;
    Inc(k);
    V[k] := q;
    Z[k] := s;
    Z[k + 1] := Infinity;
  end;
  k := 0;
  for q := 0 to N + 1 do
  begin
    while (Z[k + 1] < q) do
      Inc(k);
    D[q] := Sqr(q - V[k]) + F[V[k]];
  end;
end;

// Exact squared distance to the background; outside the grid is background
procedure DistanceSq(const Mask: TBoolGrid; W, H: Integer; out D2: TIntegerDynArray);
const
  Big = 1e20;
var
  x, y, n: Integer;
  F, D, Z: array of Double;
  V: array of Integer;
  G: array of Double;
begin
  n := Max(W, H) + 2;
  SetLength(F, n);
  SetLength(D, n);
  SetLength(Z, n + 1);
  SetLength(V, n);
  SetLength(G, W*H);
  SetLength(D2, W*H);

  for x := 0 to W - 1 do
  begin
    F[0] := 0;
    F[H + 1] := 0;
    for y := 0 to H - 1 do
      if Mask[y*W + x] then
        F[y + 1] := Big
      else
        F[y + 1] := 0;
    DistLine(F, H, D, V, Z);
    for y := 0 to H - 1 do
      G[y*W + x] := D[y + 1];
  end;

  for y := 0 to H - 1 do
  begin
    F[0] := 0;
    F[W + 1] := 0;
    for x := 0 to W - 1 do
      F[x + 1] := G[y*W + x];
    DistLine(F, W, D, V, Z);
    for x := 0 to W - 1 do
      D2[y*W + x] := Round(D[x + 1]);
  end;
end;

function FindRoot(var Par: TIntegerDynArray; a: Integer): Integer;
var
  r, t: Integer;
begin
  r := a;
  while (Par[r] <> r) do
    r := Par[r];
  // Path compression
  while (Par[a] <> r) do
  begin
    t := Par[a];
    Par[a] := r;
    a := t;
  end;
  Result := r;
end;

// Labels the mask; with Split, basins deeper than Depth (px) stay apart
function Segment(const Mask: TBoolGrid; W, H: Integer; Split: Boolean; Depth: Double;
  out Lbl: TIntegerDynArray): Integer;
var
  N, i, k, t, p, q, x, y, nx, ny, ra, rb, MaxD, Cnt, Acc: Integer;
  D2, Hist, Start, Order, Par, Ids: TIntegerDynArray;
  Peak: array of Single;
  vp: Double;
begin
  N := W*H;
  if Split then
    DistanceSq(Mask, W, H, D2)
  else
  begin
    SetLength(D2, N);
    for i := 0 to N - 1 do
      D2[i] := 0;
  end;

  // Pixels by decreasing distance (counting sort)
  MaxD := 0;
  Cnt := 0;
  for i := 0 to N - 1 do
    if Mask[i] then
    begin
      Inc(Cnt);
      if (D2[i] > MaxD) then
        MaxD := D2[i];
    end;
  SetLength(Hist, MaxD + 1);
  SetLength(Start, MaxD + 1);
  for i := 0 to MaxD do
    Hist[i] := 0;
  for i := 0 to N - 1 do
    if Mask[i] then
      Inc(Hist[D2[i]]);
  Acc := 0;
  for k := MaxD downto 0 do
  begin
    Start[k] := Acc;
    Inc(Acc, Hist[k]);
  end;
  SetLength(Order, Cnt);
  for i := 0 to N - 1 do
    if Mask[i] then
    begin
      Order[Start[D2[i]]] := i;
      Inc(Start[D2[i]]);
    end;

  // Union-find flooding; shallow basins join their neighbour
  SetLength(Par, N);
  SetLength(Peak, N);
  for i := 0 to N - 1 do
    Par[i] := -1;
  for t := 0 to Cnt - 1 do
  begin
    p := Order[t];
    Par[p] := p;
    vp := Sqrt(D2[p]);
    Peak[p] := vp;
    x := p mod W;
    y := p div W;
    for k := 0 to 7 do
    begin
      nx := x + DX[k];
      ny := y + DY[k];
      if (nx < 0) or (ny < 0) or (nx >= W) or (ny >= H) then Continue;
      q := ny*W + nx;
      if (Par[q] < 0) then Continue;
      ra := FindRoot(Par, p);
      rb := FindRoot(Par, q);
      if (ra = rb) then Continue;
      if (not Split) or (Min(Peak[ra], Peak[rb]) - vp < Depth) then
      begin
        if (Peak[ra] >= Peak[rb]) then
          Par[rb] := ra
        else
          Par[ra] := rb;
      end;
    end;
  end;

  // Compact labels in raster order
  SetLength(Lbl, N);
  SetLength(Ids, N);
  for i := 0 to N - 1 do
  begin
    Lbl[i] := 0;
    Ids[i] := 0;
  end;
  Result := 0;
  for i := 0 to N - 1 do
    if (Par[i] >= 0) then
    begin
      ra := FindRoot(Par, i);
      if (Ids[ra] = 0) then
      begin
        Inc(Result);
        Ids[ra] := Result;
      end;
      Lbl[i] := Ids[ra];
    end;
end;

// 4-connected line, so that it separates 8-connected regions
function LinePixels(const P1, P2: TPoint): TPixelArray;
var
  x, y, dx, dy, sx, sy, err, e2, n: Integer;

  procedure Add;
  begin
    if (n >= Length(Result)) then
      SetLength(Result, 2*n + 16);
    Result[n] := Point(x, y);
    Inc(n);
  end;

begin
  SetLength(Result, 0);
  n := 0;
  x := P1.X;
  y := P1.Y;
  dx := Abs(P2.X - P1.X);
  dy := Abs(P2.Y - P1.Y);
  sx := Sign(P2.X - P1.X);
  sy := Sign(P2.Y - P1.Y);
  err := dx - dy;
  Add;
  while (x <> P2.X) or (y <> P2.Y) do
  begin
    e2 := 2*err;
    if (e2 > -dy) then
    begin
      Dec(err, dy);
      Inc(x, sx);
    end
    else
    begin
      Inc(err, dx);
      Inc(y, sy);
    end;
    Add;
  end;
  SetLength(Result, n);
end;

function RectInside(const Inner, Outer: TRect): Boolean;
begin
  Result := (Inner.Left >= Outer.Left) and (Inner.Top >= Outer.Top) and
            (Inner.Right <= Outer.Right) and (Inner.Bottom <= Outer.Bottom);
end;

//===========================|TParticleAnalysis|=============================//
constructor TParticleAnalysis.Create;
begin
  inherited Create;
  with FParams do
  begin
    ThresholdMethod := tmOtsu;
    Threshold := 128;
    DarkObjects := True;
    Smoothing := 1;
    OpenRadius := 0;
    CloseRadius := 0;
    FillHoles := True;
    SplitTouching := True;
    SplitDepth := 2;
    MinDiameter := 0;
    MaxDiameter := 0;
    MinAspect := 1;
    MaxAspect := 0;
    ExcludeEdges := True;
    OutlineSmoothing := 2;
    ColourTolerance := 32;
    BorderGrowth := 1;
  end;
  FRegion := TRect.Create(0, 0, 0, 0);
  FWidth := 0;
  FHeight := 0;
  FSmoothSigma := -1;
  FHasThreshold := False;
  FNextId := 1;
  FVersion := 0;
end;

function TParticleAnalysis.GetCount: Integer;
begin
  Result := Length(FParticles);
end;

function TParticleAnalysis.GetReady: Boolean;
begin
  Result := (FWidth > 0) and (FHeight > 0);
end;

function TParticleAnalysis.Cancelled: Boolean;
begin
  Result := Assigned(FOnCancel) and FOnCancel();
end;

procedure TParticleAnalysis.Progress(Percent: Integer);
begin
  if Assigned(FOnProgress) then
    FOnProgress(Percent);
end;

procedure TParticleAnalysis.Changed;
begin
  Inc(FVersion);
end;

procedure TParticleAnalysis.Clear;
begin
  SetLength(FParticles, 0);
  if Ready then
    FillChar(FLabels[0], Length(FLabels)*SizeOf(Integer), 0);
  FHasThreshold := False;
  FNextId := 1;
  Changed;
end;

procedure TParticleAnalysis.SetImage(const Grey: array of Single; AWidth, AHeight: Integer;
  Scale: TMapScale);
var
  i: Integer;
begin
  FWidth := AWidth;
  FHeight := AHeight;
  FScale := Scale;
  SetLength(FGrey, FWidth*FHeight);
  for i := 0 to FWidth*FHeight - 1 do
    FGrey[i] := Grey[i];
  SetLength(FSmooth, 0);
  FSmoothSigma := -1;
  SetLength(FLabels, FWidth*FHeight);
  // Outlines loaded from a project become pixels again
  Rebuild;
  Remeasure;
end;

procedure TParticleAnalysis.SetColours(const RGB: array of LongWord);
var
  i: Integer;
begin
  // Packed as R + G shl 8 + B shl 16, same size as the image
  SetLength(FRGB, Length(RGB));
  for i := 0 to High(RGB) do
    FRGB[i] := RGB[i];
end;

procedure TParticleAnalysis.ReleaseImage;
begin
  FWidth := 0;
  FHeight := 0;
  SetLength(FGrey, 0);
  SetLength(FRGB, 0);
  SetLength(FSmooth, 0);
  SetLength(FLabels, 0);
  FSmoothSigma := -1;
end;

procedure TParticleAnalysis.UpdateSmooth;
begin
  if (Length(FSmooth) = FWidth*FHeight) and SameValue(FSmoothSigma, FParams.Smoothing) then Exit;
  SetLength(FSmooth, FWidth*FHeight);
  GaussianSmooth(FGrey, FSmooth, FWidth, FHeight, FParams.Smoothing);
  FSmoothSigma := FParams.Smoothing;
end;

function TParticleAnalysis.IsForeground(Value: Single): Boolean;
begin
  if FParams.DarkObjects then
    Result := Value <= FUsedThreshold
  else
    Result := Value > FUsedThreshold;
end;

function TParticleAnalysis.ComputeThreshold(const Vals: array of Double): Double;
begin
  case FParams.ThresholdMethod of
    tmTriangle: Result := TriangleThreshold(Vals, FParams.DarkObjects);
    tmManual: Result := FParams.Threshold;
    else Result := OtsuThreshold(Vals);
  end;
end;

function TParticleAnalysis.IndexOf(Id: Integer): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to High(FParticles) do
    if (FParticles[i].Id = Id) then
      Exit(i);
end;

function TParticleAnalysis.AddByColour(X, Y: Integer): Integer;
var
  i, k, n, p, q, nx, ny, Cnt, Top, Tol3, Dark, SR, SG, SB, W, H, Grow: Integer;
  c: LongWord;
  R: TRect;
  Mask, Add: TBoolGrid;
  Stack, Comp: TIntegerDynArray;

  function Similar(Index: Integer): Boolean;
  var
    v: LongWord;
  begin
    v := FRGB[Index];
    Result := (FLabels[Index] = 0) and
      (Abs(Integer(v and $FF) - SR) + Abs(Integer((v shr 8) and $FF) - SG) +
       Abs(Integer((v shr 16) and $FF) - SB) <= Tol3);
  end;

  function IsDark(Index: Integer): Boolean;
  var
    v: LongWord;
  begin
    v := FRGB[Index];
    Result := (FLabels[Index] = 0) and
      (Integer(v and $FF) + Integer((v shr 8) and $FF) + Integer((v shr 16) and $FF) < Dark);
  end;

begin
  Result := 0;
  if not Ready or (Length(FRGB) <> FWidth*FHeight) then Exit;
  if (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then Exit;
  if (FLabels[Y*FWidth + X] <> 0) then Exit;

  // Reference colour: mean of the free pixels around the click
  SR := 0;
  SG := 0;
  SB := 0;
  n := 0;
  for ny := Max(0, Y - 1) to Min(FHeight - 1, Y + 1) do
    for nx := Max(0, X - 1) to Min(FWidth - 1, X + 1) do
      if (FLabels[ny*FWidth + nx] = 0) then
      begin
        c := FRGB[ny*FWidth + nx];
        Inc(SR, Integer(c and $FF));
        Inc(SG, Integer((c shr 8) and $FF));
        Inc(SB, Integer((c shr 16) and $FF));
        Inc(n);
      end;
  SR := SR div n;
  SG := SG div n;
  SB := SB div n;
  // Same rule as the plot colour tools: mean channel difference within the tolerance
  Tol3 := 3*FParams.ColourTolerance;
  Dark := SR + SG + SB - Tol3;
  if not Similar(Y*FWidth + X) then Exit;

  // 4-connected flood fill, so thin diagonal borders stop it
  SetLength(Mask, FWidth*FHeight);
  SetLength(Stack, FWidth*FHeight);
  Mask[Y*FWidth + X] := True;
  Stack[0] := Y*FWidth + X;
  Top := 0;
  R := TRect.Create(X, Y, X + 1, Y + 1);
  while (Top >= 0) do
  begin
    p := Stack[Top];
    Dec(Top);
    for k := 0 to 3 do
    begin
      nx := p mod FWidth + DX[2*k];
      ny := p div FWidth + DY[2*k];
      if (nx < 0) or (ny < 0) or (nx >= FWidth) or (ny >= FHeight) then Continue;
      q := ny*FWidth + nx;
      if Mask[q] or not Similar(q) then Continue;
      Mask[q] := True;
      Inc(Top);
      Stack[Top] := q;
      R.Left := Min(R.Left, nx);
      R.Top := Min(R.Top, ny);
      R.Right := Max(R.Right, nx + 1);
      R.Bottom := Max(R.Bottom, ny + 1);
    end;
  end;

  // Dark border lines around the region, a few pixels at most
  for Grow := 1 to FParams.BorderGrowth do
  begin
    R := TRect.Create(Max(0, R.Left - 1), Max(0, R.Top - 1), Min(FWidth, R.Right + 1), Min(FHeight, R.Bottom + 1));
    SetLength(Add, 0);
    SetLength(Add, R.Width*R.Height);
    for ny := R.Top to R.Bottom - 1 do
      for nx := R.Left to R.Right - 1 do
      begin
        p := ny*FWidth + nx;
        if Mask[p] or not IsDark(p) then Continue;
        for k := 0 to 3 do
        begin
          q := nx + DX[2*k];
          i := ny + DY[2*k];
          if (q >= 0) and (i >= 0) and (q < FWidth) and (i < FHeight) and Mask[i*FWidth + q] then
          begin
            Add[(ny - R.Top)*R.Width + nx - R.Left] := True;
            Break;
          end;
        end;
      end;
    for i := 0 to High(Add) do
      if Add[i] then
        Mask[(R.Top + i div R.Width)*FWidth + R.Left + i mod R.Width] := True;
  end;

  // Labels and symbols inside, never other areas
  W := R.Width;
  H := R.Height;
  SetLength(Add, 0);
  SetLength(Add, W*H);
  for i := 0 to W*H - 1 do
    Add[i] := Mask[(R.Top + i div W)*FWidth + R.Left + i mod W];
  if FParams.FillHoles then
    FillHoles(Add, W, H);
  SetLength(Comp, W*H);
  Cnt := 0;
  for i := 0 to W*H - 1 do
  begin
    p := (R.Top + i div W)*FWidth + R.Left + i mod W;
    if Add[i] and (FLabels[p] = 0) then
    begin
      Comp[Cnt] := p;
      Inc(Cnt);
    end;
  end;
  if (Cnt < MinPixels) then Exit;
  Result := AddParticle(Comp, 0, Cnt);
  Changed;
end;

function TParticleAnalysis.ParticleAt(X, Y: Integer): Integer;
begin
  Result := 0;
  if Ready and (X >= 0) and (Y >= 0) and (X < FWidth) and (Y < FHeight) then
    Result := FLabels[Y*FWidth + X];
end;

function TParticleAnalysis.ParticleOnLine(const P1, P2: TPoint): Integer;
var
  i, j, Id, Best, n: Integer;
  Line: TPixelArray;
  Ids, Hits: TIntegerDynArray;
begin
  // The particle crossed by most of the line
  Result := 0;
  if not Ready then Exit;
  Line := LinePixels(P1, P2);
  SetLength(Ids, 0);
  SetLength(Hits, 0);
  for i := 0 to High(Line) do
  begin
    Id := ParticleAt(Line[i].X, Line[i].Y);
    if (Id = 0) then Continue;
    j := 0;
    while (j < Length(Ids)) and (Ids[j] <> Id) do
      Inc(j);
    if (j = Length(Ids)) then
    begin
      n := Length(Ids);
      SetLength(Ids, n + 1);
      SetLength(Hits, n + 1);
      Ids[n] := Id;
      Hits[n] := 0;
    end;
    Inc(Hits[j]);
  end;
  Best := 0;
  for j := 0 to High(Ids) do
    if (Hits[j] > Best) then
    begin
      Best := Hits[j];
      Result := Ids[j];
    end;
end;

function TParticleAnalysis.AddParticle(const Pixels: TIntegerDynArray; First, Count: Integer): Integer;
var
  i, p, x, y: Integer;
  Part: TParticle;
begin
  Result := 0;
  if (Count <= 0) then Exit;
  Part := Default(TParticle);
  Part.Id := FNextId;
  Inc(FNextId);
  Part.Bounds := TRect.Create(FWidth, FHeight, 0, 0);
  for i := First to First + Count - 1 do
  begin
    p := Pixels[i];
    FLabels[p] := Part.Id;
    x := p mod FWidth;
    y := p div FWidth;
    Part.Bounds.Left := Min(Part.Bounds.Left, x);
    Part.Bounds.Top := Min(Part.Bounds.Top, y);
    Part.Bounds.Right := Max(Part.Bounds.Right, x + 1);
    Part.Bounds.Bottom := Max(Part.Bounds.Bottom, y + 1);
  end;
  Measure(Part);
  SetLength(FParticles, Length(FParticles) + 1);
  FParticles[High(FParticles)] := Part;
  Result := Part.Id;
end;

procedure TParticleAnalysis.Measure(var Part: TParticle);
var
  x, y, i, k, d, nx, ny, Dir, StartDir, ne, no, nc, n: Integer;
  SumX, SumY, LinScale: Double;
  Done, Found: Boolean;
  Cur: TPoint;
  Contour: TContour;
  Contours: TContours;
  Seeds, Map: TIntegerDynArray;
  Codes: array of Integer;
  Corners: array of TCurvePoint;
  Hull: TCurvePointArray;
begin
  // Area and centroid from the pixels
  Part.AreaPx := 0;
  SumX := 0;
  SumY := 0;
  for y := Part.Bounds.Top to Part.Bounds.Bottom - 1 do
    for x := Part.Bounds.Left to Part.Bounds.Right - 1 do
      if (FLabels[y*FWidth + x] = Part.Id) then
      begin
        Inc(Part.AreaPx);
        SumX := SumX + x;
        SumY := SumY + y;
      end;
  Part.Contours := nil;
  if (Part.AreaPx = 0) then Exit;

  // Moore-neighbour tracing of the outer contour of each piece (Jacob's stopping rule)
  Seeds := PieceMap(Part, Map);
  SetLength(Contours, Length(Seeds));
  Part.PerimeterPx := 0;
  n := 0;
  for k := 0 to High(Seeds) do
  begin
    Contour := nil;
    SetLength(Contour, 1);
    SetLength(Codes, 0);
    Cur := Point(Seeds[k] mod FWidth, Seeds[k] div FWidth);
    Contour[0] := Cur;
    Dir := 4;
    StartDir := -1;
    Done := False;
    while not Done do
    begin
      Found := False;
      for i := 0 to 7 do
      begin
        d := (Dir + 1 + i) mod 8;
        nx := Cur.X + DX[d];
        ny := Cur.Y + DY[d];
        if (nx >= 0) and (ny >= 0) and (nx < FWidth) and (ny < FHeight) and
           (FLabels[ny*FWidth + nx] = Part.Id) then
        begin
          Found := True;
          Break;
        end;
      end;
      if not Found then Break;
      if (StartDir < 0) then
        StartDir := d
      else if (Cur.X = Contour[0].X) and (Cur.Y = Contour[0].Y) and (d = StartDir) then
      begin
        SetLength(Contour, Length(Contour) - 1);
        Break;
      end;
      SetLength(Codes, Length(Codes) + 1);
      Codes[High(Codes)] := d;
      Cur := Point(nx, ny);
      SetLength(Contour, Length(Contour) + 1);
      Contour[High(Contour)] := Cur;
      Dir := (d + 4) mod 8;
    end;
    Contours[k] := Contour;
    Inc(n, Length(Contour));

    // Vossepoel-Smeulders perimeter from the chain code, summed over the pieces
    ne := 0;
    no := 0;
    nc := 0;
    for i := 0 to High(Codes) do
    begin
      if (Codes[i] mod 2 = 0) then Inc(ne) else Inc(no);
      if (Codes[i] <> Codes[(i + 1) mod Length(Codes)]) then Inc(nc);
    end;
    Part.PerimeterPx := Part.PerimeterPx + 0.980*ne + 1.406*no - 0.091*nc;
  end;
  Part.Contours := Contours;

  // Feret diameters from the pixel corners of all pieces, in map coordinates
  SetLength(Corners, 4*n);
  n := 0;
  for k := 0 to High(Contours) do
    for i := 0 to High(Contours[k]) do
    begin
      Corners[n] := FScale.ImgToMap(TCurvePoint.Create(Contours[k][i].X - 0.5, Contours[k][i].Y - 0.5));
      Corners[n + 1] := FScale.ImgToMap(TCurvePoint.Create(Contours[k][i].X + 0.5, Contours[k][i].Y - 0.5));
      Corners[n + 2] := FScale.ImgToMap(TCurvePoint.Create(Contours[k][i].X - 0.5, Contours[k][i].Y + 0.5));
      Corners[n + 3] := FScale.ImgToMap(TCurvePoint.Create(Contours[k][i].X + 0.5, Contours[k][i].Y + 0.5));
      Inc(n, 4);
    end;
  Hull := ConvexHull(Corners);
  Ferets(Hull, Part.FeretMax, Part.FeretMin);

  // Smoothed outlines give the perimeter and the Feret diameters
  n := 0;
  for k := 0 to High(Part.Outlines) do
    if (Length(Part.Outlines[k]) > 2) then
      Inc(n, Length(Part.Outlines[k]));
  if (n > 0) then
  begin
    SetLength(Corners, n);
    n := 0;
    Part.PerimeterPx := 0;
    for k := 0 to High(Part.Outlines) do
      if (Length(Part.Outlines[k]) > 2) then
      begin
        for i := 0 to High(Part.Outlines[k]) do
        begin
          Corners[n] := FScale.ImgToMap(Part.Outlines[k][i]);
          Inc(n);
        end;
        Part.PerimeterPx := Part.PerimeterPx + OutlineLength(Part.Outlines[k]);
      end;
    Hull := ConvexHull(Corners);
    Ferets(Hull, Part.FeretMax, Part.FeretMin);
  end;

  LinScale := Sqrt(FScale.PixelArea);
  Part.Centroid := TCurvePoint.Create(SumX/Part.AreaPx, SumY/Part.AreaPx);
  Part.CentroidMap := FScale.ImgToMap(Part.Centroid);
  Part.Area := Part.AreaPx*FScale.PixelArea;
  Part.Perimeter := Part.PerimeterPx*LinScale;
  Part.EqDiameter := 2*Sqrt(Part.Area/Pi);
  Part.Aspect := 0;
  if (Part.FeretMin > 0) then
    Part.Aspect := Part.FeretMax/Part.FeretMin;
  Part.Circularity := 0;
  if (Part.PerimeterPx > 0) then
    Part.Circularity := 4*Pi*Part.AreaPx/Sqr(Part.PerimeterPx);
  Part.Counted := InRanges(Part);
end;

procedure TParticleAnalysis.ClearLabels(const Part: TParticle);
var
  x, y: Integer;
begin
  for y := Part.Bounds.Top to Part.Bounds.Bottom - 1 do
    for x := Part.Bounds.Left to Part.Bounds.Right - 1 do
      if (FLabels[y*FWidth + x] = Part.Id) then
        FLabels[y*FWidth + x] := 0;
end;

procedure TParticleAnalysis.RemoveAt(Index: Integer);
var
  i: Integer;
begin
  if (Index < 0) or (Index > High(FParticles)) then Exit;
  if Ready then
    ClearLabels(FParticles[Index]);
  for i := Index to High(FParticles) - 1 do
    FParticles[i] := FParticles[i + 1];
  SetLength(FParticles, Length(FParticles) - 1);
end;

procedure TParticleAnalysis.PaintContour(const Part: TParticle);
var
  i, j, k, n, y, x, xa, xb, Cnt: Integer;
  y0, y1: Integer;
  Xs: array of Double;
  t: Double;
  C: TContour;
begin
  // Each piece is painted on its own
  for k := 0 to High(Part.Contours) do
  begin
    C := Part.Contours[k];
    n := Length(C);
    if (n = 0) then Continue;
    // Contour pixels, then the inside by even-odd scanlines through pixel centres
    for i := 0 to n - 1 do
      with C[i] do
        if (X >= 0) and (Y >= 0) and (X < FWidth) and (Y < FHeight) then
          FLabels[Y*FWidth + X] := Part.Id;
    // Rows from the outline itself, imported particles have no bounds yet
    y0 := FHeight;
    y1 := -1;
    for i := 0 to n - 1 do
    begin
      y0 := Min(y0, C[i].Y);
      y1 := Max(y1, C[i].Y);
    end;
    SetLength(Xs, n);
    for y := Max(0, y0) to Min(FHeight - 1, y1) do
    begin
      Cnt := 0;
      for i := 0 to n - 1 do
      begin
        j := (i + 1) mod n;
        y0 := C[i].Y;
        y1 := C[j].Y;
        if ((y0 <= y) and (y < y1)) or ((y1 <= y) and (y < y0)) then
        begin
          t := (y - y0)/(y1 - y0);
          Xs[Cnt] := C[i].X + t*(C[j].X - C[i].X);
          Inc(Cnt);
        end;
      end;
      // Insertion sort, there are few crossings per row
      for i := 1 to Cnt - 1 do
      begin
        t := Xs[i];
        j := i - 1;
        while (j >= 0) and (Xs[j] > t) do
        begin
          Xs[j + 1] := Xs[j];
          Dec(j);
        end;
        Xs[j + 1] := t;
      end;
      i := 0;
      while (i + 1 < Cnt) do
      begin
        xa := Max(0, Ceil(Xs[i]));
        xb := Min(FWidth - 1, Floor(Xs[i + 1]));
        for x := xa to xb do
          FLabels[y*FWidth + x] := Part.Id;
        Inc(i, 2);
      end;
    end;
  end;
end;

procedure TParticleAnalysis.Rebuild;
var
  i: Integer;
begin
  if not Ready then Exit;
  FillChar(FLabels[0], Length(FLabels)*SizeOf(Integer), 0);
  FNextId := 1;
  for i := 0 to High(FParticles) do
  begin
    PaintContour(FParticles[i]);
    FNextId := Max(FNextId, FParticles[i].Id + 1);
  end;
end;

procedure TParticleAnalysis.Remeasure;
var
  i, j, k: Integer;
begin
  if not Ready then Exit;
  for i := 0 to High(FParticles) do
    with FParticles[i] do
      if (Length(Contours) > 0) then
      begin
        // Bounds from the outlines, which enclose every pixel
        Bounds := TRect.Create(FWidth, FHeight, 0, 0);
        for j := 0 to High(Contours) do
          for k := 0 to High(Contours[j]) do
          begin
            Bounds.Left := Max(0, Min(Bounds.Left, Contours[j][k].X));
            Bounds.Top := Max(0, Min(Bounds.Top, Contours[j][k].Y));
            Bounds.Right := Min(FWidth, Max(Bounds.Right, Contours[j][k].X + 1));
            Bounds.Bottom := Min(FHeight, Max(Bounds.Bottom, Contours[j][k].Y + 1));
          end;
      end;
  for i := 0 to High(FParticles) do
    Measure(FParticles[i]);
  // Drop outlines that lost every pixel
  for i := High(FParticles) downto 0 do
    if (FParticles[i].AreaPx = 0) then
      RemoveAt(i);
  Changed;
end;

procedure TParticleAnalysis.ParticleMask(Index: Integer; out Mask: TBooleanDynArray; out R: TRect);
var
  x, y, W: Integer;
begin
  R := FParticles[Index].Bounds;
  W := R.Width;
  SetLength(Mask, W*R.Height);
  for y := R.Top to R.Bottom - 1 do
    for x := R.Left to R.Right - 1 do
      Mask[(y - R.Top)*W + (x - R.Left)] := (FLabels[y*FWidth + x] = FParticles[Index].Id);
end;

function TParticleAnalysis.PieceMap(const Part: TParticle; out Map: TIntegerDynArray): TIntegerDynArray;
var
  x, y, d, nx, ny, q, n, Sp, W, H: Integer;
  Stack: TIntegerDynArray;
begin
  // 8-connected pieces numbered from 1 in raster order; the result holds their first pixels
  Result := nil;
  W := Part.Bounds.Width;
  H := Part.Bounds.Height;
  SetLength(Map, Max(0, W*H));
  if (W <= 0) or (H <= 0) then Exit;
  SetLength(Stack, W*H);
  n := 0;
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      if (Map[y*W + x] = 0) and (FLabels[(y + Part.Bounds.Top)*FWidth + x + Part.Bounds.Left] = Part.Id) then
      begin
        Inc(n);
        SetLength(Result, n);
        Result[n - 1] := (y + Part.Bounds.Top)*FWidth + x + Part.Bounds.Left;
        Map[y*W + x] := n;
        Stack[0] := y*W + x;
        Sp := 0;
        while (Sp >= 0) do
        begin
          q := Stack[Sp];
          Dec(Sp);
          for d := 0 to 7 do
          begin
            nx := q mod W + DX[d];
            ny := q div W + DY[d];
            if (nx < 0) or (ny < 0) or (nx >= W) or (ny >= H) or (Map[ny*W + nx] <> 0) or
               (FLabels[(ny + Part.Bounds.Top)*FWidth + nx + Part.Bounds.Left] <> Part.Id) then
              Continue;
            Map[ny*W + nx] := n;
            Inc(Sp);
            Stack[Sp] := ny*W + nx;
          end;
        end;
      end;
end;

procedure TParticleAnalysis.AddPieces(const R: TRect; const Lbl: TIntegerDynArray; n: Integer);
var
  i, k, W, L: Integer;
  Cnt, Start, Pix: TIntegerDynArray;
begin
  // Pixels grouped by local label, then one particle per label
  W := R.Width;
  SetLength(Cnt, n + 2);
  SetLength(Start, n + 2);
  for k := 0 to n + 1 do
    Cnt[k] := 0;
  for i := 0 to High(Lbl) do
    Inc(Cnt[Lbl[i]]);
  Start[0] := 0;
  for k := 1 to n + 1 do
    Start[k] := Start[k - 1] + Cnt[k - 1];
  SetLength(Pix, Length(Lbl));
  for i := 0 to High(Lbl) do
  begin
    L := Lbl[i];
    Pix[Start[L]] := (R.Top + i div W)*FWidth + R.Left + i mod W;
    Inc(Start[L]);
  end;
  for k := 1 to n do
    AddParticle(Pix, Start[k] - Cnt[k], Cnt[k]);
end;

function TParticleAnalysis.Run(ARegion: TRect; Replace: Boolean): Boolean;
var
  W, H, x, y, i, k, n, L, p, Fg, Kept: Integer;
  Vals: array of Double;
  Mask: TBoolGrid;
  Lbl, Cnt, Start, Pix: TIntegerDynArray;
  Edge: TBooleanDynArray;
begin
  Result := False;
  FWarning := '';
  if not Ready then Exit;
  ARegion.Intersect(TRect.Create(0, 0, FWidth, FHeight));
  if ARegion.IsEmpty then Exit;
  FRegion := ARegion;
  W := ARegion.Width;
  H := ARegion.Height;

  // The whole image starts again, a region replaces what lies inside it
  if Replace then
  begin
    SetLength(FParticles, 0);
    FillChar(FLabels[0], Length(FLabels)*SizeOf(Integer), 0);
    FNextId := 1;
  end
  else
    for i := High(FParticles) downto 0 do
      if RectInside(FParticles[i].Bounds, ARegion) then
        RemoveAt(i);

  UpdateSmooth;
  SetLength(Vals, W*H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      Vals[y*W + x] := FSmooth[(y + ARegion.Top)*FWidth + x + ARegion.Left];
  FUsedThreshold := ComputeThreshold(Vals);
  FHasThreshold := True;

  // Pixels of particles kept from before are not available
  SetLength(Mask, W*H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      Mask[y*W + x] := IsForeground(Vals[y*W + x]) and
        (FLabels[(y + ARegion.Top)*FWidth + x + ARegion.Left] = 0);
  Progress(10);

  if (FParams.OpenRadius > 0) then
  begin
    Morph(Mask, W, H, FParams.OpenRadius, False);
    Morph(Mask, W, H, FParams.OpenRadius, True);
  end;
  if (FParams.CloseRadius > 0) then
  begin
    Morph(Mask, W, H, FParams.CloseRadius, True);
    Morph(Mask, W, H, FParams.CloseRadius, False);
  end;
  if FParams.FillHoles then
    FillHoles(Mask, W, H);
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
      if (FLabels[(y + ARegion.Top)*FWidth + x + ARegion.Left] <> 0) then
        Mask[y*W + x] := False;
  Fg := 0;
  for i := 0 to W*H - 1 do
    if Mask[i] then
      Inc(Fg);
  Progress(30);
  if Cancelled then Exit;

  n := Segment(Mask, W, H, FParams.SplitTouching, FParams.SplitDepth, Lbl);
  Progress(70);
  if Cancelled then Exit;

  // Pixels grouped by label, and labels touching the region border
  SetLength(Cnt, n + 2);
  SetLength(Start, n + 2);
  SetLength(Edge, n + 1);
  for k := 0 to n + 1 do
    Cnt[k] := 0;
  for k := 0 to n do
    Edge[k] := False;
  for y := 0 to H - 1 do
    for x := 0 to W - 1 do
    begin
      L := Lbl[y*W + x];
      Inc(Cnt[L]);
      if (x = 0) or (y = 0) or (x = W - 1) or (y = H - 1) then
        Edge[L] := True;
    end;
  Start[0] := 0;
  for k := 1 to n + 1 do
    Start[k] := Start[k - 1] + Cnt[k - 1];
  SetLength(Pix, W*H);
  for i := 0 to W*H - 1 do
  begin
    L := Lbl[i];
    Pix[Start[L]] := (ARegion.Top + i div W)*FWidth + ARegion.Left + i mod W;
    Inc(Start[L]);
  end;

  Kept := 0;
  for k := 1 to n do
  begin
    if (k mod 64 = 0) then
    begin
      Progress(70 + Round(30*k/n));
      if Cancelled then Break;
    end;
    if (Cnt[k] < MinPixels) or (FParams.ExcludeEdges and Edge[k]) then
      Continue;
    p := Start[k] - Cnt[k];
    AddParticle(Pix, p, Cnt[k]);
    Inc(Kept, Cnt[k]);
  end;

  // Most of the region taken as particles and then discarded: wrong polarity
  if (Fg > W*H div 2) and (Kept < Fg div 5) then
    if FParams.DarkObjects then
      FWarning := 'Most of the region is darker than the threshold and was discarded: ' +
        'the particles may be bright on a dark background.'
    else
      FWarning := 'Most of the region is brighter than the threshold and was discarded: ' +
        'the particles may be dark on a bright background.';

  Progress(100);
  Changed;
  Result := True;
end;

function TParticleAnalysis.AddAt(X, Y: Integer): Integer;
var
  i, k, p, q, nx, ny, Seed, Top, W, H, n, L, Best: Integer;
  Vals: array of Double;
  Stack, Comp, Lbl, Cnt: TIntegerDynArray;
  Visited: TBooleanDynArray;
  Mask: TBoolGrid;
  R: TRect;

  function IsFree(Index: Integer): Boolean;
  begin
    Result := (FLabels[Index] = 0) and IsForeground(FSmooth[Index]);
  end;

begin
  Result := 0;
  if not Ready or (X < 0) or (Y < 0) or (X >= FWidth) or (Y >= FHeight) then Exit;
  if (FLabels[Y*FWidth + X] <> 0) then Exit;
  UpdateSmooth;

  // Without a previous analysis, the threshold comes from the whole image
  if (FParams.ThresholdMethod = tmManual) then
    FUsedThreshold := FParams.Threshold
  else if not FHasThreshold then
  begin
    SetLength(Vals, FWidth*FHeight);
    for i := 0 to High(Vals) do
      Vals[i] := FSmooth[i];
    FUsedThreshold := ComputeThreshold(Vals);
    SetLength(Vals, 0);
  end;
  FHasThreshold := True;

  // Nearest foreground pixel within a few pixels of the click
  Seed := -1;
  Best := MaxInt;
  for ny := Max(0, Y - 3) to Min(FHeight - 1, Y + 3) do
    for nx := Max(0, X - 3) to Min(FWidth - 1, X + 3) do
      if IsFree(ny*FWidth + nx) and (Sqr(nx - X) + Sqr(ny - Y) < Best) then
      begin
        Best := Sqr(nx - X) + Sqr(ny - Y);
        Seed := ny*FWidth + nx;
      end;
  if (Seed < 0) then Exit;

  // 8-connected component of free foreground pixels
  SetLength(Visited, FWidth*FHeight);
  SetLength(Stack, 1024);
  SetLength(Comp, 1024);
  n := 0;
  Top := 1;
  Stack[0] := Seed;
  Visited[Seed] := True;
  R := TRect.Create(FWidth, FHeight, 0, 0);
  while (Top > 0) do
  begin
    Dec(Top);
    p := Stack[Top];
    if (n >= Length(Comp)) then
      SetLength(Comp, 2*n);
    Comp[n] := p;
    Inc(n);
    R.Left := Min(R.Left, p mod FWidth);
    R.Top := Min(R.Top, p div FWidth);
    R.Right := Max(R.Right, p mod FWidth + 1);
    R.Bottom := Max(R.Bottom, p div FWidth + 1);
    for k := 0 to 7 do
    begin
      nx := p mod FWidth + DX[k];
      ny := p div FWidth + DY[k];
      if (nx < 0) or (ny < 0) or (nx >= FWidth) or (ny >= FHeight) then Continue;
      q := ny*FWidth + nx;
      if Visited[q] or not IsFree(q) then Continue;
      Visited[q] := True;
      if (Top >= Length(Stack)) then
        SetLength(Stack, 2*Top);
      Stack[Top] := q;
      Inc(Top);
    end;
  end;

  // Local mask, holes filled without taking other particles
  W := R.Width;
  H := R.Height;
  SetLength(Mask, W*H);
  for i := 0 to n - 1 do
    Mask[(Comp[i] div FWidth - R.Top)*W + Comp[i] mod FWidth - R.Left] := True;
  if FParams.FillHoles then
    FillHoles(Mask, W, H);
  for i := 0 to W*H - 1 do
    if Mask[i] and (FLabels[(R.Top + i div W)*FWidth + R.Left + i mod W] <> 0) then
      Mask[i] := False;

  // A merged cluster is split, and the piece under the click is kept
  n := Segment(Mask, W, H, FParams.SplitTouching, FParams.SplitDepth, Lbl);
  if (n = 0) then Exit;
  L := Lbl[(Seed div FWidth - R.Top)*W + Seed mod FWidth - R.Left];
  if (L = 0) then
  begin
    SetLength(Cnt, n + 1);
    for k := 0 to n do
      Cnt[k] := 0;
    for i := 0 to W*H - 1 do
      Inc(Cnt[Lbl[i]]);
    L := 1;
    for k := 2 to n do
      if (Cnt[k] > Cnt[L]) then
        L := k;
  end;

  SetLength(Comp, W*H);
  n := 0;
  for i := 0 to W*H - 1 do
    if (Lbl[i] = L) then
    begin
      Comp[n] := (R.Top + i div W)*FWidth + R.Left + i mod W;
      Inc(n);
    end;
  Result := AddParticle(Comp, 0, n);
  Changed;
end;

procedure TParticleAnalysis.Delete(const Ids: array of Integer);
var
  i: Integer;
begin
  for i := 0 to High(Ids) do
    RemoveAt(IndexOf(Ids[i]));
  Changed;
end;

function TParticleAnalysis.Merge(const Ids: array of Integer; MaxGap: Integer = 0; Pieces: Boolean = False): Integer;
var
  i, k, x, y, n, r, R0, W, H: Integer;
  B: TRect;
  Member, Grown: TBoolGrid;
  Pix: TIntegerDynArray;
  Done: Boolean;
begin
  Result := 0;
  if not Ready or (Length(Ids) < 2) then Exit;
  for i := 0 to High(Ids) do
  begin
    k := IndexOf(Ids[i]);
    if (k < 0) then Exit;
    if (i = 0) then
      B := FParticles[k].Bounds
    else
      B.Union(FParticles[k].Bounds);
  end;

  // Room for the shapes to grow
  B := TRect.Create(Max(0, B.Left - MaxGap), Max(0, B.Top - MaxGap),
                    Min(FWidth, B.Right + MaxGap), Min(FHeight, B.Bottom + MaxGap));
  W := B.Width;
  H := B.Height;
  SetLength(Member, W*H);
  for y := B.Top to B.Bottom - 1 do
    for x := B.Left to B.Right - 1 do
      for i := 0 to High(Ids) do
        if (FLabels[y*FWidth + x] = Ids[i]) then
        begin
          Member[(y - B.Top)*W + x - B.Left] := True;
          Break;
        end;
  Done := (CountPieces(Member, W, H) = 1);

  // Particles grow until they touch (gap of 2r px), then the gap is closed
  if not Done and (MaxGap > 0) then
  begin
    R0 := 0;
    for r := 1 to MaxGap div 2 do
    begin
      Grown := Copy(Member);
      Morph(Grown, W, H, r, True);
      if (CountPieces(Grown, W, H) = 1) then
      begin
        R0 := r;
        Break;
      end;
    end;
    if (R0 > 0) then
      for r := R0 to MaxGap do
      begin
        Grown := Copy(Member);
        Morph(Grown, W, H, r, True);
        Morph(Grown, W, H, r, False);
        for i := 0 to W*H - 1 do
          Grown[i] := Member[i] or (Grown[i] and (FLabels[(B.Top + i div W)*FWidth + B.Left + i mod W] = 0));
        if (CountPieces(Grown, W, H) = 1) then
        begin
          Member := Grown;
          Done := True;
          Break;
        end;
      end;
  end;
  // Areas may keep separate pieces
  if not (Done or Pieces) then Exit;

  SetLength(Pix, W*H);
  n := 0;
  for i := 0 to W*H - 1 do
    if Member[i] then
    begin
      Pix[n] := (B.Top + i div W)*FWidth + B.Left + i mod W;
      Inc(n);
    end;
  for i := 0 to High(Ids) do
    RemoveAt(IndexOf(Ids[i]));
  Result := AddParticle(Pix, 0, n);
  Changed;
end;

function TParticleAnalysis.Split(Id: Integer): Boolean;
var
  Index, n: Integer;
  Depth: Double;
  Mask: TBooleanDynArray;
  Lbl: TIntegerDynArray;
  R: TRect;
begin
  Result := False;
  Index := IndexOf(Id);
  if not Ready or (Index < 0) then Exit;
  ParticleMask(Index, Mask, R);

  // More sensitive than the analysis, until it gives two or more pieces
  Depth := FParams.SplitDepth/2;
  repeat
    n := Segment(Mask, R.Width, R.Height, True, Depth, Lbl);
    Depth := Depth/2;
  until (n >= 2) or (Depth < 0.1);
  if (n < 2) then Exit;

  RemoveAt(Index);
  AddPieces(R, Lbl, n);
  Changed;
  Result := True;
end;

function TParticleAnalysis.Cut(Id: Integer; const P1, P2: TPoint): Boolean;
var
  Index, i, k, n, W, H, x, y, nx, ny, Left, Prev: Integer;
  Done: Boolean;
  Mask: TBooleanDynArray;
  Lbl: TIntegerDynArray;
  OnLine: TBooleanDynArray;
  Line: TPixelArray;
  R: TRect;
begin
  Result := False;
  Index := IndexOf(Id);
  if not Ready or (Index < 0) then Exit;
  ParticleMask(Index, Mask, R);
  W := R.Width;
  H := R.Height;

  // Remove the line pixels and look for separate pieces
  SetLength(OnLine, W*H);
  Line := LinePixels(P1, P2);
  for i := 0 to High(Line) do
  begin
    x := Line[i].X - R.Left;
    y := Line[i].Y - R.Top;
    if (x >= 0) and (y >= 0) and (x < W) and (y < H) and Mask[y*W + x] then
    begin
      Mask[y*W + x] := False;
      OnLine[y*W + x] := True;
    end;
  end;
  n := Segment(Mask, W, H, False, 0, Lbl);
  if (n < 2) then Exit;

  // Line pixels join a neighbouring piece
  Prev := W*H + 1;
  repeat
    Left := 0;
    for i := 0 to W*H - 1 do
      if OnLine[i] and (Lbl[i] = 0) then
      begin
        for k := 0 to 7 do
        begin
          nx := i mod W + DX[k];
          ny := i div W + DY[k];
          if (nx < 0) or (ny < 0) or (nx >= W) or (ny >= H) then Continue;
          if (Lbl[ny*W + nx] > 0) and not OnLine[ny*W + nx] then
          begin
            Lbl[i] := Lbl[ny*W + nx];
            Break;
          end;
        end;
        if (Lbl[i] = 0) then
          Inc(Left);
      end;
    // Pixels touching only line pixels take their label next pass
    for i := 0 to W*H - 1 do
      if OnLine[i] and (Lbl[i] > 0) then
        OnLine[i] := False;
    Done := (Left = 0) or (Left >= Prev);
    Prev := Left;
  until Done;

  RemoveAt(Index);
  AddPieces(R, Lbl, n);
  Changed;
  Result := True;
end;

function TParticleAnalysis.SmoothParticle(Index: Integer; Sigma: Double): Boolean;
var
  Part: TParticle;
  S: TOutline;
  Outlines: TOutlines;
  Old, Comp, Stack, Seeds, Map, Sizes, CompCnt: TIntegerDynArray;
  Inside, Seen, Smoothed, Keep: TBooleanDynArray;
  Xs: array of Double;
  i, j, k, d, n, m, x, y, p, q, x0, y0, x1, y1, W, H, Cnt, Top, NComp, NSmooth: Integer;
  t: Double;

  procedure RestoreOld;
  var
    m: Integer;
  begin
    for m := 0 to n - 1 do
      FLabels[Old[m]] := Part.Id;
  end;

begin
  Result := False;
  Part := FParticles[Index];
  if (Part.AreaPx < MinPixels) then Exit;
  Seeds := PieceMap(Part, Map);
  if (Length(Seeds) = 0) or (Length(Seeds) <> Length(Part.Contours)) then Exit;
  SetLength(Sizes, Length(Seeds));
  for i := 0 to High(Map) do
    if (Map[i] > 0) then
      Inc(Sizes[Map[i] - 1]);

  // Gaussian along each contour, then the area of its pixels again; tiny pieces stay as they are
  SetLength(Outlines, Length(Seeds));
  SetLength(Smoothed, Length(Seeds));
  NSmooth := 0;
  for k := 0 to High(Seeds) do
  begin
    Outlines[k] := ResampleContour(Part.Contours[k], 1);
    if (Length(Part.Contours[k]) < 3) or (Sizes[k] < MinPixels) then Continue;
    S := GaussOutline(Outlines[k], Sigma);
    t := 0;
    for j := 1 to 3 do
    begin
      t := OutlineLength(S);
      if (t <= 0) then Break;
      S := OffsetOutline(S, (Sizes[k] - Abs(OutlineArea(S)))/t);
    end;
    if (t <= 0) then Continue;
    Outlines[k] := S;
    Smoothed[k] := True;
    Inc(NSmooth);
  end;
  if (NSmooth = 0) then Exit;

  // The old pixels of the smoothed pieces are free while they are redrawn
  W := Part.Bounds.Width;
  SetLength(Old, Length(Map));
  n := 0;
  for i := 0 to High(Map) do
    if (Map[i] > 0) and Smoothed[Map[i] - 1] then
    begin
      p := (Part.Bounds.Top + i div W)*FWidth + Part.Bounds.Left + i mod W;
      Old[n] := p;
      Inc(n);
      FLabels[p] := 0;
    end;

  x0 := FWidth;
  y0 := FHeight;
  x1 := -1;
  y1 := -1;
  for k := 0 to High(Outlines) do
    if Smoothed[k] then
      for i := 0 to High(Outlines[k]) do
      begin
        x0 := Min(x0, Floor(Outlines[k][i].X));
        x1 := Max(x1, Ceil(Outlines[k][i].X));
        y0 := Min(y0, Floor(Outlines[k][i].Y));
        y1 := Max(y1, Ceil(Outlines[k][i].Y));
      end;
  x0 := Max(0, x0);
  y0 := Max(0, y0);
  x1 := Min(FWidth - 1, x1);
  y1 := Min(FHeight - 1, y1);
  W := x1 - x0 + 1;
  H := y1 - y0 + 1;
  if (W <= 0) or (H <= 0) then
  begin
    RestoreOld;
    Exit;
  end;

  // Even-odd scanlines through pixel centres, never on other particles
  SetLength(Inside, W*H);
  for k := 0 to High(Outlines) do
  begin
    if not Smoothed[k] then Continue;
    S := Outlines[k];
    SetLength(Xs, Length(S));
    for y := y0 to y1 do
    begin
      Cnt := 0;
      for i := 0 to High(S) do
      begin
        j := (i + 1) mod Length(S);
        if ((S[i].Y <= y) and (y < S[j].Y)) or ((S[j].Y <= y) and (y < S[i].Y)) then
        begin
          Xs[Cnt] := S[i].X + (y - S[i].Y)/(S[j].Y - S[i].Y)*(S[j].X - S[i].X);
          Inc(Cnt);
        end;
      end;
      SortValues(Xs, Cnt);
      i := 0;
      while (i + 1 < Cnt) do
      begin
        for x := Max(x0, Ceil(Xs[i])) to Min(x1, Floor(Xs[i + 1])) do
          if (FLabels[y*FWidth + x] = 0) then
            Inside[(y - y0)*W + x - x0] := True;
        Inc(i, 2);
      end;
    end;
  end;

  // 8-connected pieces of the new pixels
  SetLength(Comp, W*H);
  SetLength(Stack, W*H);
  SetLength(CompCnt, 1);
  NComp := 0;
  for p := 0 to W*H - 1 do
    if Inside[p] and (Comp[p] = 0) then
    begin
      Inc(NComp);
      Comp[p] := NComp;
      Top := 0;
      Stack[0] := p;
      Cnt := 0;
      while (Top >= 0) do
      begin
        q := Stack[Top];
        Dec(Top);
        Inc(Cnt);
        for d := 0 to 7 do
        begin
          x := q mod W + DX[d];
          y := q div W + DY[d];
          if (x >= 0) and (y >= 0) and (x < W) and (y < H) and Inside[y*W + x] and (Comp[y*W + x] = 0) then
          begin
            Comp[y*W + x] := NComp;
            Inc(Top);
            Stack[Top] := y*W + x;
          end;
        end;
      end;
      SetLength(CompCnt, NComp + 1);
      CompCnt[NComp] := Cnt;
    end;

  // The largest ones, as many as pieces were smoothed
  SetLength(Keep, NComp + 1);
  Cnt := 0;
  for m := 1 to Min(NSmooth, NComp) do
  begin
    k := 0;
    for j := 1 to NComp do
      if not Keep[j] and ((k = 0) or (CompCnt[j] > CompCnt[k])) then
        k := j;
    if (CompCnt[k] < MinPixels) then Break;
    Keep[k] := True;
    Inc(Cnt);
  end;
  if (Cnt = 0) then
  begin
    RestoreOld;
    Exit;
  end;

  // Holes are what the border cannot reach with 4-connected steps
  SetLength(Seen, W*H);
  Top := -1;
  for p := 0 to W*H - 1 do
    if ((p mod W = 0) or (p mod W = W - 1) or (p div W = 0) or (p div W = H - 1)) and
       not Keep[Comp[p]] then
    begin
      Seen[p] := True;
      Inc(Top);
      Stack[Top] := p;
    end;
  while (Top >= 0) do
  begin
    q := Stack[Top];
    Dec(Top);
    for d := 0 to 3 do
    begin
      x := q mod W + DX[2*d];
      y := q div W + DY[2*d];
      if (x >= 0) and (y >= 0) and (x < W) and (y < H) and not Seen[y*W + x] and
         not Keep[Comp[y*W + x]] then
      begin
        Seen[y*W + x] := True;
        Inc(Top);
        Stack[Top] := y*W + x;
      end;
    end;
  end;

  // Pieces that were not smoothed keep their pixels inside the old bounds
  if (NSmooth = Length(Seeds)) then
    Part.Bounds := TRect.Create(FWidth, FHeight, 0, 0);
  for p := 0 to W*H - 1 do
  begin
    x := x0 + p mod W;
    y := y0 + p div W;
    if Keep[Comp[p]] or (not Seen[p] and (FLabels[y*FWidth + x] = 0)) then
    begin
      FLabels[y*FWidth + x] := Part.Id;
      Part.Bounds.Left := Min(Part.Bounds.Left, x);
      Part.Bounds.Top := Min(Part.Bounds.Top, y);
      Part.Bounds.Right := Max(Part.Bounds.Right, x + 1);
      Part.Bounds.Bottom := Max(Part.Bounds.Bottom, y + 1);
    end;
  end;
  Part.Outlines := Outlines;
  Measure(Part);
  FParticles[Index] := Part;
  Result := True;
end;

function TParticleAnalysis.SmoothOutlines(const Ids: array of Integer; Sigma: Double): Integer;
var
  i, k: Integer;
begin
  Result := 0;
  if not Ready or (Sigma <= 0) then Exit;
  for i := 0 to High(Ids) do
  begin
    k := IndexOf(Ids[i]);
    if (k >= 0) and SmoothParticle(k, Sigma) then
      Inc(Result);
  end;
  if (Result > 0) then
    Changed;
end;

function TParticleAnalysis.Snapshot: TParticleArray;
begin
  // Outlines are never edited in place, so sharing them is safe
  Result := Copy(FParticles);
end;

procedure TParticleAnalysis.Restore(const Data: TParticleArray);
begin
  FParticles := Copy(Data);
  Rebuild;
  ApplyRanges;
end;

function TParticleAnalysis.InRanges(const Part: TParticle): Boolean;
begin
  // An undefined aspect ratio (one pixel wide) is never out of range
  Result := (Part.EqDiameter >= FParams.MinDiameter) and
    ((FParams.MaxDiameter <= 0) or (Part.EqDiameter <= FParams.MaxDiameter)) and
    ((Part.Aspect <= 0) or ((Part.Aspect >= FParams.MinAspect) and
     ((FParams.MaxAspect <= 0) or (Part.Aspect <= FParams.MaxAspect))));
end;

function TParticleAnalysis.QuantityOf(const Part: TParticle; Quantity: TParticleQuantity): Double;
begin
  if (Quantity = pqAspect) then
    Result := Part.Aspect
  else
    Result := Part.EqDiameter;
end;

procedure TParticleAnalysis.ApplyRanges;
var
  i: Integer;
begin
  for i := 0 to High(FParticles) do
    FParticles[i].Counted := InRanges(FParticles[i]);
  Changed;
end;

function TParticleAnalysis.ExcludedIds: TIntegerDynArray;
var
  i, n: Integer;
begin
  SetLength(Result, Count);
  n := 0;
  for i := 0 to Count - 1 do
    if not FParticles[i].Counted then
    begin
      Result[n] := FParticles[i].Id;
      Inc(n);
    end;
  SetLength(Result, n);
end;

function TParticleAnalysis.Stats(Quantity: TParticleQuantity = pqDiameter): TParticleStats;
var
  i, j, n: Integer;
  v: TDoubleDynArray;
  s, s2: Double;
begin
  // Only counted particles; aspect ratios also need a defined value
  Result := Default(TParticleStats);
  SetLength(v, Count);
  n := 0;
  s := 0;
  s2 := 0;
  for i := 0 to Count - 1 do
    if FParticles[i].Counted and ((Quantity <> pqAspect) or (FParticles[i].Aspect > 0)) then
    begin
      v[n] := QuantityOf(FParticles[i], Quantity);
      s := s + v[n];
      s2 := s2 + Sqr(v[n]);
      Inc(n);
    end;
  Result.Count := n;
  if (n = 0) then Exit;
  Result.Mean := s/n;
  if (n > 1) then
    Result.SD := Sqrt(Max(0, (s2 - n*Sqr(Result.Mean))/(n - 1)));
  // Insertion sort is enough for the median of a few thousand values
  for i := 1 to n - 1 do
  begin
    s := v[i];
    j := i - 1;
    while (j >= 0) and (v[j] > s) do
    begin
      v[j + 1] := v[j];
      Dec(j);
    end;
    v[j + 1] := s;
  end;
  Result.MinValue := v[0];
  Result.MaxValue := v[n - 1];
  if (n mod 2 = 1) then
    Result.Median := v[n div 2]
  else
    Result.Median := (v[n div 2 - 1] + v[n div 2])/2;
end;

procedure TParticleAnalysis.Histogram(Quantity: TParticleQuantity; Bins: Integer; out Edges, Counts: TDoubleDynArray);
var
  i, k: Integer;
  St: TParticleStats;
  Width: Double;
begin
  Bins := Max(Bins, 1);
  SetLength(Edges, Bins + 1);
  SetLength(Counts, Bins);
  St := Stats(Quantity);
  if (St.Count = 0) then Exit;
  Width := (St.MaxValue - St.MinValue)/Bins;
  if (Width <= 0) then Width := 1;
  for i := 0 to Bins do
    Edges[i] := St.MinValue + i*Width;
  for i := 0 to Count - 1 do
    if FParticles[i].Counted and ((Quantity <> pqAspect) or (FParticles[i].Aspect > 0)) then
    begin
      k := EnsureRange(Trunc((QuantityOf(FParticles[i], Quantity) - St.MinValue)/Width), 0, Bins - 1);
      Counts[k] := Counts[k] + 1;
    end;
end;

procedure TParticleAnalysis.SaveCSV(const FileName: String; Scale: TMapScale);
var
  i: Integer;
  U: String;
  Lines: TStringList;
begin
  U := Scale.Units;
  Lines := TStringList.Create;
  try
    Lines.Add(Format('id,x_%s,y_%s,area_px,area_%s,eq_diameter_%s,perimeter_%s,' +
      'feret_max_%s,feret_min_%s,aspect,circularity,counted', [U, U, Scale.AreaUnits, U, U, U, U]));
    for i := 0 to Count - 1 do
      with FParticles[i] do
        Lines.Add(Format('%d,%s,%s,%d,%s,%s,%s,%s,%s,%s,%s,%d',
          [Id, XMLFloat(CentroidMap.X), XMLFloat(CentroidMap.Y), AreaPx, XMLFloat(Area),
           XMLFloat(EqDiameter), XMLFloat(Perimeter), XMLFloat(FeretMax),
           XMLFloat(FeretMin), XMLFloat(Aspect), XMLFloat(Circularity), Ord(Counted)]));
    Lines.SaveToFile(FileName);
  finally
    Lines.Free;
  end;
end;

function ChainCode(ADX, ADY: Integer): Integer;
var
  d: Integer;
begin
  Result := 0;
  for d := 0 to 7 do
    if (DX[d] = ADX) and (DY[d] = ADY) then
      Exit(d);
end;

function TParticleAnalysis.ExportToXML(Doc: TXMLDocument; const AName: String = 'particles'): TDOMNode;
var
  i, k: Integer;
  Item, Piece: TDOMElement;
  P: TParticle;

  procedure SetContour(E: TDOMElement; const C: TContour);
  var
    j: Integer;
    Chain: String;
  begin
    Chain := '';
    SetLength(Chain, High(C));
    for j := 1 to High(C) do
      Chain[j] := Chr(Ord('0') + ChainCode(C[j].X - C[j - 1].X, C[j].Y - C[j - 1].Y));
    E.SetAttribute('X', UTF8Decode(IntToStr(C[0].X)));
    E.SetAttribute('Y', UTF8Decode(IntToStr(C[0].Y)));
    E.SetAttribute('Chain', UTF8Decode(Chain));
  end;

begin
  Result := Doc.CreateElement(UTF8Decode(AName));
  with TDOMElement(Result) do
  begin
    // AutoThreshold is kept for older versions
    SetAttribute('AutoThreshold', UTF8Decode(BoolToStr(FParams.ThresholdMethod <> tmManual, True)));
    SetAttribute('ThresholdMethod', UTF8Decode(MethodNames[FParams.ThresholdMethod]));
    SetAttribute('Threshold', UTF8Decode(XMLFloat(FParams.Threshold)));
    SetAttribute('DarkObjects', UTF8Decode(BoolToStr(FParams.DarkObjects, True)));
    SetAttribute('Smoothing', UTF8Decode(XMLFloat(FParams.Smoothing)));
    SetAttribute('OpenRadius', UTF8Decode(IntToStr(FParams.OpenRadius)));
    SetAttribute('CloseRadius', UTF8Decode(IntToStr(FParams.CloseRadius)));
    SetAttribute('FillHoles', UTF8Decode(BoolToStr(FParams.FillHoles, True)));
    SetAttribute('SplitTouching', UTF8Decode(BoolToStr(FParams.SplitTouching, True)));
    SetAttribute('SplitDepth', UTF8Decode(XMLFloat(FParams.SplitDepth)));
    // MinAreaMap is kept for older versions
    SetAttribute('MinAreaMap', UTF8Decode(XMLFloat(Pi*Sqr(FParams.MinDiameter/2))));
    SetAttribute('MinDiameter', UTF8Decode(XMLFloat(FParams.MinDiameter)));
    SetAttribute('MaxDiameter', UTF8Decode(XMLFloat(FParams.MaxDiameter)));
    SetAttribute('MinAspect', UTF8Decode(XMLFloat(FParams.MinAspect)));
    SetAttribute('MaxAspect', UTF8Decode(XMLFloat(FParams.MaxAspect)));
    SetAttribute('ExcludeEdges', UTF8Decode(BoolToStr(FParams.ExcludeEdges, True)));
    SetAttribute('OutlineSmoothing', UTF8Decode(XMLFloat(FParams.OutlineSmoothing)));
    SetAttribute('ColourTolerance', UTF8Decode(IntToStr(FParams.ColourTolerance)));
    SetAttribute('BorderGrowth', UTF8Decode(IntToStr(FParams.BorderGrowth)));
    SetAttribute('ColorClick', UTF8Decode(BoolToStr(FParams.ColorClick, True)));
    SetAttribute('Left', UTF8Decode(IntToStr(FRegion.Left)));
    SetAttribute('Top', UTF8Decode(IntToStr(FRegion.Top)));
    SetAttribute('Right', UTF8Decode(IntToStr(FRegion.Right)));
    SetAttribute('Bottom', UTF8Decode(IntToStr(FRegion.Bottom)));
  end;

  // Outlines as a start pixel and a chain code; further pieces as child elements
  for i := 0 to High(FParticles) do
  begin
    P := FParticles[i];
    if (Length(P.Contours) = 0) then Continue;
    Item := Doc.CreateElement('particle');
    Item.SetAttribute('Id', UTF8Decode(IntToStr(P.Id)));
    SetContour(Item, P.Contours[0]);
    if (Length(P.Outlines) > 0) and (Length(P.Outlines[0]) > 2) then
      Item.SetAttribute('Outline', UTF8Decode(OutlineToStr(P.Outlines[0])));
    for k := 1 to High(P.Contours) do
    begin
      Piece := Doc.CreateElement('piece');
      SetContour(Piece, P.Contours[k]);
      Item.AppendChild(Piece);
    end;
    for k := 1 to High(P.Outlines) do
      if (Length(P.Outlines[k]) > 2) then
      begin
        Piece := Doc.CreateElement('outline');
        Piece.SetAttribute('Points', UTF8Decode(OutlineToStr(P.Outlines[k])));
        Item.AppendChild(Piece);
      end;
    Result.AppendChild(Item);
  end;
end;

procedure TParticleAnalysis.ImportFromXML(Node: TDOMNode);
var
  n: Integer;
  Child, Sub: TDOMNode;
  S: String;
  P: TParticle;
  m: TThresholdMethod;

  function ReadBool(const AName: String; Def: Boolean): Boolean;
  begin
    Result := SameText(GetXMLAttr(Node, AName, BoolToStr(Def, True)), 'True');
  end;

  function ReadContour(E: TDOMNode): TContour;
  var
    k, d: Integer;
    Chain: String;
  begin
    Chain := GetXMLAttr(E, 'Chain');
    SetLength(Result, Length(Chain) + 1);
    Result[0] := Point(StrToIntDef(GetXMLAttr(E, 'X'), 0), StrToIntDef(GetXMLAttr(E, 'Y'), 0));
    for k := 1 to Length(Chain) do
    begin
      d := Ord(Chain[k]) - Ord('0');
      if (d < 0) or (d > 7) then
        d := 0;
      Result[k] := Point(Result[k - 1].X + DX[d], Result[k - 1].Y + DY[d]);
    end;
  end;

begin
  SetLength(FParticles, 0);
  // Projects without ThresholdMethod only know Otsu or manual
  if ReadBool('AutoThreshold', True) then
    FParams.ThresholdMethod := tmOtsu
  else
    FParams.ThresholdMethod := tmManual;
  S := GetXMLAttr(Node, 'ThresholdMethod');
  for m := Low(TThresholdMethod) to High(TThresholdMethod) do
    if SameText(S, MethodNames[m]) then
      FParams.ThresholdMethod := m;
  FParams.Threshold := GetXMLFloat(Node, 'Threshold', 128);
  FParams.DarkObjects := ReadBool('DarkObjects', True);
  FParams.Smoothing := GetXMLFloat(Node, 'Smoothing', 1);
  FParams.OpenRadius := StrToIntDef(GetXMLAttr(Node, 'OpenRadius'), 0);
  FParams.CloseRadius := StrToIntDef(GetXMLAttr(Node, 'CloseRadius'), 0);
  FParams.FillHoles := ReadBool('FillHoles', True);
  FParams.SplitTouching := ReadBool('SplitTouching', True);
  FParams.SplitDepth := GetXMLFloat(Node, 'SplitDepth', 2);
  // Older projects only have a minimum area
  FParams.MinDiameter := GetXMLFloat(Node, 'MinDiameter', 2*Sqrt(Max(0, GetXMLFloat(Node, 'MinAreaMap', 0))/Pi));
  FParams.MaxDiameter := GetXMLFloat(Node, 'MaxDiameter', 0);
  FParams.MinAspect := GetXMLFloat(Node, 'MinAspect', 1);
  FParams.MaxAspect := GetXMLFloat(Node, 'MaxAspect', 0);
  FParams.ExcludeEdges := ReadBool('ExcludeEdges', True);
  FParams.OutlineSmoothing := GetXMLFloat(Node, 'OutlineSmoothing', 2);
  FParams.ColourTolerance := StrToIntDef(GetXMLAttr(Node, 'ColourTolerance'), 32);
  FParams.BorderGrowth := StrToIntDef(GetXMLAttr(Node, 'BorderGrowth'), 1);
  FParams.ColorClick := ReadBool('ColorClick', False);
  FRegion := TRect.Create(StrToIntDef(GetXMLAttr(Node, 'Left'), 0),
                          StrToIntDef(GetXMLAttr(Node, 'Top'), 0),
                          StrToIntDef(GetXMLAttr(Node, 'Right'), 0),
                          StrToIntDef(GetXMLAttr(Node, 'Bottom'), 0));

  // Outlines only; pixels and measurements come back with the image
  n := 0;
  Child := Node.FirstChild;
  while Assigned(Child) do
  begin
    if (Child.CompareName('particle') = 0) then
    begin
      P := Default(TParticle);
      Inc(n);
      P.Id := StrToIntDef(GetXMLAttr(Child, 'Id'), n);
      SetLength(P.Contours, 1);
      P.Contours[0] := ReadContour(Child);
      S := GetXMLAttr(Child, 'Outline');
      if (S <> '') then
      begin
        SetLength(P.Outlines, 1);
        P.Outlines[0] := StrToOutline(S);
      end;
      // Further pieces of areas
      Sub := Child.FirstChild;
      while Assigned(Sub) do
      begin
        if (Sub.CompareName('piece') = 0) then
        begin
          SetLength(P.Contours, Length(P.Contours) + 1);
          P.Contours[High(P.Contours)] := ReadContour(Sub);
        end
        else if (Sub.CompareName('outline') = 0) then
        begin
          SetLength(P.Outlines, Length(P.Outlines) + 1);
          P.Outlines[High(P.Outlines)] := StrToOutline(GetXMLAttr(Sub, 'Points'));
        end;
        Sub := Sub.NextSibling;
      end;
      SetLength(FParticles, Length(FParticles) + 1);
      FParticles[High(FParticles)] := P;
    end;
    Child := Child.NextSibling;
  end;
  if Ready then
  begin
    Rebuild;
    Remeasure;
  end;
  Changed;
end;

end.
