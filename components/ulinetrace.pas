unit uLineTrace;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, Types, uCoordinates;

type
  TTraceParams = record
    // Mean channel difference, as in the plot colour tools
    Tolerance: Integer;
    // Wider patches of the colour (lakes, sea) are left out
    MaxWidth: Integer;
    // Interruptions bridged along the line (px)
    MaxGap: Integer;
    // Gaussian along the path (px)
    Smoothing: Double;
  end;

  TTracePoints = array of TCurvePoint;

// Centre line of a line of one colour from Start to Stop, or the longest branch from Start
function TraceLine(const RGB: array of LongWord; W, H: Integer; Start, Stop: TPoint;
  HasStop: Boolean; const Params: TTraceParams; out Points: TTracePoints): Boolean;

implementation

const
  // 8 neighbours, clockwise with y down: E, SE, S, SW, W, NW, N, NE
  NX: array [0..7] of Integer = (1, 1, 0, -1, -1, -1, 0, 1);
  NY: array [0..7] of Integer = (0, 1, 1, 1, 0, -1, -1, -1);
  // How far a click may be from the line (px)
  SnapRadius = 6;

type
  TBoolArray = array of Boolean;

function ChannelSum(c: LongWord): Integer;
begin
  Result := Integer(c and $FF) + Integer((c shr 8) and $FF) + Integer((c shr 16) and $FF);
end;

function ColourDistance(a, b: LongWord): Integer;
begin
  Result := Abs(Integer(a and $FF) - Integer(b and $FF)) +
    Abs(Integer((a shr 8) and $FF) - Integer((b shr 8) and $FF)) +
    Abs(Integer((a shr 16) and $FF) - Integer((b shr 16) and $FF));
end;

// Line colour: the pixel next to the click that differs most from the surroundings
function PickColour(const RGB: array of LongWord; W, H: Integer; var P: TPoint): LongWord;
var
  x, y, i, k, Best, d, x0, y0, x1, y1: Integer;
  R, G, B: array of Integer;
  Med: LongWord;

  function Median(var A: array of Integer): Integer;
  var
    i, j, t: Integer;
  begin
    for i := 1 to High(A) do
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
    Result := A[Length(A) div 2];
  end;

begin
  // Surroundings: the border of a 9x9 window, mostly background for a thin line
  x0 := Max(0, P.X - 4);
  y0 := Max(0, P.Y - 4);
  x1 := Min(W - 1, P.X + 4);
  y1 := Min(H - 1, P.Y + 4);
  SetLength(R, 0);
  SetLength(G, 0);
  SetLength(B, 0);
  for y := y0 to y1 do
    for x := x0 to x1 do
      if (x = x0) or (x = x1) or (y = y0) or (y = y1) then
      begin
        k := Length(R);
        SetLength(R, k + 1);
        SetLength(G, k + 1);
        SetLength(B, k + 1);
        R[k] := RGB[y*W + x] and $FF;
        G[k] := (RGB[y*W + x] shr 8) and $FF;
        B[k] := (RGB[y*W + x] shr 16) and $FF;
      end;
  Med := LongWord(Median(R)) + (LongWord(Median(G)) shl 8) + (LongWord(Median(B)) shl 16);
  Best := -1;
  Result := RGB[P.Y*W + P.X];
  for y := Max(0, P.Y - 1) to Min(H - 1, P.Y + 1) do
    for x := Max(0, P.X - 1) to Min(W - 1, P.X + 1) do
    begin
      i := y*W + x;
      d := ColourDistance(RGB[i], Med);
      if (d > Best) then
      begin
        Best := d;
        Result := RGB[i];
      end;
    end;
end;

// Square erosion (all set) or dilation (any set) of radius R, separable with running counts
procedure BoxFilter(var M: TBoolArray; W, H, R: Integer; Erode: Boolean);
var
  x, y, i, n, Cnt, Size: Integer;
  Tmp: TBoolArray;
  Line: array of Boolean;
begin
  if (R <= 0) then Exit;
  SetLength(Tmp, W*H);
  // Rows
  for y := 0 to H - 1 do
  begin
    Cnt := 0;
    for i := 0 to Min(W - 1, R - 1) do
      if M[y*W + i] then
        Inc(Cnt);
    for x := 0 to W - 1 do
    begin
      if (x + R < W) and M[y*W + x + R] then
        Inc(Cnt);
      if (x - R - 1 >= 0) and M[y*W + x - R - 1] then
        Dec(Cnt);
      Size := Min(W - 1, x + R) - Max(0, x - R) + 1;
      if Erode then
        Tmp[y*W + x] := (Cnt = Size)
      else
        Tmp[y*W + x] := (Cnt > 0);
    end;
  end;
  // Columns
  SetLength(Line, H);
  for x := 0 to W - 1 do
  begin
    for y := 0 to H - 1 do
      Line[y] := Tmp[y*W + x];
    Cnt := 0;
    for i := 0 to Min(H - 1, R - 1) do
      if Line[i] then
        Inc(Cnt);
    for y := 0 to H - 1 do
    begin
      if (y + R < H) and Line[y + R] then
        Inc(Cnt);
      if (y - R - 1 >= 0) and Line[y - R - 1] then
        Dec(Cnt);
      n := Min(H - 1, y + R) - Max(0, y - R) + 1;
      if Erode then
        M[y*W + x] := (Cnt = n)
      else
        M[y*W + x] := (Cnt > 0);
    end;
  end;
end;

// Zhang-Suen thinning to a one pixel wide skeleton
procedure Thin(var M: TBoolArray; W, H: Integer);
var
  x, y, k, Pass, B, A: Integer;
  Changed: Boolean;
  P: array [0..7] of Boolean;
  Del: array of Integer;
  n: Integer;

  function Px(xx, yy: Integer): Boolean;
  begin
    Result := (xx >= 0) and (yy >= 0) and (xx < W) and (yy < H) and M[yy*W + xx];
  end;

begin
  SetLength(Del, 0);
  repeat
    Changed := False;
    for Pass := 0 to 1 do
    begin
      n := 0;
      for y := 0 to H - 1 do
        for x := 0 to W - 1 do
        begin
          if not M[y*W + x] then Continue;
          // P2..P9 clockwise from north
          P[0] := Px(x, y - 1);
          P[1] := Px(x + 1, y - 1);
          P[2] := Px(x + 1, y);
          P[3] := Px(x + 1, y + 1);
          P[4] := Px(x, y + 1);
          P[5] := Px(x - 1, y + 1);
          P[6] := Px(x - 1, y);
          P[7] := Px(x - 1, y - 1);
          B := 0;
          A := 0;
          for k := 0 to 7 do
          begin
            if P[k] then
              Inc(B);
            if (not P[k]) and P[(k + 1) mod 8] then
              Inc(A);
          end;
          if (B < 2) or (B > 6) or (A <> 1) then Continue;
          if (Pass = 0) then
          begin
            if (P[0] and P[2] and P[4]) or (P[2] and P[4] and P[6]) then Continue;
          end
          else
          begin
            if (P[0] and P[2] and P[6]) or (P[0] and P[4] and P[6]) then Continue;
          end;
          if (n >= Length(Del)) then
            SetLength(Del, 2*n + 1024);
          Del[n] := y*W + x;
          Inc(n);
        end;
      for k := 0 to n - 1 do
        M[Del[k]] := False;
      if (n > 0) then
        Changed := True;
    end;
  until not Changed;
end;

function Neighbours(const M: TBoolArray; W, H, p: Integer): Integer;
var
  k, x, y: Integer;
begin
  Result := 0;
  for k := 0 to 7 do
  begin
    x := p mod W + NX[k];
    y := p div W + NY[k];
    if (x >= 0) and (y >= 0) and (x < W) and (y < H) and M[y*W + x] then
      Inc(Result);
  end;
end;

// Nearest set pixel within the snap radius, -1 if none
function NearestSet(const M: TBoolArray; W, H: Integer; P: TPoint): Integer;
var
  x, y, d, Best: Integer;
begin
  Result := -1;
  Best := MaxInt;
  for y := Max(0, P.Y - SnapRadius) to Min(H - 1, P.Y + SnapRadius) do
    for x := Max(0, P.X - SnapRadius) to Min(W - 1, P.X + SnapRadius) do
      if M[y*W + x] then
      begin
        d := Sqr(x - P.X) + Sqr(y - P.Y);
        if (d < Best) then
        begin
          Best := d;
          Result := y*W + x;
        end;
      end;
end;

// Gaussian smoothing of an open polyline, ends kept
function SmoothPath(const P: TTracePoints; Sigma: Double): TTracePoints;
var
  i, j, n, r: Integer;
  w, Sum: Double;
  Q: TCurvePoint;
begin
  n := Length(P);
  Result := Copy(P);
  if (Sigma <= 0) or (n < 3) then Exit;
  r := Ceil(3*Sigma);
  for i := 1 to n - 2 do
  begin
    Q := TCurvePoint.Create(0, 0);
    Sum := 0;
    for j := Max(0, i - r) to Min(n - 1, i + r) do
    begin
      w := Exp(-0.5*Sqr((j - i)/Sigma));
      Q := Q + w*P[j];
      Sum := Sum + w;
    end;
    Result[i] := Q/Sum;
  end;
end;

// Points one pixel apart along the path
function Resample(const P: TTracePoints): TTracePoints;
var
  i, k, n: Integer;
  Total, t, s, Seg: Double;
begin
  Total := 0;
  for i := 1 to High(P) do
    Total := Total + P[i].DistanceTo(P[i - 1]);
  n := Max(2, Round(Total) + 1);
  SetLength(Result, n);
  i := 1;
  s := 0;
  Seg := P[1].DistanceTo(P[0]);
  for k := 0 to n - 1 do
  begin
    t := k*Total/(n - 1);
    while (s + Seg < t) and (i < High(P)) do
    begin
      s := s + Seg;
      Inc(i);
      Seg := P[i].DistanceTo(P[i - 1]);
    end;
    if (Seg > 0) then
      Result[k] := P[i - 1] + (Min(1, (t - s)/Seg))*(P[i] - P[i - 1])
    else
      Result[k] := P[i];
  end;
end;

// Douglas-Peucker simplification
function Simplify(const P: TTracePoints; Eps: Double): TTracePoints;
var
  Keep: array of Boolean;
  StackA, StackB: array of Integer;
  Top, a, b, i, Best, n: Integer;
  d, dBest, L: Double;
  E: TCurvePoint;
begin
  n := Length(P);
  if (n < 3) then
    Exit(Copy(P));
  SetLength(Keep, n);
  Keep[0] := True;
  Keep[n - 1] := True;
  SetLength(StackA, n);
  SetLength(StackB, n);
  StackA[0] := 0;
  StackB[0] := n - 1;
  Top := 0;
  while (Top >= 0) do
  begin
    a := StackA[Top];
    b := StackB[Top];
    Dec(Top);
    if (b <= a + 1) then Continue;
    E := P[b] - P[a];
    L := Hypot(E.X, E.Y);
    dBest := -1;
    Best := a;
    for i := a + 1 to b - 1 do
    begin
      if (L > 0) then
        d := Abs(E.X*(P[i].Y - P[a].Y) - E.Y*(P[i].X - P[a].X))/L
      else
        d := P[i].DistanceTo(P[a]);
      if (d > dBest) then
      begin
        dBest := d;
        Best := i;
      end;
    end;
    if (dBest > Eps) then
    begin
      Keep[Best] := True;
      Inc(Top);
      StackA[Top] := a;
      StackB[Top] := Best;
      Inc(Top);
      StackA[Top] := Best;
      StackB[Top] := b;
    end;
  end;
  SetLength(Result, 0);
  for i := 0 to n - 1 do
    if Keep[i] then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := P[i];
    end;
end;

function TraceLine(const RGB: array of LongWord; W, H: Integer; Start, Stop: TPoint;
  HasStop: Boolean; const Params: TTraceParams; out Points: TTracePoints): Boolean;
var
  M, Wide: TBoolArray;
  Colour: LongWord;
  i, k, x, y, p, q, r, n, Tol3, Src, Dst, Top, Cnt, Best, Gap: Integer;
  Dist: array of Single;
  Prev, Stamp: TIntegerDynArray;
  LTo, LNext, LinkHead: TIntegerDynArray;
  LW: array of Single;
  NL: Integer;
  HeapN: TIntegerDynArray;
  HeapD: array of Single;
  HeapSize: Integer;
  d, nd: Single;
  Path: TIntegerDynArray;
  Raw: TTracePoints;
  Near: TIntegerDynArray;
  dBest: Integer;

  procedure Push(Node: Integer; Value: Single);
  var
    c, pa: Integer;
  begin
    if (HeapSize >= Length(HeapN)) then
    begin
      SetLength(HeapN, 2*HeapSize + 1024);
      SetLength(HeapD, 2*HeapSize + 1024);
    end;
    c := HeapSize;
    Inc(HeapSize);
    while (c > 0) do
    begin
      pa := (c - 1) div 2;
      if (HeapD[pa] <= Value) then Break;
      HeapN[c] := HeapN[pa];
      HeapD[c] := HeapD[pa];
      c := pa;
    end;
    HeapN[c] := Node;
    HeapD[c] := Value;
  end;

  procedure Pop(out Node: Integer; out Value: Single);
  var
    c, ch: Integer;
    LastN: Integer;
    LastD: Single;
  begin
    Node := HeapN[0];
    Value := HeapD[0];
    Dec(HeapSize);
    LastN := HeapN[HeapSize];
    LastD := HeapD[HeapSize];
    c := 0;
    while True do
    begin
      ch := 2*c + 1;
      if (ch >= HeapSize) then Break;
      if (ch + 1 < HeapSize) and (HeapD[ch + 1] < HeapD[ch]) then
        Inc(ch);
      if (HeapD[ch] >= LastD) then Break;
      HeapN[c] := HeapN[ch];
      HeapD[c] := HeapD[ch];
      c := ch;
    end;
    HeapN[c] := LastN;
    HeapD[c] := LastD;
  end;

  procedure AddLink(a, b: Integer; Len: Single);
  begin
    if (NL >= Length(LTo)) then
    begin
      SetLength(LTo, 2*NL + 64);
      SetLength(LNext, 2*NL + 64);
      SetLength(LW, 2*NL + 64);
    end;
    LTo[NL] := b;
    LW[NL] := Len;
    LNext[NL] := LinkHead[a];
    LinkHead[a] := NL;
    Inc(NL);
  end;

  procedure Relax(u, v: Integer; Len: Single);
  begin
    nd := d + Len;
    if (nd < Dist[v]) then
    begin
      Dist[v] := nd;
      Prev[v] := u;
      Push(v, nd);
    end;
  end;

begin
  Result := False;
  SetLength(Points, 0);
  if (W <= 0) or (H <= 0) or (Length(RGB) <> W*H) then Exit;
  if (Start.X < 0) or (Start.Y < 0) or (Start.X >= W) or (Start.Y >= H) then Exit;

  // Pixels of the line colour
  Colour := PickColour(RGB, W, H, Start);
  Tol3 := 3*Params.Tolerance;
  SetLength(M, W*H);
  for i := 0 to W*H - 1 do
    M[i] := ColourDistance(RGB[i], Colour) <= Tol3;

  // Patches wider than the line are removed
  r := (Params.MaxWidth + 1) div 2;
  if (r > 0) then
  begin
    Wide := Copy(M);
    BoxFilter(Wide, W, H, r, True);
    BoxFilter(Wide, W, H, r + 1, False);
    for i := 0 to W*H - 1 do
      if Wide[i] then
        M[i] := False;
    SetLength(Wide, 0);
  end;

  Thin(M, W, H);
  Src := NearestSet(M, W, H, Start);
  if (Src < 0) then Exit;
  Dst := -1;
  if HasStop then
  begin
    Dst := NearestSet(M, W, H, Stop);
    if (Dst < 0) then Exit;
  end;

  SetLength(Dist, W*H);
  SetLength(Prev, W*H);
  for i := 0 to W*H - 1 do
  begin
    Dist[i] := Infinity;
    Prev[i] := -1;
  end;

  // Gaps: each loose end joins the nearest line pixel that is not just behind it
  NL := 0;
  SetLength(LinkHead, W*H);
  for i := 0 to W*H - 1 do
    LinkHead[i] := -1;
  Gap := Params.MaxGap;
  if (Gap > 0) then
  begin
    SetLength(Stamp, W*H);
    SetLength(Near, 0);
    for p := 0 to W*H - 1 do
    begin
      if not M[p] or (Neighbours(M, W, H, p) > 1) then Continue;
      // Pixels within 2*Gap steps along the line from this end
      SetLength(Near, 1);
      Near[0] := p;
      Stamp[p] := p + 1;
      i := 0;
      Cnt := 1;
      for k := 1 to 2*Gap do
      begin
        n := Cnt;
        while (i < n) do
        begin
          for y := 0 to 7 do
          begin
            x := Near[i] mod W + NX[y];
            q := Near[i] div W + NY[y];
            if (x < 0) or (q < 0) or (x >= W) or (q >= H) then Continue;
            if not M[q*W + x] or (Stamp[q*W + x] = p + 1) then Continue;
            Stamp[q*W + x] := p + 1;
            SetLength(Near, Cnt + 1);
            Near[Cnt] := q*W + x;
            Inc(Cnt);
          end;
          Inc(i);
        end;
      end;
      Best := -1;
      dBest := MaxInt;
      for y := Max(0, p div W - Gap) to Min(H - 1, p div W + Gap) do
        for x := Max(0, p mod W - Gap) to Min(W - 1, p mod W + Gap) do
        begin
          q := y*W + x;
          if not M[q] or (Stamp[q] = p + 1) then Continue;
          k := Sqr(x - p mod W) + Sqr(y - p div W);
          if (k <= Sqr(Gap)) and (k < dBest) then
          begin
            dBest := k;
            Best := q;
          end;
        end;
      if (Best >= 0) then
      begin
        AddLink(p, Best, Sqrt(dBest));
        AddLink(Best, p, Sqrt(dBest));
      end;
    end;
    SetLength(Stamp, 0);
  end;

  // Shortest path along the skeleton (Dijkstra)
  HeapSize := 0;
  SetLength(HeapN, 1024);
  SetLength(HeapD, 1024);
  Dist[Src] := 0;
  Push(Src, 0);
  while (HeapSize > 0) do
  begin
    Pop(p, d);
    if (d > Dist[p]) then Continue;
    if (p = Dst) then Break;
    for k := 0 to 7 do
    begin
      x := p mod W + NX[k];
      y := p div W + NY[k];
      if (x < 0) or (y < 0) or (x >= W) or (y >= H) or not M[y*W + x] then Continue;
      if (NX[k] <> 0) and (NY[k] <> 0) then
        Relax(p, y*W + x, Sqrt(2))
      else
        Relax(p, y*W + x, 1);
    end;
    i := LinkHead[p];
    while (i >= 0) do
    begin
      Relax(p, LTo[i], LW[i]);
      i := LNext[i];
    end;
  end;

  // Without an end, the farthest point reached
  if not HasStop then
  begin
    nd := -1;
    for i := 0 to W*H - 1 do
      if (Dist[i] < Infinity) and (Dist[i] > nd) then
      begin
        nd := Dist[i];
        Dst := i;
      end;
  end;
  if (Dst < 0) or (Dist[Dst] = Infinity) or (Dst = Src) then Exit;

  // Path back to the start, at pixel centres
  SetLength(Path, 0);
  p := Dst;
  while (p >= 0) do
  begin
    SetLength(Path, Length(Path) + 1);
    Path[High(Path)] := p;
    p := Prev[p];
  end;
  n := Length(Path);
  SetLength(Raw, n);
  for i := 0 to n - 1 do
    Raw[i] := TCurvePoint.Create(Path[n - 1 - i] mod W + 0.5, Path[n - 1 - i] div W + 0.5);
  if (n < 2) then Exit;

  Points := Simplify(SmoothPath(Resample(Raw), Params.Smoothing), 0.3);
  Result := Length(Points) >= 2;
end;

end.
