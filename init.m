(** User initialization file **)

RowReduceWithSteps[m_] := 
  Module[{A = m, rows, cols, r = 1, c = 1, pivotRow, 
    factor}, {rows, cols} = Dimensions[A];
   Print["Initial matrix:"];
   Print[MatrixForm[A]];
   While[r <= rows && c <= cols,(*find pivot*)
    pivotRow = SelectFirst[Range[r, rows], A[[#, c]] != 0 &, None];
    If[pivotRow === None, c++;
     Continue[];];
    (*swap rows*)
    If[pivotRow != r, A[[{r, pivotRow}]] = A[[{pivotRow, r}]];
     Print["R", r, " \[LeftRightArrow] R", pivotRow];
     Print[MatrixForm[A]];];
    (*normalize pivot*)
    factor = A[[r, c]];
    If[factor =!= 1, A[[r]] = Simplify[A[[r]]/factor];
     Print["R", r, " \[RightArrow] (1/", factor, ") R", r];
     Print[MatrixForm[A]];];
    (*eliminate other rows*)
    Do[If[i != r && A[[i, c]] != 0, factor = A[[i, c]];
      A[[i]] = Simplify[A[[i]] - factor A[[r]]];
      Print["R", i, " \[RightArrow] R", i, " - (", factor, ") R", r];
      Print[MatrixForm[A]];], {i, 1, rows}];
    r++;
    c++;];
   Print["Final RREF:"];
   Print[MatrixForm[A]];
   A];

