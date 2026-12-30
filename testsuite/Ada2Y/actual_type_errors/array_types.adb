--  Actual types for formal array types, RM 12.5.3
procedure Array_Types is
   type Color is (Red, Green, Blue);
   subtype Warm is Color range Red .. Green;
   subtype Digit is Integer range 0 .. 9;
   subtype Same_Digit is Integer range 0 .. 9;
   type Int_Row is array (Integer range <>) of Integer;
   type Pos_Row is array (Positive range <>) of Integer;
   type Digit_Row is array (Integer range <>) of Digit;
   type Real_Row is array (Integer range <>) of Float;
   type Aliased_Row is array (Integer range <>) of aliased Integer;
   subtype Ten is Int_Row (1 .. 10);
   type Per_Color is array (Color) of Integer;
   type Per_Warm is array (Warm) of Integer;
   type Per_Range is array (Color range Red .. Green) of Integer;
   type Per_Number is array (0 .. 2) of Integer;
   type Table is array (Color, Digit) of Integer;
   type Turned is array (Digit, Color) of Integer;
   type Grid is array (Color range <>, Digit range <>) of Integer;
   type Ptr is access Integer;
   type Ptrs is array (Integer range <>) of Ptr;
   type New_Int is new Integer;
   type New_Row is array (Integer range <>) of New_Int;
   type Some_Ptrs is array (Integer range <>) of not null Ptr;

   generic
      type Comp is private;
      type Index is (<>);
      type T is array (Index range <>) of Comp;
   package Open is
   end Open;
   generic
      type Comp is private;
      type Index is (<>);
      type T is array (Index) of Comp;
   package Fixed is
   end Fixed;
   generic
      type T is array (Integer range <>) of aliased Integer;
   package With_Aliased is
   end With_Aliased;
   generic
      type T is array (Color, Digit) of Integer;
   package Tables is
   end Tables;
   generic
      type T is array (Color range <>, Digit range <>) of Integer;
   package Grids is
   end Grids;
   generic
      type T is new Int_Row;
   package Derived is
   end Derived;

   package O1 is new Open (Integer, Integer, Int_Row);    --  OK
   package O2 is new Open (Integer, Positive, Pos_Row);   --  OK
   package O3 is new Open (Character, Positive, String);  --  OK
   package O4 is new Open (Same_Digit, Integer, Digit_Row);  --  OK
   package O5 is new Open (Integer, Integer, Aliased_Row);  --  OK
   package O6 is new Open (Integer, Integer, Pos_Row);    --  ERROR:
   package O7 is new Open (Integer, Color, Int_Row);      --  ERROR:
   package O8 is new Open (Integer, Integer, Real_Row);   --  ERROR:
   package O9 is new Open (Integer, Integer, Digit_Row);  --  ERROR:
   package O10 is new Open (Integer, Integer, Ten);       --  ERROR:
   package O11 is new Open (Integer, Color, Grid);        --  ERROR:
   package O12 is new Open (Integer, Integer, Integer);   --  ERROR:
   package O13 is new Open (Ptr, Integer, Ptrs);          --  OK
   package O14 is new Open (Integer, Integer, New_Row);   --  ERROR:
   package O15 is new Open (Integer, New_Int, Int_Row);   --  ERROR:

   package F1 is new Fixed (Integer, Color, Per_Color);   --  OK
   package F2 is new Fixed (Integer, Warm, Per_Warm);     --  OK
   package F3 is new Fixed (Integer, Warm, Per_Range);    --  OK
   package F4 is new Fixed (Integer, Color, Per_Warm);    --  ERROR:
   package F5 is new Fixed (Integer, Digit, Per_Number);  --  ERROR:
   package F6 is new Fixed (Integer, Color, Per_Number);  --  ERROR:
   package F7 is new Fixed (Integer, Integer, Int_Row);   --  ERROR:
   package F8 is new Fixed (Float, Color, Per_Color);     --  ERROR:

   package A1 is new With_Aliased (Aliased_Row);          --  OK
   package A2 is new With_Aliased (Int_Row);              --  ERROR:

   package T1 is new Tables (Table);                      --  OK
   package T2 is new Tables (Turned);                     --  ERROR:
   package T3 is new Tables (Grid);                       --  ERROR:
   package T4 is new Tables (Per_Color);                  --  ERROR:
   package G1 is new Grids (Grid);                        --  OK
   package G2 is new Grids (Table);                       --  ERROR:

   package D1 is new Derived (Int_Row);                   --  OK
   package D2 is new Derived (Pos_Row);                   --  ERROR:

   generic
      type Elem is private;
      type Index is (<>);
      type Row is array (Index) of Elem;
      type List is array (Index range <>) of Elem;
   package Outer is
      package O1 is new Open (Elem, Index, List);         --  OK
      package O2 is new Open (Elem, Index, Row);          --  ERROR:
      package O3 is new Open (Integer, Index, List);      --  ERROR:
      package F1 is new Fixed (Elem, Index, Row);         --  OK
      package F2 is new Fixed (Elem, Integer, Row);       --  ERROR:
   end Outer;
begin
   null;
end Array_Types;
