--  Actual types for formal access types, RM 12.5.4, and for types derived
--  from access types, 12.5.1 (10.1/2)
procedure Access_Types is
   type Rec is record
      C : Integer := 0;
   end record;
   type Tag is tagged null record;
   subtype Digit is Integer range 0 .. 9;
   subtype Same_Digit is Integer range 0 .. 9;
   type Rec_Ptr is access Rec;
   type Any_Rec is access all Rec;
   type Const_Rec is access constant Rec;
   type Digit_Ptr is access Digit;
   type Int_Ptr is access Integer;
   type Tag_Ptr is access Tag;
   type Tag_Class_Ptr is access Tag'Class;
   type Str_Ptr is access String;
   subtype Name is String (1 .. 3);
   type Name_Ptr is access Name;
   type Three_Ptr is access String (1 .. 3);
   type Class_Proc is access procedure (X : Tag'Class);
   subtype Some_Rec is not null Rec_Ptr;
   type Some_Any is not null access all Rec;

   type Proc is access procedure (X : Integer);
   type Proc_2 is access procedure (Y : Digit);
   type Proc_Out is access procedure (X : out Integer);
   type Proc_Real is access procedure (X : Float);
   type Proc_Prot is access protected procedure (X : Integer);
   type Func is access function (X : Integer) return Integer;

   generic
      type D (<>) is private;
      type T is access D;
   package Pointers is
   end Pointers;
   generic
      type T is access all Rec;
   package Generals is
   end Generals;
   generic
      type T is access constant Rec;
   package Constants is
   end Constants;
   generic
      type T is not null access Rec;
   package Not_Nulls is
   end Not_Nulls;
   generic
      type T is access procedure (X : Integer);
   package Procs is
   end Procs;
   generic
      type T is access protected procedure (X : Integer);
   package Prots is
   end Prots;
   generic
      type T is new Rec_Ptr;
   package Derived is
   end Derived;

   package P1 is new Pointers (Rec, Rec_Ptr);         --  OK
   package P2 is new Pointers (Rec, Any_Rec);         --  OK
   package P3 is new Pointers (Same_Digit, Digit_Ptr);  --  OK
   package P4 is new Pointers (Tag'Class, Tag_Class_Ptr);  --  OK
   package P5 is new Pointers (String, Str_Ptr);      --  OK
   package P6 is new Pointers (Rec, Const_Rec);       --  ERROR:
   package P7 is new Pointers (Rec, Int_Ptr);         --  ERROR:
   package P8 is new Pointers (Integer, Digit_Ptr);   --  ERROR:
   package P9 is new Pointers (Tag, Tag_Class_Ptr);   --  ERROR:
   package P10 is new Pointers (Tag'Class, Tag_Ptr);  --  ERROR:
   package P11 is new Pointers (String, Name_Ptr);    --  ERROR:
   package P12 is new Pointers (Rec, Some_Rec);       --  ERROR:
   package P13 is new Pointers (Rec, Rec);            --  ERROR:
   package P14 is new Pointers (Rec, Proc);           --  ERROR:

   package G1 is new Generals (Any_Rec);              --  OK
   package G2 is new Generals (Rec_Ptr);              --  ERROR:
   package G3 is new Generals (Const_Rec);            --  ERROR:
   package C1 is new Constants (Const_Rec);           --  OK
   package C2 is new Constants (Any_Rec);             --  ERROR:
   package N1 is new Not_Nulls (Some_Rec);            --  OK
   package N2 is new Not_Nulls (Some_Any);            --  OK
   package N3 is new Not_Nulls (Rec_Ptr);             --  ERROR:

   package S1 is new Procs (Proc);                    --  OK
   package S2 is new Procs (Proc_2);                  --  ERROR:
   package S3 is new Procs (Proc_Out);                --  ERROR:
   package S4 is new Procs (Proc_Real);               --  ERROR:
   package S5 is new Procs (Proc_Prot);               --  ERROR:
   package S6 is new Procs (Func);                    --  ERROR:
   package S7 is new Procs (Rec_Ptr);                 --  ERROR:
   package T1 is new Prots (Proc_Prot);               --  OK
   package T2 is new Prots (Proc);                    --  ERROR:

   generic
      type D (<>) is private;
      type T is access procedure (X : D);
   package Any_Procs is
   end Any_Procs;
   package U1 is new Any_Procs (Integer, Proc);       --  OK
   package U2 is new Any_Procs (Tag'Class, Class_Proc);  --  OK
   package U3 is new Any_Procs (Tag, Class_Proc);     --  ERROR:
   package U4 is new Pointers (Name, Three_Ptr);      --  OK
   package U5 is new Pointers (String, Three_Ptr);    --  ERROR:

   package D1 is new Derived (Rec_Ptr);               --  OK
   package D2 is new Derived (Some_Rec);              --  ERROR:
   package D3 is new Derived (Any_Rec);               --  ERROR:

   generic
      type Elem is private;
      type Index is (<>);
      type Row is array (Index) of Elem;
      type Row_Ptr is access Row;
      type Elem_Ptr is access Elem;
   package Outer is
      package P1 is new Pointers (Row, Row_Ptr);      --  OK
      package P2 is new Pointers (Elem, Elem_Ptr);    --  OK
      package P3 is new Pointers (Row, Elem_Ptr);     --  ERROR:
   end Outer;
begin
   null;
end Access_Types;
