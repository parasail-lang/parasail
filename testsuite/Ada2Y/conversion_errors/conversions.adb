--  Conversions between types that are not related (RM 4.6)

procedure Conversions is
   type Color is (Red, Green);
   type Color2 is (Red, Green);
   type Color3 is new Color;
   type Rec is record X : Integer; end record;
   type Rec2 is record X : Integer; end record;
   type Rec3 is new Rec;
   type Rec4 is new Rec3;
   type Arr is array (1 .. 3) of Integer;
   type Arr2 is array (1 .. 3) of Integer;
   type Arr3 is array (1 .. 3) of Character;
   type Mat is array (1 .. 3, 1 .. 3) of Integer;
   type ArrB is array (Boolean) of Integer;
   type Ptr is access Integer;
   type Root is tagged record X : Integer; end record;
   type Child is new Root with record Y : Integer; end record;
   type Sib is new Root with record Z : Integer; end record;
   type Other is tagged record X : Integer; end record;
   type Intf is interface;
   type Impl is new Root and Intf with null record;
   I : Integer := 0; C : Color := Red; C2 : Color2 := Red; C3 : Color3;
   R : Rec; R2 : Rec2; R3 : Rec3; R4 : Rec4; A : Arr; A2 : Arr2; A3 : Arr3; M : Mat; AB : ArrB;
   P : Ptr; T : Root; Ch : Child; Sb : Sib; O : Other; F : Float; Im : Impl;
   procedure Class (X : Root'Class; Y : Intf'Class; Z : Other'Class) is
   begin
      Ch := Child (X);      --  OK
      T := Root (X);        --  OK
      O := Other (X);       --  ERROR
      Im := Impl (Y);       --  OK
      Im := Impl (Intf'Class (X));  --  OK
      T := Root (Root'Class (Y));  --  OK
      T := Root (Root'Class (Z));  --  ERROR
      T := Root (Y);  --  ERROR
   end Class;
begin
   I := Integer (C);     --  ERROR
   C := Color (I);       --  ERROR
   C := Color (C2);      --  ERROR
   C := Color (C3);      --  OK
   C3 := Color3 (C);      --  OK
   I := Integer (R);     --  ERROR
   R := Rec (I);         --  ERROR
   R := Rec (R2);        --  ERROR
   R := Rec (R3);        --  OK
   R4 := Rec4 (R);       --  OK
   A := Arr (A2);        --  OK
   A := Arr (A3);        --  ERROR
   A := Arr (M);         --  ERROR
   A := Arr (AB);        --  ERROR
   A := Arr (I);         --  ERROR
   A := Arr (R);         --  ERROR
   R := Rec (A);         --  ERROR
   I := Integer (P);     --  ERROR
   P := Ptr (I);         --  ERROR
   P := Ptr (R);         --  ERROR
   T := Root (Ch);       --  OK
   Ch := Child (T);      --  ERROR
   Ch := Child (Sb);     --  ERROR
   T := Root (O);        --  ERROR
   T := Root (R);        --  ERROR
   R := Rec (T);         --  ERROR
   I := Integer (T);     --  ERROR
   T := Root (I);        --  ERROR
   F := Float (C);       --  ERROR
   I := Integer (F);     --  OK
   C := Color (F);       --  ERROR
   T := Root (Im);       --  OK
end Conversions;
