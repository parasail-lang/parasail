with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Tagged_Equality is
   package P is
      type Mod10 is tagged record V : Integer := 0; end record;
      function "=" (L, R : Mod10) return Boolean;
      type Ext is new Mod10 with record W : Integer := 0; end record;
      type Holder is record M : Mod10; N : Integer := 0; end record;
      type Own is new Mod10 with record Z : Integer := 0; end record;
      function "=" (L, R : Own) return Boolean;
   end P;
   package body P is
      function "=" (L, R : Mod10) return Boolean is (L.V mod 10 = R.V mod 10);
      function "=" (L, R : Own) return Boolean is
        (Mod10 (L) = Mod10 (R) and then abs L.Z = abs R.Z);
   end P;
   use P;
   package IV is new Ada.Containers.Vectors (Positive, Integer);
   package VV is new Ada.Containers.Vectors (Positive, IV.Vector, IV."=");
   type Rec is record V : IV.Vector; N : Integer := 0; end record;
   R1, R2 : Rec;
   VV1, VV2 : VV.Vector;
   function Same (L, R : Mod10'Class) return Boolean is (L = R);
   A, B : Mod10; E1, E2 : Ext; H1, H2 : Holder; O1, O2 : Own;
begin
   A.V := 3; B.V := 13;
   Put_Line (Boolean'Image (A = B) & Boolean'Image (A /= B));
   E1.V := 3; E2.V := 13;
   Put_Line (Boolean'Image (E1 = E2)); E2.W := 1;
   Put_Line (Boolean'Image (E1 = E2) & Same (E1, E2)'Image);
   H1.M := A; H2.M := B;
   Put_Line (Boolean'Image (H1 = H2));
   O1.V := 1; O2.V := 21; O1.Z := 4; O2.Z := -4;
   Put_Line (Boolean'Image (O1 = O2) & Same (O1, O2)'Image
     & Same (O1, A)'Image);
   R1.V.Append (5); R2.V.Append (5);
   Put_Line (Boolean'Image (R1 = R2)); R2.V.Append (6);
   Put_Line (Boolean'Image (R1 = R2));
   VV1.Append (R1.V); VV1.Append (R2.V);
   VV2 := VV1;
   Put_Line (Boolean'Image (VV."=" (VV1, VV2)));
   VV2 (2) (1) := 8;
   Put_Line (Integer'Image (VV1 (2) (1)) & Integer'Image (VV2 (2) (1))
     & Integer'Image (VV2 (2).Last_Element));
   VV2 (1).Append (77);
   for V of VV2 loop
      for X of V loop Put (X'Image); end loop;
      New_Line;
   end loop;
end Tagged_Equality;
