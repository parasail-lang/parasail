with Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;
procedure Overlap is
   type Rec is tagged limited record
      I : Integer := 1;
   end record;
   type Rec_Access is access constant Rec;
   type Vector is array (1 .. 3) of Integer;
   type Pair is record
      A, B : Vector := [1, 2, 3];
   end record;
   type Object is new Ada.Finalization.Controlled with record
      I : Integer := 1;
   end record;

   R, Q : aliased Rec;
   P : constant Rec_Access := R'Unchecked_Access;
   A, B : Vector := [1, 2, 3];
   C : constant Vector := A;
   D : Pair;
   F, G : Object;
   I, J : Integer := 1;

   procedure Put (What : String; Value : Boolean) is
   begin
      Put_Line (What & ": " & Value'Image);
   end Put;

   procedure Check (What : String; X : Rec) is
   begin
      Put (What, P.all'Overlaps_Storage (X));
      Put (What, X'Has_Same_Storage (R));
   end Check;

   procedure Check (What : String; X : Object) is
   begin
      Put (What, X'Overlaps_Storage (F));
   end Check;
begin
   Check ("limited, same", R);
   Check ("limited, other", Q);
   Check ("controlled, same", F);
   Check ("controlled, other", G);
   Put ("designated object", P.all'Has_Same_Storage (R));
   Put ("arrays", A'Overlaps_Storage (B));
   Put ("same array", A'Has_Same_Storage (A));
   Put ("constant", C'Overlaps_Storage (A));
   B := A;
   Put ("after an assignment", A'Overlaps_Storage (B));
   Put ("two components", D.A'Overlaps_Storage (D.B));
   Put ("same component", D.A'Has_Same_Storage (D.A));
   Put ("integers", I'Overlaps_Storage (J));
   Put ("same integer", I'Has_Same_Storage (I));
   Put ("two elements", A (1)'Overlaps_Storage (A (2)));
   Put ("same element", A (1)'overlaps_storage (A (1)));
end Overlap;
