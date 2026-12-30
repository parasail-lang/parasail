--  A name of a type with the aspect Implicit_Dereference can denote the
--  object that it refers to (RM 4.1.5)
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Implicit_Dereference is

   type Point is record
      X, Y : Integer;
   end record;

   type Int_Ref (Data : not null access Integer) is null record
     with Implicit_Dereference => Data;
   type Point_Ref (Data : not null access Point) is limited null record
     with Implicit_Dereference => Data;

   Num : aliased Integer := 3;
   Pt  : aliased Point := (1, 2);

   function Ref return Int_Ref is (Data => Num'Access);
   function Ref (P : not null access Point) return Point_Ref is (Data => P);

   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   V : Vectors.Vector := [10, 20, 30];
   C : constant Vectors.Cursor := V.To_Cursor (2);

   procedure Show (Item : Integer; Text : String) is
   begin
      Put_Line (Text & Item'Image);
   end Show;

   procedure Show (Item : Point; Text : String) is
   begin
      Put_Line (Text & Item.X'Image & Item.Y'Image);
   end Show;

   procedure Double (Item : in out Integer) is
   begin
      Item := 2 * Item;
   end Double;

   function Kind (Item : Integer) return String is ("integer" & Item'Image);
   function Kind (Item : Int_Ref) return String is
     ("reference to" & Item.Data.all'Image);
   --  A reference is not dereferenced if its own type fits

   Obj   : Int_Ref (Num'Access);
   Other : aliased Integer := 50;
   X     : Integer;
   P     : Point;
begin
   X := Obj;
   Show (X, "object");
   X := X + Obj;
   Show (X, "right operand");
   Obj := 5;
   Show (Num, "assigned");
   Obj := Obj + 1;
   Show (Obj, "increased");
   Double (Obj);
   Show (Num, "doubled");
   Show (-Obj, "negated");
   if Obj = 12 and then Obj > 11 then
      Put_Line ("compared");
   end if;

   P := Ref (Pt'Access);
   Show (P, "function");
   Show (Ref (Pt'Access), "parameter");
   Show (Ref (Pt'Access).X, "component");
   Ref (Pt'Access).X := 7;
   Show (Pt, "target");

   X := V.Constant_Reference (C);
   Show (X, "Constant_Reference");
   Show (V.Constant_Reference (Index => 3), "prefixed");
   X := V.Constant_Reference (C);
   X := X + Vectors.Reference (V, 1);
   Show (X, "sum");
   V.Reference (C) := 21;
   Double (V.Reference (C));
   Double (Vectors.Reference (V, 1));
   for E of V loop
      Put (E'Image);
   end loop;
   New_Line;

   Put_Line (Kind (Int_Ref'(Data => Other'Access)));
   declare
      Copy : constant Int_Ref := (Data => Other'Access);
      Same : constant Int_Ref := Copy;
   begin
      Show (Same, "copied");
   end;
end Implicit_Dereference;
