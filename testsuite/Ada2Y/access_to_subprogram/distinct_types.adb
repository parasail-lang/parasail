--  Each declaration of an access-to-subprogram type declares a new type
--  (RM 3.2.1 (9), 3.10), even if the profiles are the same

with Ada.Text_IO; use Ada.Text_IO;

procedure Distinct_Types is

   type First is access function (X : Integer) return Integer;
   type Second is access function (X : Integer) return Integer;
   type Derived is new First;
   subtype Same is First;

   function Twice (X : Integer) return Integer is (2 * X);
   function Thrice (X : Integer) return Integer is (3 * X);

   A : First := Twice'Access;
   B : Second := Thrice'Access;
   D : Derived := Twice'Access;
   S : Same := Thrice'Access;

   --  Overloading on types that differ only in their names

   function Name (F : First) return String is ("First");
   function Name (F : Second) return String is ("Second");
   function Name (F : Derived) return String is ("Derived");

   function Make return First is (Twice'Access);
   function Make return Second is (Thrice'Access);

   --  A function without parameters whose result is called

   function Chosen return First is (S);

   --  An anonymous type accepts a value of each of them

   function Apply (F : access function (Y : Integer) return Integer)
     return Integer is (F (7));

   --  Functions that are inherited in the same package

   package Actions is
      type Action is access procedure;
      function Hello return Action;
      type New_Action is new Action;
      type Count is range 1 .. 10;
      function Three return Count;
      type New_Count is new Count;
   end Actions;

   package body Actions is
      procedure Say_Hello is
      begin
         Put_Line ("Hello");
      end Say_Hello;
      function Hello return Action is (Say_Hello'Access);
      function Three return Count is (3);
   end Actions;

   New_Act : Actions.New_Action := Actions.Hello;
   New_Cnt : constant Actions.New_Count := Actions.Three;

   --  The profile mentions a record type with a component of this type

   type Cell;
   type Visitor is access procedure (C : access Cell);
   type Cell is record
      Visit : Visitor;
      Value : Integer;
   end record;

   procedure Show (C : access Cell) is
   begin
      Put_Line ("Cell" & C.Value'Image);
   end Show;

   C : aliased Cell := (Visit => Show'Access, Value => 4);

   generic
      type Func is access function (X : Integer) return Integer;
      Initial : Func;
   package Holders is
      Value : Func := Initial;
   end Holders;

   package First_Holder is new Holders (First, Twice'Access);
   package Second_Holder is new Holders (Second, B);

begin
   Put_Line (Name (A) & " " & Name (B) & " " & Name (D) & " " & Name (S));
   Put_Line (Name (First (B)) & " " & Name (Second'(Thrice'Access)) & " "
             & Name (Derived (A)));

   --  Conversions
   A := First (B);
   Put_Line (A (5)'Image);
   B := Second (D);
   Put_Line (B (5)'Image);
   D := Derived (S);
   Put_Line (D (5)'Image);
   Put_Line (First (D) (6)'Image & First (D).all (6)'Image);
   Put_Line (First'(Twice'Access) (6)'Image);
   Put_Line (Boolean'Image (A = First (B)) & " "
             & Boolean'Image (A = S) & " " & Boolean'Image (A = First (D)));

   A := Make;
   B := Make;
   Put_Line (A (1)'Image & B (1)'Image);
   Put_Line (Chosen (4)'Image & Chosen.all (5)'Image);
   Put_Line (Apply (A)'Image & Apply (B)'Image & Apply (D)'Image
             & Apply (Twice'Access)'Image);
   New_Act.all;
   New_Act := Actions.Hello;
   New_Act.all;
   Put_Line (New_Cnt'Image);
   C.Visit (C'Access);
   A := First_Holder.Value;
   B := Second_Holder.Value;
   Put_Line (A (8)'Image & B (8)'Image);
end Distinct_Types;
