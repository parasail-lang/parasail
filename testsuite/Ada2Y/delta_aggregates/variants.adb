with Ada.Text_IO; use Ada.Text_IO;
--  A delta aggregate for a variant record whose choices are not directly
--  visible, and components of delta aggregates and declare expressions
with Ada.Finalization;
procedure Variants is
   package P is
      type Form is (Circle, Oblong, Dot);
      One : constant Form := Circle;
      subtype Flat is Form range Oblong .. Dot;
      type Shape (K : Form := Circle; B : Boolean := True) is record
         case K is
            when One => A : Integer := 1;
            when Flat =>
               case B is
                  when True => C : Integer := 2;
                  when others => D : Integer := 2;
               end case;
         end case;
      end record;
      function Make return Shape is (K => Oblong, B => False, D => 4);

      type Handle is new Ada.Finalization.Controlled with record
         Id : Integer := 0;
      end record;
      overriding procedure Finalize (H : in out Handle);
      type Pair is record
         Count : Integer := 0;
         Left  : Handle;
      end record;
   end P;
   package body P is
      overriding procedure Finalize (H : in out Handle) is
      begin
         H.Id := 0;
      end Finalize;
   end P;
   X : P.Shape := P.Make;
   A : P.Pair;
begin
   X := (X with delta D => 5);
   Put_Line (X.D'Image);
   begin
      X := (X with delta C => 5);
      Put_Line ("not raised");
   exception
      when Constraint_Error => Put_Line ("raised");
   end;

   --  The object is finalized after the value of the component is used
   A.Left.Id := 1;
   if P.Pair'(A with delta Count => 5).Left.Id = 1 then
      Put_Line ("still 1");
   end if;
   Put_Line (P.Pair'(A with delta Count => 5).Left.Id'Image);
   Put_Line (P.Pair'(declare Q : constant P.Pair := A; begin Q).Left.Id'Image);
end Variants;
