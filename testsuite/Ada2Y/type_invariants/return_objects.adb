--  Invariants of return objects, and of components with a box.  GNAT does not
--  check the boxes of a record with discriminants.
with Ada.Text_IO; use Ada.Text_IO;
procedure Return_Objects is
   package P is
      type T is private with Type_Invariant => Ok (T);
      function Ok (X : T) return Boolean;
      type D (Size : Natural) is private with Type_Invariant => Ok (D);
      function Ok (X : D) return Boolean;
   private
      type T is record
         N : Integer := 1;
      end record;
      type D (Size : Natural) is null record;
   end P;
   package body P is
      function Ok (X : T) return Boolean is
      begin
         Put ("T" & X.N'Image & ";");
         return True;
      end Ok;
      function Ok (X : D) return Boolean is
      begin
         Put ("D" & X.Size'Image & ";");
         return True;
      end Ok;
   end P;
   use P;

   function F return T is
   begin
      return R : T do
         Put (" in F;");
      end return;
   end F;
   function G return D is
   begin
      return R : D (3) do
         Put (" in G;");
      end return;
   end G;

   type A is array (1 .. 3) of T;
   type R (Is_Long : Boolean) is record
      First : T;
      case Is_Long is
         when True  => Second : T;
         when False => null;
      end case;
   end record;
   X : A;
begin
   Put_Line (" array");
   X := (others => <>);
   Put_Line (" boxes");
   X := (2 | 3 => <>, 1 => <>);
   Put_Line (" boxes with choices");
   declare Y : T := F; begin Put_Line (" F"); end;
   declare Y : D := G; begin Put_Line (" G"); end;
   declare Y : R := (True, others => <>); begin Put_Line (" long"); end;
   declare Y : R := (False, First => <>); begin Put_Line (" short"); end;
end Return_Objects;
