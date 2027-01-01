with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  The anonymous object that is passed for an explicitly aliased parameter of
--  a renamed call lives as long as the renaming, RM 7.6.1 (13/3).  GNAT
--  finalizes it at once.
procedure Aliased_Operands is
   type T is new Ada.Finalization.Limited_Controlled with record
      N : aliased Integer := 0;
   end record;
   overriding procedure Finalize (X : in out T);
   overriding procedure Finalize (X : in out T) is
   begin
      if X.N /= 0 then Put_Line ("  finalize" & X.N'Image); end if;
      X.N := -1;
   end Finalize;
   function F (N : Integer) return T is
   begin
      return X : T do X.N := N; end return;
   end F;
   type Holder (P : access constant Integer) is limited record C : Integer := 1; end record;
   type Ref (D : not null access constant Integer) is limited null record with Implicit_Dereference => D;
   function H (X : aliased T) return Holder is ((P => X.N'Access, C => 2));
   function R (X : aliased T) return Ref is ((D => X.N'Access));
   function Plain (X : T) return Integer is (X.N);
begin
   Put_Line ("simple expression" & H (F (1)).P.all'Image);
   Put_Line ("after 1");
   declare
      A : Holder renames H (F (2));
   begin
      Put_Line ("renamed" & A.P.all'Image);
   end;
   Put_Line ("after 2");
   declare
      A : Integer renames H (F (3)).C;
   begin
      Put_Line ("component renamed" & A'Image);
   end;
   Put_Line ("after 3");
   declare
      A : Integer renames R (F (4));
   begin
      Put_Line ("dereference renamed" & A'Image);
   end;
   Put_Line ("after 4");
   declare
      A : Integer := Plain (F (5));
   begin
      Put_Line ("initial value" & A'Image);
   end;
   declare
      A : constant Integer := H (F (6)).P.all;
   begin
      Put_Line ("initial value" & A'Image);
   end;
   if H (F (7)).P.all = 7 then
      Put_Line ("condition");
   end if;
end Aliased_Operands;
