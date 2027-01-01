--  An object of a derived type that is initialized by default is one object:
--  it is finalized once, and its tasks belong to it.
with Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Defaults is
   type C is new Ada.Finalization.Limited_Controlled with null record;
   overriding procedure Finalize (X : in out C);
   overriding procedure Finalize (X : in out C) is
   begin
      Put_Line ("finalize");
   end Finalize;
   type R is limited record X : C; end record;
   type S is new R;

   task type P is entry E; end P;
   task body P is begin accept E; Put_Line ("accepted"); end P;
   type T is new P;
   type T_Access is access T;
begin
   declare
      X : S;
   begin
      Put_Line ("in the block");
   end;
   Put_Line ("after the block");
   declare
      X : T;
      Y : constant T_Access := new T;
   begin
      X.E;
      Y.E;
   end;
   Put_Line ("end");
end Derived_Defaults;
