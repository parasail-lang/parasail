--  Library-level objects with controlled parts, finalized at the end
with Ada.Finalization;
package Objs is
   pragma Elaborate_Body;
   type Obj is new Ada.Finalization.Limited_Controlled with record
      Id : Integer := 0;
   end record;
   procedure Finalize (X : in out Obj);
   First : Obj;
   type Pair is record
      A, B : Obj;
   end record;
   Both : Pair;
   Row  : array (1 .. 2) of Obj;
   Count : Natural := 0;     --  Not controlled
end Objs;
