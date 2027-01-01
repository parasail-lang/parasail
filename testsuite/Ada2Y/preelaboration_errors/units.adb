with Ada.Unchecked_Conversion;
with System.Storage_Elements;
package Units_0 with Preelaborate is

   type Rec is record
      X : Integer;
   end record;
   type Discr (D : Integer) is record
      C : Integer := D;
   end record;

   function "+" (L, R : Rec) return Rec is ((X => L.X + R.X));
   function "-" (R : Rec) return Rec is ((X => - R.X));
   function Plain (X : Integer) return Integer is (X);
   function Stat (X : Integer) return Integer is (X + 1) with Static;
   function To_Modular is
     new Ada.Unchecked_Conversion (Integer, Rec);

   V1 : Integer := 3;                                               -- OK.
   V2 : Integer := V1;                                              -- ERROR:
   V3 : Integer := V1'Size;                                         -- OK.
   V4 : Integer := Plain (3);                                       -- ERROR:
   V5 : Integer := Stat (3);                                        -- OK.
   V6 : Rec := (X => 3) + (X => 4);                                 -- ERROR:
   V7 : Rec := - Rec'(X => 4);                                      -- ERROR:
   V8 : Rec := To_Modular (3);                                      -- OK.
   V9 : System.Address := System.Storage_Elements.To_Address (64);  -- OK.
   W1 : Discr (3);                                                  -- OK.
   W2 : Discr (Plain (3));                                          -- ERROR:
   W3 : String (1 .. V1);                                           -- ERROR:
   W4 : Boolean := V1 in 1 .. 3;                                    -- ERROR:

   package Inner with Preelaborate is                               -- ERROR:
   end Inner;

   generic
      type T is private;
      with function F return T;
   package Gen with Pure is                                         -- ERROR:
   end Gen;

end Units_0;

generic
   type T is private;
   type U is private with Preelaborable_Initialization;
   Obj : Integer;
   with function F return Integer;
package Units_1 with Preelaborate is
   procedure P;
end Units_1;

package body Units_1 is
   procedure P is null;
   X1 : T;                                                          -- ERROR:
   X2 : U;                                                          -- OK.
   X3 : Integer := Obj;                                             -- ERROR:
   X4 : Integer := F;                                               -- ERROR:
   X5 : Integer := Obj'Size;                                        -- OK.
end Units_1;

package Units_2 with Pure is
   type A1 is access Integer;                                       -- ERROR:
   type A2 is access Integer with Storage_Size => 0;                -- OK.
   type A3 is access constant Integer;                              -- OK.
   type A4 is access procedure;                                     -- OK.
   C : constant Integer := 3;                                       -- OK.
   V : Integer := 3;                                                -- ERROR:
end Units_2;

package Units is
   X : Integer;
   pragma Preelaborate;                                             -- ERROR:
end Units;
