--  Mistakes in the names of defaults of formal types, RM 12.5 (7.1/5).
--  They are reported whether the default is used or not.
procedure Names is
   type Color is (Red, Green);
   Obj : Integer := 1;

   package Pkg is
      type T is range 1 .. 10;
   end Pkg;

   generic
      type T1 is private or use Undefined;               --  ERROR:
      type T2 is private or use Pkg.Nothing;             --  ERROR:
   package G1 is
   end G1;

   generic
      type T1 is private or use Later;                   --  ERROR:
      type T2 is private or use T2;                      --  ERROR:
      type T3 is private or use Pkg;                     --  ERROR:
      type T4 is private or use Pkg.T;                   --  OK
      type T5 is private or use T4;                      --  OK
      type Later is private;
   package G2 is
   end G2;

   generic
      type Color is (<>) or use Color;                   --  ERROR:
   package G3 is
   end G3;

   generic
      type T1 is private or use Obj;                     --  ERROR:
   package G4 is
   end G4;

   package I1 is new G2 (Later => Integer);
   package I2 is new G3 (Color);
   package I3 is new G3 (Pkg);                           --  ERROR:
begin
   null;
end Names;
