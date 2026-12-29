--  Dispatching on controlling access parameters, RM 3.9.2
with Ada.Text_IO; use Ada.Text_IO;
procedure Dispatching is
   package P is
      type R is tagged limited record N : Integer := 1; end record;
      procedure Via (X : access R; K : Integer);
      function Val (X : access R) return Integer;
      type D is new R with null record;
      overriding procedure Via (X : access D; K : Integer);
   end P;
   package body P is
      procedure Via (X : access R; K : Integer) is begin Put_Line ("R" & K'Image & X.N'Image); end Via;
      function Val (X : access R) return Integer is (X.N);
      procedure Via (X : access D; K : Integer) is begin Put_Line ("D" & K'Image & X.N'Image); end Via;
   end P;
   use P;
   A : access R := new R; B : access D := new D;
   C : access R'Class := new D;
   procedure Do_It (Z : access R'Class) is begin Via (Z, 5); Put_Line (Val (Z)'Image); end Do_It;
   type CP is access all R'Class;
   Q : CP := new D;
begin
   Via (A, 1); Via (B, 2);
   Via (C, 3);
   Do_It (A); Do_It (B); Do_It (C);
   Via (Q, 6);
end Dispatching;
