--  Interfaces with several progenitors, whose operations have access parameters
with Ada.Text_IO; use Ada.Text_IO;
procedure Interfaces is
   package P is
      type A is limited interface;
      procedure One (X : access A) is abstract;
      procedure Nul (X : access A; K : Integer) is null;
      type B is limited interface;
      procedure Two (X : access B; K : Integer) is abstract;
      function Name (X : access constant B) return String is abstract;
      type C is limited interface and A and B;
      type R is limited new C with record N : Integer := 0; end record;
      procedure One (X : access R);
      procedure Two (X : access R; K : Integer);
      function Name (X : access constant R) return String;
   end P;
   package body P is
      procedure One (X : access R) is begin X.N := X.N + 1; end One;
      procedure Two (X : access R; K : Integer) is begin X.N := X.N * K; end Two;
      function Name (X : access constant R) return String is begin return "R" & X.N'Image; end Name;
   end P;
   use P;
   generic
      type T (<>) is limited new C with private;
   package G is
      type D is new T with null record;
      procedure Go (X : access D);
      procedure One (X : access D);
   end G;
   package body G is
      procedure One (X : access D) is begin One (T (X.all)'Access); X.Two (3); end One;
      procedure Go (X : access D) is begin X.One; end Go;
   end G;
   package I is new G (R);
   procedure Test (X : access C'Class) is
   begin
      One (X); X.One; Two (X, 5); X.Two (2); X.Nul (1); Nul (X, 2); Put_Line (Name (X) & " " & X.Name);
   end Test;
   procedure Test_B (X : access B'Class) is begin Two (X, 7); X.Two (K => 1); Put_Line (Name (X)); end Test_B;
   V : aliased R; W : aliased I.D;
begin
   Test (V'Access); Test_B (V'Access); I.Go (W'Access); W.Go; Test (W'Access); Test_B (W'Access);
   Put_Line (I.Name (W'Access));
end Interfaces;
