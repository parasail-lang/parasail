--  Overloaded null procedures from several progenitors.  GNAT 15 crashes
--  if the package is nested, as here, but not if it is a library unit.
with Ada.Text_IO; use Ada.Text_IO;
procedure Null_Procedures is
   package P is
      type A is limited interface;
      procedure Say (X : access A; K : Positive) is null;
      type B is limited interface;
      procedure Say (X : access B; K : Positive) is null;
      procedure Log (X : not null access B; S : String) is null;
      procedure Log (X : not null access B; I : Integer) is null;
      procedure Put (X : in out B; S : String) is null;
      procedure Put (X : in out B; I : Integer) is null;
      type C is limited interface and A and B;
      type R is limited new C with null record;
      procedure Log (X : not null access R; I : Integer);
      procedure Put (X : in out R; I : Integer);
      type E is limited new R with null record;
   end P;
   package body P is
      procedure Log (X : not null access R; I : Integer) is begin Put_Line ("log" & I'Image); end Log;
      procedure Put (X : in out R; I : Integer) is begin Put_Line ("put" & I'Image); end Put;
   end P;
   use P;
   procedure Try (X : access B'Class) is
   begin
      Log (X, "a"); Log (X, 1); X.Log (2); X.Log ("b"); X.Put (3); X.Put ("c"); Say (X, 1);
   end Try;
   procedure Try_C (X : access C'Class) is begin Log (X, 5); X.Log ("d"); X.Put (6); X.Say (2); end Try_C;
   V : aliased R; W : aliased E;
begin
   Try (V'Access); Try (W'Access); Try_C (W'Access); W.Log (9); Log (V'Access, "e");
end Null_Procedures;
