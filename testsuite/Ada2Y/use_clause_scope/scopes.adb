--  Use clauses in blocks, subprograms and packages, with the same names
with Ada.Text_IO; use Ada.Text_IO;
with Lp, Lq;
procedure Scopes is
   procedure One is
      use Lp;
      V : T := 5;
   begin
      Put_Line ("One:" & X'Image & V'Image);
   end One;

   procedure Two is
      use Lq;
   begin
      Put_Line ("Two:" & X'Image);
   end Two;

   package Pack is
      use Lq;
      V : Integer := X;
      procedure Show;
   end Pack;

   package body Pack is
      procedure Show is
      begin
         Put_Line ("Pack:" & V'Image & X'Image);
      end Show;
   end Pack;

   X : constant Integer := 9;
begin
   One;
   Two;
   Pack.Show;
   declare
      use Lp, Lp.Inner;
   begin
      Put_Line ("Block:" & X'Image & Y'Image);
      declare
         use Lq;
      begin
         Put_Line ("Nested:" & X'Image & Y'Image);
      end;
   end;
end Scopes;
