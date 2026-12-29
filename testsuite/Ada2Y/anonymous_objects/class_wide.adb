--  Functions with a class-wide result.  Each object is finalized once, by its
--  own type, also if the class is that of an interface, and the object of an
--  extended return statement is not copied.
with Ada.Text_IO;       use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Wide_Items;        use Wide_Items;
use Wide_Items.Makers;

procedure Class_Wide is

   procedure Show (S : Shape'Class) is
   begin
      Put_Line ("  id" & S.Id'Image);
   end Show;

   type Shape_Access is access Shape'Class;
   procedure Free is new Ada.Unchecked_Deallocation (Shape'Class, Shape_Access);

begin
   Put_Line ("objects of an interface class");
   declare
      A : Shape'Class := Extended (1);
      B : Shape'Class := Aggregate (2);
      C : Shape'Class := Holding (3);
      D : Shape'Class renames Extended (5);
   begin
      Show (A);
      Show (B);
      Show (C);
      Show (D);
   end;

   Put_Line ("operands");
   Show (Extended (6));
   Show (Aggregate (7));
   Show (Holding (8));

   Put_Line ("allocated");
   declare
      P : Shape_Access := new Shape'Class'(Extended (10));
   begin
      Show (P.all);
      Free (P);
      Put_Line ("  freed");
   end;

   Put_Line ("tagged class");
   declare
      A : Plain'Class := Wide (11);
   begin
      Put_Line ("  created");
   end;

   Put_Line ("ways to leave the statement");
   Show (Early (13));
   Show (Early (14));
   Show (Handled (15));
   Show (Nested (17));
   Show (In_Loop (17));
   Show (In_Loop (200));
   begin
      Show (Failing (20));
   exception
      when Failure =>
         Put_Line ("  failure");
   end;

   Put_Line ("nonlimited type");
   declare
      A : Copied'Class := Of_Copied (21);
      B : Copied'Class := Constant_Copied (Copied (A));
   begin
      Put_Line ("  have" & A.N'Image & B.N'Image);
   end;

   Put_Line ("end");
end Class_Wide;
