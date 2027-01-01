with Ada.Text_IO; use Ada.Text_IO;
with Shapes; use Shapes;
--  Assignment to the whole object of a class-wide in out or out parameter,
--  or by an operation to which a call with the parameter dispatches
procedure Main is
   Failure : exception;

   procedure Show (Label : String; S : Shape'Class) is
   begin
      Put_Line (Label & ":" & Image (S));
   end Show;

   procedure Set_It (S : in out Shape'Class; To : Integer) is
   begin
      Set (S, To);
      Show ("  in Set_It", S);
   end Set_It;

   procedure Twice (S : in out Shape'Class; To : Integer) is
   begin
      Set_It (S, To);
      Set_It (S, To + 1);
   end Twice;

   procedure Swap_Both (A, B : in out Shape'Class) is
   begin
      Swap (Shape (A), Shape (B));
   end Swap_Both;

   procedure Assign (A : in out Shape'Class; B : Shape'Class) is
   begin
      A := B;
   end Assign;

   procedure Assign_Out (A : out Shape'Class; B : Shape'Class) is
   begin
      A := B;
   end Assign_Out;

   procedure Set_And_Fail (S : in out Shape'Class; To : Integer) is
   begin
      Set (S, To);
      raise Failure;
   end Set_And_Fail;

   type Shape_Ptr is access all Shape'Class;
   type Circle_Ptr is access Circle;

   type Table is array (1 .. 3) of Circle;
   type Nested is record
      First : Shape;
      Rest  : Table;
   end record;

   A, B   : Shape;
   C, D   : aliased Circle;
   W      : Shape'Class := Shape'Class (C);
   N, N2  : Nested;
   P      : Shape_Ptr := C'Access;
   Q      : constant Circle_Ptr := new Circle;
   M      : Empty;
   Z      : Sized (3);

   --  The variable is changed, and used, while the call is active
   procedure Use_Global (S : in out Shape'Class) is
   begin
      Set (C, 77);
      Show ("  parameter", S);
      Set (S, 78);
      Show ("  variable", C);
      C.Radius := 5;
      Show ("  parameter", S);
   end Use_Global;
begin
   Set_It (A, 1);   Show ("A", A);
   Set_It (C, 2);   Show ("C", C);
   Twice (A, 3);    Show ("A", A);
   Twice (C, 5);    Show ("C", C);
   Show ("P", P.all);

   Set (B, 9);
   Swap_Both (A, B);
   Show ("A", A);   Show ("B", B);
   Set (D, 10);
   Swap_Both (C, D);          --  only the components of Shape
   Show ("C", C);   Show ("D", D);

   Assign (A, B);       Show ("A", A);
   Assign_Out (C, D);   Show ("C", C);
   Set (B, 11);
   Set (D, 12);
   Show ("A", A);   Show ("C", C);

   begin
      Set_And_Fail (C, 13);
   exception
      when Failure => Show ("after exception C", C);
   end;
   begin
      Assign (A, D);
   exception
      when Constraint_Error => Show ("tags differ, A", A);
   end;

   Set_It (W, 14);    Show ("W", W);
   Assign (W, D);     Show ("W", W);
   Set (D, 15);       Show ("W", W);

   Set_It (N.First, 16);
   for I in N.Rest'Range loop
      Set_It (N.Rest (I), 20 + I);
   end loop;
   Show ("N.First", N.First);
   Show ("N.Rest (2)", N.Rest (2));
   N2 := N;
   Set_It (N.Rest (2), 30);
   Show ("N2.Rest (2)", N2.Rest (2));
   Show ("N.Rest (2)", N.Rest (2));

   Set_It (Q.all, 40);   Show ("Q.all", Q.all);
   Set_It (P.all, 41);   Show ("C", C);
   C := D;               Show ("P.all", P.all);
   P.all := Shape'Class (Q.all);   Show ("C", C);

   Use_Global (C);       Show ("C", C);

   declare
      procedure Clear_It (E : in out Empty'Class) is
      begin
         Clear (E);
      end Clear_It;
      procedure Fill_It (S : in out Sized'Class) is
      begin
         Fill (S, 'x');
      end Fill_It;
   begin
      Clear_It (M);
      Fill_It (Z);
      Put_Line (Z.Text);
   end;
end Main;
