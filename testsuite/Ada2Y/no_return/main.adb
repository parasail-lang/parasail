--  Nonreturning subprograms (RM 6.5.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   Fatal : exception;

   procedure Fail (Why : String) with No_Return;
   procedure Fail (Why : String) is
   begin
      Put_Line ("Fail: " & Why);
      if Why'Length > 3 then
         raise Fatal;
      end if;
   end Fail;

   procedure By_Pragma;
   pragma No_Return (By_Pragma);
   procedure By_Pragma is
   begin
      Put_Line ("By_Pragma");
   end By_Pragma;

   function Half (N : Integer) return Integer is
   begin
      if N mod 2 = 0 then
         return N / 2;
      end if;
      Fail ("odd");
   end Half;

   function Error (N : Integer) return Integer with No_Return;
   function Error (N : Integer) return Integer is
   begin
      if N > 1 then
         return Error (N - 1);
      end if;
      return raise Fatal;
   end Error;

   package Shapes is
      type Shape is tagged null record;
      procedure Stop (X : Shape) with No_Return;
      type Circle is new Shape with null record;
      overriding procedure Stop (X : Circle) with No_Return;
   end Shapes;

   package body Shapes is
      procedure Stop (X : Shape) is
      begin
         Put_Line ("Stop Shape");
      end Stop;

      overriding procedure Stop (X : Circle) is
      begin
         Put_Line ("Stop Circle");
         raise Fatal;
      end Stop;
   end Shapes;

   procedure Dispatch (X : Shapes.Shape'Class) is
   begin
      X.Stop;
      Put_Line ("Not reached");
   exception
      when Program_Error => Put_Line ("Program_Error");
      when Fatal => Put_Line ("Fatal");
   end Dispatch;

   generic
      type T is private;
   procedure Gen (X : T) with No_Return;
   procedure Gen (X : T) is
   begin
      Put_Line ("Gen");
   end Gen;

   procedure Inst is new Gen (Integer);
   procedure Renamed (X : Integer) renames Inst;

   procedure Body_By_Renaming (X : Integer) with No_Return;
   procedure Body_By_Renaming (X : Integer) renames Inst;

   procedure May_Return with No_Return => 1 > 2;
   procedure May_Return is
   begin
      Put_Line ("May_Return");
   end May_Return;

   generic
      with procedure Action;
   procedure Show;
   procedure Show is
   begin
      Action;
      Put_Line ("Returned");
   exception
      when Program_Error => Put_Line ("Program_Error");
      when Fatal => Put_Line ("Fatal");
   end Show;

   procedure Call_1 is
   begin
      Fail ("bad");
   end Call_1;
   procedure Call_2 is
   begin
      Fail ("worse");
   end Call_2;
   procedure Call_3 is
   begin
      Put_Line (Half (8)'Image);
      Put_Line (Half (7)'Image);
   end Call_3;
   procedure Call_4 is
   begin
      Renamed (1);
   end Call_4;
   procedure Call_5 is
   begin
      Body_By_Renaming (1);
   end Call_5;
   procedure Call_6 is
   begin
      Put_Line (Error (3)'Image);
   end Call_6;

   procedure Show_1 is new Show (Call_1);
   procedure Show_2 is new Show (Call_2);
   procedure Show_3 is new Show (Call_3);
   procedure Show_4 is new Show (Call_4);
   procedure Show_5 is new Show (Call_5);
   procedure Show_6 is new Show (Call_6);
   procedure Show_7 is new Show (By_Pragma);
   procedure Show_8 is new Show (May_Return);

begin
   Show_1;
   Show_2;
   Show_3;
   Show_4;
   Show_5;
   Show_6;
   Show_7;
   Show_8;
   Dispatch (Shapes.Shape'(null record));
   Dispatch (Shapes.Circle'(null record));
end Main;
