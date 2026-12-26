--  Files of strings and matrices, and Data_Error

with Ada.Text_IO;
use Ada.Text_IO;
with Ada.Sequential_IO;
with Ada.Direct_IO;
procedure Elements2 is
   package SIO is new Ada.Sequential_IO (String);
   type A2 is array (1 .. 2, 1 .. 2) of Float;
   package AIO is new Ada.Direct_IO (A2);
   subtype Small is Integer range 1 .. 10;
   package II is new Ada.Sequential_IO (Integer);
   package IS1 is new Ada.Sequential_IO (Small);
   F : SIO.File_Type;
   S : String (1 .. 4);
   G : AIO.File_Type;
   M : A2;
   I : II.File_Type;
   J : IS1.File_Type;
   K : Small;
begin
   SIO.Create (F, Name => "Elementelements2.tmp");
   SIO.Write (F, "abcd");
   SIO.Write (F, "xy");
   SIO.Reset (F, SIO.In_File);
   SIO.Read (F, S);
   Put_Line (S);
   begin
      SIO.Read (F, S);
      Put_Line ("bad");
   exception
      when SIO.Data_Error =>
         Put_Line ("data");
      when Constraint_Error =>
         Put_Line ("constraint");
   end;
   SIO.Delete (F);
   AIO.Create (G, Name => "elements2a.tmp");
   AIO.Write (G, ((1.0, 2.0), (3.0, 4.0)));
   AIO.Set_Index (G, 1);
   AIO.Read (G, M);
   Put_Line (M (2, 1)'Image);
   AIO.Delete (G);
   II.Create (I, Name => "elements3.tmp");
   II.Write (I, 7);
   II.Write (I, 77);
   II.Close (I);
   IS1.Open (J, IS1.In_File, "elements3.tmp");
   IS1.Read (J, K);
   Put_Line (K'Image);
   begin
      IS1.Read (J, K);
      Put_Line ("bad");
   exception
      when IS1.Data_Error =>
         Put_Line ("data");
   end;
   IS1.Delete (J);
end Elements2;
