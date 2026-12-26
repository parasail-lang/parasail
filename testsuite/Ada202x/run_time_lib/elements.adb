--  Ada.Sequential_IO and Ada.Direct_IO

with Ada.Text_IO;
use Ada.Text_IO;
with Ada.Sequential_IO;
with Ada.Direct_IO;
with Sequential_IO;
procedure Elements is
   type R is record
      A : Integer;
      S : String (1 .. 3);
      F : Float;
   end record;
   type C is (Red, Green);
   package RIO is new Ada.Sequential_IO (R);
   package IIO is new Ada.Direct_IO (Integer);
   package CIO is new Sequential_IO (C);
   F : RIO.File_Type;
   G : IIO.File_Type;
   H : CIO.File_Type;
   Z : R;
   I : Integer;
   X : C;
begin
   RIO.Create (F, RIO.Out_File, "elements.tmp");
   RIO.Write (F, (1, "abc", 2.5));
   RIO.Write (F, (2, "xyz", 0.5));
   RIO.Reset (F, RIO.In_File);
   while not RIO.End_Of_File (F) loop
      RIO.Read (F, Z);
      Put_Line (Z.A'Image & Z.S & Z.F'Image);
   end loop;
   begin
      RIO.Read (F, Z);
   exception
      when RIO.End_Error =>
         Put_Line ("end");
   end;
   RIO.Close (F);
   RIO.Open (F, RIO.Append_File, "elements.tmp");
   RIO.Write (F, (3, "...", 1.0));
   RIO.Close (F);
   RIO.Open (F, RIO.In_File, "elements.tmp");
   for K in 1 .. 3 loop
      RIO.Read (F, Z);
   end loop;
   Put_Line (Z.S);
   RIO.Delete (F);
   IIO.Create (G);
   for K in 1 .. 5 loop
      IIO.Write (G, K * K);
   end loop;
   IIO.Read (G, I, 3);
   Put_Line (I'Image & IIO.Index (G)'Image & IIO.Size (G)'Image);
   IIO.Write (G, 77, 2);
   IIO.Read (G, I, 2);
   Put_Line (I'Image);
   IIO.Close (G);
   CIO.Create (H, Name => "elements2.tmp");
   CIO.Write (H, Green);
   CIO.Reset (H, CIO.In_File);
   CIO.Read (H, X);
   Put_Line (X'Image);
   begin
      CIO.Write (H, Red);
   exception
      when CIO.Mode_Error =>
         Put_Line ("mode");
   end;
   CIO.Delete (H);
end Elements;
