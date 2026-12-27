--  Mistakes in calling the run-time library from a subprogram with the aspect
--  Global.  The aspects of the library are those of the RM.
with Ada.Calendar;
with Ada.Containers.Vectors;
with Ada.Numerics.Float_Random;
with Ada.Text_IO;
procedure Library_Calls is
   package Ints is new Ada.Text_IO.Integer_IO (Integer);
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   use type Ada.Containers.Count_Type;

   Log : Ada.Text_IO.File_Type;
   Gen : Ada.Numerics.Float_Random.Generator;
   V   : Vectors.Vector;

   procedure Nothing with Global => null;
   procedure Nothing is
   begin
      Ada.Text_IO.Put_Line ("Hello");                      --  ERROR
      Ints.Put (5);                                        --  ERROR
   end Nothing;

   --  The default values of Width and Base are variables of Ints
   procedure Put_Log with Global => (in out Log);
   procedure Put_Log is
   begin
      Ints.Put (Log, 5);                                   --  ERROR
      Ints.Put (Log, 5, Width => 1, Base => 10);
   end Put_Log;

   procedure Wrong_Name (File : Ada.Text_IO.File_Type)
     with Global => overriding in out Log;                 --  ERROR
   procedure Wrong_Name (File : Ada.Text_IO.File_Type) is null;

   procedure Read_All with Global => in all;
   procedure Read_All is
      Col : constant Ada.Text_IO.Count := Ada.Text_IO.Col;
   begin
      Ada.Text_IO.Set_Col (Col + 1);                       --  ERROR
   end Read_All;

   function Column return Ada.Text_IO.Count with Global => null;
   function Column return Ada.Text_IO.Count is
     (Ada.Text_IO.Col);                                    --  ERROR

   procedure Read_Log with Global => (in Log; in out synchronized);
   procedure Read_Log is
   begin
      if Ada.Text_IO.Is_Open (Log) then
         Ada.Text_IO.Put_Line (Log, "Hello");              --  ERROR
      end if;
   end Read_Log;

   function Toss return Float with Global => in out synchronized;
   function Toss return Float is
     (Ada.Numerics.Float_Random.Random (Gen));             --  ERROR

   function Year return Integer with Global => null;
   function Year return Integer is
     (Ada.Calendar.Year (Ada.Calendar.Clock));             --  ERROR

   function Count return Natural with Global => null;
   function Count return Natural is
     (Natural (V.Length));                                 --  ERROR

   function First (C : Vectors.Cursor) return Integer with Global => null;
   function First (C : Vectors.Cursor) return Integer is
     (Vectors.Element (C));                                --  ERROR
begin
   Nothing;
end Library_Calls;
