with Ada.Text_IO; use Ada.Text_IO;
procedure Constant_Copies is
   --  Constants whose value is the expanded name of another constant

   package K is
      S : constant String := "abc";
      F : constant Float := 1.5;
      D : constant Duration := 0.25;
      type R is record
         A : Integer := 3;
         T : String (1 .. 2) := "xy";
      end record;
      C : constant R := (A => 4, T => "pq");
      type Arr is array (1 .. 3) of Float;
      V : constant Arr := (1.0, 2.0, 3.0);
      N : constant := 15;
      X : constant := 0.125;
   end K;

   package L is
      S : constant String := K.S;
      C : constant K.R := K.C;
      V : constant K.Arr := K.V;
      N : constant := K.N;
      function Get return String is (S & K.S);
   end L;

   S  : constant String := K.S;
   S2 : constant String := S;
   F  : constant Float := K.F;
   D  : constant Duration := K.D;
   C  : constant K.R := K.C;
   V  : constant K.Arr := K.V;
   N  : constant := K.N;
   X  : constant := K.X;
   M  : constant := L.N;
   type T is range 1 .. N;

   procedure Inner (P : String := S) is
      S3 : constant String := L.S;
      S4 : constant String := S;
      C2 : constant K.R := L.C;
      F2 : constant Float := F + K.F;
      function Deep return String is (S4 & S & S3 & C2.T);
   begin
      Put_Line (P & Deep & Integer (F2)'Image & C2.A'Image
        & Integer'Image (N + M));
      declare
         Q : constant K.Arr := L.V;
         W : constant K.Arr := Q;
      begin
         Put_Line (Integer'Image (Integer (Q (2) + W (3) + V (1))));
      end;
   end Inner;

   task type Printer;
   task body Printer is
      Z : constant String := K.S;
   begin
      Put_Line (Z & S & C.T);
   end Printer;

begin
   Inner;
   Inner (L.Get);
   Put_Line (S2 & T'Last'Image & C.A'Image
     & Boolean'Image (D = 0.25 and X = 0.125));
   for J in 1 .. 2 loop
      declare
         Z : constant K.R := K.C;
      begin
         Put_Line (Z.T & Z.A'Image);
      end;
   end loop;
   declare
      A : Printer;
   begin
      null;
   end;
end Constant_Copies;
