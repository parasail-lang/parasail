with Ada.Text_IO; use Ada.Text_IO;
with Counters; use Counters;
--  Values of access-to-protected-subprogram types, RM 3.10.2 (32)
procedure Values is
   type Change is access protected procedure (By : Integer := 1);
   type Reader is access protected function return Integer;
   type Mapper is access protected function (N : Integer) return Integer;
   type Exchange is access protected procedure
     (N : in out Integer; Old : out Integer);

   type Pair is record
      First  : Counter (1);
      Second : Counter (2);
   end record;

   type Table is array (Positive range <>) of Change;

   C : Counter (10);
   P : Pair;

   procedure Repeat
     (Times : Positive; Action : access protected procedure (N : Integer)) is
   begin
      for I in 1 .. Times loop
         Action (I);
      end loop;
   end Repeat;

   function Make return Counters.Change is
   begin
      return Result : constant Counters.Change :=
        Total.Add'Access;
   end Make;

   type Counter_Ptr is access Counter;
   Ptr : constant Counter_Ptr := new Counter (7);
   Via_Ptr : constant Change := Ptr.Add'Access;

   T : constant Table :=
     (Total.Add'Access, C.Add'Access, P.First.Add'Access, P.Second.Add'Access);
   M : constant Mapper := Total.Scaled'Access;
   E : constant Exchange := C.Add_Get'Access;
   R : Reader := Total.Value'Access;
   N : Integer := 5;
   Old : Integer;
begin
   Adder.all (3);
   Make.all (By => 4);
   Adder.all;
   Put_Line (R.all'Image & M (10)'Image);
   for I in T'Range loop
      T (I) (100 * I);
   end loop;
   Put_Line (Total.Value'Image & C.Value'Image & P.First.Value'Image
             & P.Second.Value'Image);
   E (N, Old);
   Put_Line (N'Image & Old'Image);
   Repeat (3, C.Add'Access);
   Repeat (4, Total.Add'Access);
   R := C.Value'Access;
   Put_Line (R.all'Image & Total.Value'Image);
   Via_Ptr.all;
   Put_Line (Ptr.Value'Image);
   R := null;
   begin
      N := R.all;
   exception
      when Constraint_Error => Put_Line ("null");
   end;
end Values;
