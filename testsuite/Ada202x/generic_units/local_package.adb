--  A local package that is not generic

with Report;
use Report;
procedure Local_Package is
   package IO is
      type T is private;
      type E is (A, B);
      procedure Show (X : Integer; Y : T);
      function Mk return T;
      Q : constant T;
      Ex : exception;
      procedure Twice (I : in out Integer);
      procedure Oops;
   private
      type T is record
         V : Integer := 3;
      end record;
      Q : constant T := (V => 9);
   end IO;
   package body IO is
      Cnt : Integer := 0;
      procedure Show (X : Integer; Y : T) is
      begin
         Cnt := Cnt + 1;
         Comment (Integer'Image (X + Y.V) & Integer'Image (Cnt));
      end Show;
      function Mk return T is
      begin
         return (V => 5);
      end Mk;
      procedure Twice (I : in out Integer) is
      begin
         I := I * 2;
      end;
      procedure Oops is
      begin
         raise Ex;
      end;
   begin
      Cnt := 10;
   end IO;
   Obj : IO.T;
   K : Integer := 4;
   procedure R (I : in out Integer) renames IO.Twice;
begin
   IO.Show (1, Obj);
   Obj := IO.Mk;
   IO.Show (1, Obj);
   IO.Show (1, IO.Q);
   R (K);
   Comment (Integer'Image (K) & IO.E'Image (IO.B));
   begin
      IO.Oops;
   exception
      when IO.Ex =>
         Comment ("ex");
   end;
end Local_Package;
