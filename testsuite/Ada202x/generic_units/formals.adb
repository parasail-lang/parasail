--  Kinds of generic formal parameters

with Report;
use Report;
procedure Formals is
   type Color is (Red, Green, Blue);
   subtype Cool is Color range Green .. Blue;
   generic
      type E is (<>);
      with function Img (X : E) return String is <>;
      with procedure Out_Line (S : String) is Comment;
   package Enum_IO is
      procedure Put (X : E);
      procedure All_Of;
      Default_Width : Integer := 0;
   end Enum_IO;
   package body Enum_IO is
      procedure Put (X : E) is
      begin
         Out_Line (Img (X) & E'Image (X) & Integer'Image (E'Pos (X)));
      end Put;
      procedure All_Of is
      begin
         for I in E loop
            Put (I);
         end loop;
         Out_Line (E'Image (E'First) & E'Image (E'Last));
      end All_Of;
   end Enum_IO;
   function Img (X : Color) return String is
   begin
      return "c:";
   end Img;
   function II (X : Integer) return String is
   begin
      return "i:";
   end II;
   package CIO is new Enum_IO (Color);
   package Cool_IO is new Enum_IO (Cool, Out_Line => Comment);
   subtype Sm is Integer range 3 .. 5;
   package IIO is new Enum_IO (E => Sm, Img => II);
   generic
      type T is private;
   procedure Swap (A, B : in out T);
   procedure Swap (A, B : in out T) is
      Tmp : T := A;
   begin
      A := B;
      B := Tmp;
   end Swap;
   procedure ISwap is new Swap (Integer);
   procedure CSwap is new Swap (T => Color);
   generic
      type T is private;
      Zero : T;
      with function "+" (L, R : T) return T is <>;
      type Arr is array (Integer range <>) of T;
   function Sum (A : Arr) return T;
   function Sum (A : Arr) return T is
      R : T := Zero;
   begin
      for I in A'Range loop
         R := R + A (I);
      end loop;
      return R;
   end Sum;
   type IA is array (Integer range <>) of Integer;
   function ISum is new Sum (Integer, 0, "+", IA);
   generic
      Cnt : in out Integer;
   package Bump is
      procedure Go;
   end Bump;
   package body Bump is
      procedure Go is
      begin
         Cnt := Cnt + 1;
      end Go;
   end Bump;
   Var : Integer := 7;
   package BV is new Bump (Var);
   X : Integer := 1;
   Y : Integer := 2;
   C1 : Color := Red;
   C2 : Color := Blue;
begin
   CIO.Put (Green);
   CIO.All_Of;
   Cool_IO.All_Of;
   IIO.All_Of;
   ISwap (X, Y);
   CSwap (C1, C2);
   CSwap (A => C1, B => C2);
   CSwap (C1, C2);
   Comment (Integer'Image (X) & Integer'Image (Y) & Color'Image (C1));
   Comment (Integer'Image (ISum ((1, 2, 3, 4))));
   BV.Go;
   BV.Go;
   Comment (Integer'Image (Var));
end Formals;
