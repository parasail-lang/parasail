--  Nonblocking subprograms that use the run-time library (RM 9.5)
with Ada.Calendar;
with Ada.Containers.Generic_Array_Sort;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Exceptions;
with Ada.Integer_Text_IO;
with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Numerics.Elementary_Functions;
with Ada.Strings.Bounded;
with Ada.Strings.Fixed;
with Ada.Strings.Hash;
with Ada.Strings.Unbounded;
with Ada.Strings.Wide_Fixed;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;
procedure Library is
   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   package Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Integer, Ada.Strings.Hash, "=");
   package Sets is new Ada.Containers.Ordered_Sets (Integer);
   package Names is new Ada.Strings.Bounded.Generic_Bounded_Length (20);
   type Table is array (Positive range <>) of Integer;
   procedure Sort is new Ada.Containers.Generic_Array_Sort
     (Positive, Integer, Table);
   type Ref is access Integer;
   procedure Free is new Ada.Unchecked_Deallocation (Integer, Ref);

   function Summary (Text : String) return String with Nonblocking;
   function Summary (Text : String) return String is
      use Ada.Strings.Unbounded;
      use Ada.Numerics.Big_Numbers.Big_Integers;
      use type Ada.Calendar.Time;
      Start  : constant Ada.Calendar.Time := Ada.Calendar.Clock;
      Result : Unbounded_String;
      Counts : Maps.Map;
      Items  : Vectors.Vector;
      Seen   : Sets.Set;
      Data   : Table := (3, 1, 2);
      Large  : Big_Integer := 1;
      Name   : Names.Bounded_String := Names.To_Bounded_String ("total");
      R      : Ref := new Integer'(5);
      Image  : String (1 .. 4);
   begin
      for C of Text loop
         if Counts.Contains ((1 => C)) then
            Counts ((1 => C)) := Counts ((1 => C)) + 1;
         else
            Counts.Insert ((1 => C), 1);
         end if;
      end loop;
      for Position in Counts.Iterate loop
         Items.Append (Maps.Element (Position));
         Seen.Include (Maps.Element (Position));
      end loop;
      for X of Items loop
         Large := Large * To_Big_Integer (X);
      end loop;
      for X of reverse Seen loop
         Append (Result, X'Image);
      end loop;
      Sort (Data);
      for D of Data loop
         Append (Result, Ada.Strings.Fixed.Trim (D'Image, Ada.Strings.Both));
      end loop;
      Ada.Integer_Text_IO.Put (Image, R.all);
      Free (R);
      Names.Append (Name, "=");
      Append (Result, Image & Large'Image & " " & Names.To_String (Name));
      Append (Result, Integer'Image (Integer
        (Ada.Numerics.Elementary_Functions.Sqrt (16.0))));
      Append (Result, Natural'Image
        (Ada.Strings.Wide_Fixed.Index ("abc", "c")));
      if Ada.Calendar.Clock < Start then
         raise Constraint_Error;
      end if;
      return To_String (Result);
   exception
      when E : Constraint_Error =>
         return Ada.Exceptions.Exception_Message (E);
   end Summary;
begin
   Ada.Text_IO.Put_Line (Summary ("banana"));
end Library;
