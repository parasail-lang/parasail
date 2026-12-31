--  Sizes of records and arrays.  They depend on the implementation, so this
--  only compares them.

with Ada.Text_IO; use Ada.Text_IO;
with System.Storage_Elements;
procedure Record_Sizes is
   use type System.Storage_Elements.Storage_Count;

   type Byte is mod 256 with Size => 8;
   type Bytes is array (Positive range <>) of Byte with Component_Size => 8;
   type Grid is array (Positive range <>, Positive range <>) of Character;

   type Small is record
      A : Integer := 1;
   end record;

   type Big is record
      S : String (1 .. 200) := (others => ' ');
      T : Small;
   end record;

   type Nested is array (1 .. 3) of Big;

   type Kind (Is_Long : Boolean := False; Length : Natural := 1) is record
      I : Integer := 0;
      case Is_Long is
         when True  => S : String (1 .. 1000) := (others => 'x');
         when False => null;
      end case;
   end record;

   type Var (Length : Natural) is record
      S : String (1 .. Length) := (others => 'v');
   end record;

   package Hidden is
      type Parent (B : Boolean := True) is private;
   private
      type Parent (B : Boolean := True) is record
         case B is
            when True  => S : String (1 .. 500) := (others => 'p');
            when False => F : Float := 5.0;
         end case;
      end record;
   end Hidden;

   type Derived is new Hidden.Parent;
   subtype Short is Hidden.Parent (False);

   Max : constant System.Storage_Elements.Storage_Count := 10;

   procedure Check (What : String; Condition : Boolean) is
   begin
      Put_Line (What & (if Condition then ": yes" else ": NO"));
   end Check;

   function New_Kind (Is_Long : Boolean) return Kind is
   begin
      Put_Line ("New_Kind");
      return (if Is_Long then (True, 1, 2, (others => 'y')) else (False, 1, 2));
   end New_Kind;

   A : Small;
   B : Big;
   N : Nested;
   K : Kind (False, 1);
   L : Kind (True, 1);
   V : Var (3);
   W : Var (300);
   X : Derived;
   Y : Short;
   G : Grid (1 .. 2, 1 .. 5) := (others => (others => 'g'));
   Data : Bytes (1 .. 10) := (others => 0);
begin
   Check ("a record is as large as its component", A'Size >= A.A'Size);
   Check ("a larger record", B'Size > A'Size and B'Size >= 201 * 8);
   Check ("an array of records", N'Size >= 3 * B'Size);
   Check ("the type", B'Size >= Big'Size and Big'Size >= 200 * 8);
   Check ("the storage elements",
          Big'Max_Size_In_Storage_Elements * 8 >= Big'Size);
   Check ("a variant", L'Size > K'Size and L'Size > 1000 * 8);
   Check ("no variant", K'Size < 1000 * 8);
   Check ("a string that depends on a discriminant", W'Size > V'Size);
   Check ("a private type", X'Size > Y'Size and Y'Size > 0);
   Check ("a constrained subtype", Short'Size < 500 * 8);
   Check ("two dimensions", G'Size = 80);
   Check ("the size of a function call, evaluated once",
          Kind'(New_Kind (True))'Size > 1000 * 8);

   --  These are universal integers
   Check ("a universal integer", Data'Size = Max * 8);
   Check ("the size of a type", Bytes'Component_Size = Max - 2);
   Check ("not larger", not (Data'Size > Max * 8));
   Check ("a record", B'Size > Max * 8);
end Record_Sizes;
