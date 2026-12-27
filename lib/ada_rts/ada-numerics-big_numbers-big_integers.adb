package body Ada.Numerics.Big_Numbers.Big_Integers is

   function Is_Valid (Arg : Big_Integer) return Boolean is
     (not (Arg.Value = null));

   function Val (Arg : Big_Integer) return Univ is
   begin
      if Arg.Value = null then
         raise Program_Error with "Big_Integer is not valid";
      end if;
      return Arg.Value;
   end Val;

   function Divisor (Arg : Big_Integer) return Univ is
   begin
      if Val (Arg) = 0 then
         raise Constraint_Error with "divide by zero";
      end if;
      return Arg.Value;
   end Divisor;

   function GCD (X, Y : Univ) return Univ
     with Import, External_Name => "#gcd_univ_int";
   --  Unlike a loop with "rem", this does not leave the intermediate values
   --  in the table of large values

   function "=" (L, R : Valid_Big_Integer) return Boolean is
     (Val (L) = Val (R));
   function "<" (L, R : Valid_Big_Integer) return Boolean is
     (Val (L) < Val (R));
   function "<=" (L, R : Valid_Big_Integer) return Boolean is
     (Val (L) <= Val (R));
   function ">" (L, R : Valid_Big_Integer) return Boolean is
     (Val (L) > Val (R));
   function ">=" (L, R : Valid_Big_Integer) return Boolean is
     (Val (L) >= Val (R));

   function To_Big_Integer (Arg : Integer) return Valid_Big_Integer is
     (Value => Integer'Pos (Arg));

   function To_Integer (Arg : Valid_Big_Integer) return Integer is
   begin
      if Val (Arg) < Integer'Pos (Integer'First)
        or else Arg.Value > Integer'Pos (Integer'Last)
      then
         raise Constraint_Error with "Big_Integer is not in range";
      end if;
      return Integer'Val (Arg.Value);
   end To_Integer;

   package body Signed_Conversions is

      function To_Big_Integer (Arg : Int) return Valid_Big_Integer is
        (Value => Int'Pos (Arg));

      function From_Big_Integer (Arg : Valid_Big_Integer) return Int is
      begin
         if Val (Arg) < Int'Pos (Int'First)
           or else Arg.Value > Int'Pos (Int'Last)
         then
            raise Constraint_Error with "Big_Integer is not in range";
         end if;
         return Int'Val (Arg.Value);
      end From_Big_Integer;

   end Signed_Conversions;

   package body Unsigned_Conversions is

      function To_Big_Integer (Arg : Int) return Valid_Big_Integer is
        (Value => Int'Pos (Arg));

      function From_Big_Integer (Arg : Valid_Big_Integer) return Int is
      begin
         if Val (Arg) < Int'Pos (Int'First)
           or else Arg.Value > Int'Pos (Int'Last)
         then
            raise Constraint_Error with "Big_Integer is not in range";
         end if;
         return Int'Val (Arg.Value);
      end From_Big_Integer;

   end Unsigned_Conversions;

   ----------------------------
   -- Conversions of strings --
   ----------------------------

   Digit_Chars : constant String := "0123456789ABCDEF";

   function Decimal (Value : Univ) return String is
   --  Return the image without the leading blank.  Value is not negative.
      Image : constant String := Standard."from_univ" (Univ'Image (Value));
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Based_Digits (Value : Univ; Base : Number_Base) return String is
   --  Return the digits of Value, which is not negative.  Divide by a large
   --  power of Base, so that there are few intermediate values.
      Chunk  : constant := 14;  --  16 ** 14 fits in an Integer
      Scale  : constant Univ := Integer'Pos (Base) ** Chunk;
      Rest   : Univ := Value;
      Word   : Integer;
      Result : String (1 .. 4 * Univ'Image (Value)'Length + Chunk);
      First  : Positive := Result'Last + 1;
   begin
      loop
         Word := Integer'Val (Rest rem Scale);
         Rest := Rest / Scale;
         for I in 1 .. Chunk loop
            exit when Rest = 0 and then Word = 0 and then First <= Result'Last;
            First := First - 1;
            Result (First) := Digit_Chars (Word rem Base + 1);
            Word := Word / Base;
         end loop;
         exit when Rest = 0;
      end loop;
      return Result (First .. Result'Last);
   end Based_Digits;

   function To_String
     (Arg : Valid_Big_Integer; Width : Field := 0; Base : Number_Base := 10)
      return String
   is
      Digit_Str : constant String :=
        (if Base = 10 then Decimal (abs Val (Arg))
         else Based_Digits (abs Val (Arg), Base));
      Prefix : constant String :=
        (if Arg.Value < 0 then "-" else "")
          & (if Base = 10 then "" else Decimal (Integer'Pos (Base)) & "#");
      Length : constant Positive :=
        Prefix'Length + Digit_Str'Length + (if Base = 10 then 0 else 1);
      Result : String (1 .. Integer'Max (Width, Length)) := (others => ' ');
      Next   : Positive := Result'Last - Length + 1;
   begin
      Result (Next .. Next + Prefix'Length - 1) := Prefix;
      Next := Next + Prefix'Length;
      Result (Next .. Next + Digit_Str'Length - 1) := Digit_Str;
      if Base /= 10 then
         Result (Result'Last) := '#';
      end if;
      return Result;
   end To_String;

   function Image_Text (Arg : Big_Integer)
     return A2X.Core.Univ_String.Univ_String is
     (Standard."to_univ"
        ((if Val (Arg) < 0 then "#" else "# ") & To_String (Arg)));

   function From_String (Arg : String) return Valid_Big_Integer is
      Pos : Integer := Arg'First;
      Last : Integer := Arg'Last;
      Start : Integer;
      Base : Univ := 10;
      Is_Negative : Boolean := False;
      Result : Univ;

      procedure Bad is
      begin
         raise Constraint_Error with "bad input for a Big_Integer";
      end Bad;

      procedure Skip_Digits (Radix : Number_Base) is
      --  Skip digits with single underlines between them
         Was_Digit : Boolean := False;
         Digit : Integer;
      begin
         loop
            exit when Pos > Last;
            case Arg (Pos) is
               when '0' .. '9' =>
                  Digit := Character'Pos (Arg (Pos)) - Character'Pos ('0');
               when 'a' .. 'f' =>
                  Digit :=
                    Character'Pos (Arg (Pos)) - Character'Pos ('a') + 10;
               when 'A' .. 'F' =>
                  Digit :=
                    Character'Pos (Arg (Pos)) - Character'Pos ('A') + 10;
               when '_' =>
                  Digit := -1;
               when others =>
                  exit;
            end case;
            if Digit < 0 then
               if not Was_Digit then
                  Bad;
               end if;
               Was_Digit := False;
            else
               exit when Digit >= Radix;
               Was_Digit := True;
            end if;
            Pos := Pos + 1;
         end loop;
         if not Was_Digit then
            Bad;
         end if;
      end Skip_Digits;

      function Number (S : String) return Univ is
        (Univ'Value (Standard."to_univ" (S)));
   begin
      while Pos <= Last and then Arg (Pos) in ' ' | Character'Val (9) loop
         Pos := Pos + 1;
      end loop;
      while Last > Pos and then Arg (Last) = ' ' loop
         Last := Last - 1;
      end loop;

      if Pos <= Last and then Arg (Pos) in '+' | '-' then
         Is_Negative := Arg (Pos) = '-';
         Pos := Pos + 1;
      end if;

      Start := Pos;
      Skip_Digits (Radix => 10);
      Result := Number (Arg (Start .. Pos - 1));

      if Pos <= Last and then Arg (Pos) = '#' then
         Base := Result;
         if Base < 2 or else Base > 16 then
            Bad;
         end if;
         Pos := Pos + 1;
         Skip_Digits (Radix => Integer'Val (Base));
         if Pos > Last or else Arg (Pos) /= '#' then
            Bad;
         end if;
         Result := Number (Arg (Start .. Pos));
         Pos := Pos + 1;
      end if;

      if Pos <= Last and then Arg (Pos) in 'e' | 'E' then
         Pos := Pos + 1;
         if Pos <= Last and then Arg (Pos) = '+' then
            Pos := Pos + 1;
         end if;
         Start := Pos;
         Skip_Digits (Radix => 10);
         if not (Result = 0) then
            Result := Result * Base ** Number (Arg (Start .. Pos - 1));
         end if;
      end if;

      if Pos <= Last then
         Bad;
      end if;
      return (Value => (if Is_Negative then -Result else Result));
   end From_String;

   ----------------
   -- Arithmetic --
   ----------------

   function "+" (L : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L));
   function "-" (L : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => -Val (L));
   function "abs" (L : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => abs Val (L));

   function "+" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) + Val (R));
   function "-" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) - Val (R));
   function "*" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) * Val (R));
   function "/" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) / Divisor (R));
   function "mod" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) mod Divisor (R));
   function "rem" (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (Value => Val (L) rem Divisor (R));

   function "**" (L : Valid_Big_Integer; R : Natural)
     return Valid_Big_Integer is
   begin
      if R < 2 ** 31 then
         return (Value => Val (L) ** Integer'Pos (R));
      elsif abs Val (L) > 1 then
         raise Storage_Error with "integer has too many digits";
      else
         return (Value => (if R rem 2 = 0 then abs L.Value else L.Value));
      end if;
   end "**";

   function Min (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (if L <= R then L else R);
   function Max (L, R : Valid_Big_Integer) return Valid_Big_Integer is
     (if L >= R then L else R);

   function Greatest_Common_Divisor
     (L, R : Valid_Big_Integer) return Big_Positive is
     (Value => GCD (Divisor (L), Divisor (R)));

end Ada.Numerics.Big_Numbers.Big_Integers;
