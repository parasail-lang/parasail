package body Interfaces is

   function Shift_Left
     (Value : Unsigned_8; Amount : Natural) return Unsigned_8 is
     (if Amount >= 8 then 0 else Value * 2 ** Amount);

   function Shift_Right
     (Value : Unsigned_8; Amount : Natural) return Unsigned_8 is
     (if Amount >= 8 then 0 else Value / 2 ** Amount);

   function Shift_Right_Arithmetic
     (Value : Unsigned_8; Amount : Natural) return Unsigned_8 is
      Result : Unsigned_8 := Shift_Right (Value, Amount);
   begin
      if Value >= 2 ** 7 then
         --  Copy the sign bit
         if Amount >= 8 then
            Result := Unsigned_8'Last;
         else
            Result := Result or
              (Unsigned_8'Last - Shift_Right (Unsigned_8'Last, Amount));
         end if;
      end if;
      return Result;
   end Shift_Right_Arithmetic;

   function Rotate_Left
     (Value : Unsigned_8; Amount : Natural) return Unsigned_8 is
     (Shift_Left (Value, Amount mod 8)
        or Shift_Right (Value, 8 - Amount mod 8));

   function Rotate_Right
     (Value : Unsigned_8; Amount : Natural) return Unsigned_8 is
     (Shift_Right (Value, Amount mod 8)
        or Shift_Left (Value, 8 - Amount mod 8));

   function Shift_Left
     (Value : Unsigned_16; Amount : Natural) return Unsigned_16 is
     (if Amount >= 16 then 0 else Value * 2 ** Amount);

   function Shift_Right
     (Value : Unsigned_16; Amount : Natural) return Unsigned_16 is
     (if Amount >= 16 then 0 else Value / 2 ** Amount);

   function Shift_Right_Arithmetic
     (Value : Unsigned_16; Amount : Natural) return Unsigned_16 is
      Result : Unsigned_16 := Shift_Right (Value, Amount);
   begin
      if Value >= 2 ** 15 then
         --  Copy the sign bit
         if Amount >= 16 then
            Result := Unsigned_16'Last;
         else
            Result := Result or
              (Unsigned_16'Last - Shift_Right (Unsigned_16'Last, Amount));
         end if;
      end if;
      return Result;
   end Shift_Right_Arithmetic;

   function Rotate_Left
     (Value : Unsigned_16; Amount : Natural) return Unsigned_16 is
     (Shift_Left (Value, Amount mod 16)
        or Shift_Right (Value, 16 - Amount mod 16));

   function Rotate_Right
     (Value : Unsigned_16; Amount : Natural) return Unsigned_16 is
     (Shift_Right (Value, Amount mod 16)
        or Shift_Left (Value, 16 - Amount mod 16));

   function Shift_Left
     (Value : Unsigned_32; Amount : Natural) return Unsigned_32 is
     (if Amount >= 32 then 0 else Value * 2 ** Amount);

   function Shift_Right
     (Value : Unsigned_32; Amount : Natural) return Unsigned_32 is
     (if Amount >= 32 then 0 else Value / 2 ** Amount);

   function Shift_Right_Arithmetic
     (Value : Unsigned_32; Amount : Natural) return Unsigned_32 is
      Result : Unsigned_32 := Shift_Right (Value, Amount);
   begin
      if Value >= 2 ** 31 then
         --  Copy the sign bit
         if Amount >= 32 then
            Result := Unsigned_32'Last;
         else
            Result := Result or
              (Unsigned_32'Last - Shift_Right (Unsigned_32'Last, Amount));
         end if;
      end if;
      return Result;
   end Shift_Right_Arithmetic;

   function Rotate_Left
     (Value : Unsigned_32; Amount : Natural) return Unsigned_32 is
     (Shift_Left (Value, Amount mod 32)
        or Shift_Right (Value, 32 - Amount mod 32));

   function Rotate_Right
     (Value : Unsigned_32; Amount : Natural) return Unsigned_32 is
     (Shift_Right (Value, Amount mod 32)
        or Shift_Left (Value, 32 - Amount mod 32));

   function Shift_Left
     (Value : Unsigned_64; Amount : Natural) return Unsigned_64 is
     (if Amount >= 64 then 0 else Value * 2 ** Amount);

   function Shift_Right
     (Value : Unsigned_64; Amount : Natural) return Unsigned_64 is
     (if Amount >= 64 then 0 else Value / 2 ** Amount);

   function Shift_Right_Arithmetic
     (Value : Unsigned_64; Amount : Natural) return Unsigned_64 is
      Result : Unsigned_64 := Shift_Right (Value, Amount);
   begin
      if Value >= 2 ** 63 then
         --  Copy the sign bit
         if Amount >= 64 then
            Result := Unsigned_64'Last;
         else
            Result := Result or
              (Unsigned_64'Last - Shift_Right (Unsigned_64'Last, Amount));
         end if;
      end if;
      return Result;
   end Shift_Right_Arithmetic;

   function Rotate_Left
     (Value : Unsigned_64; Amount : Natural) return Unsigned_64 is
     (Shift_Left (Value, Amount mod 64)
        or Shift_Right (Value, 64 - Amount mod 64));

   function Rotate_Right
     (Value : Unsigned_64; Amount : Natural) return Unsigned_64 is
     (Shift_Right (Value, Amount mod 64)
        or Shift_Left (Value, 64 - Amount mod 64));

end Interfaces;
