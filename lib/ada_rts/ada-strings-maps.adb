package body Ada.Strings.Maps is

   function To_Set (Ranges : in Character_Ranges) return Character_Set is
      Result : Character_Set;
   begin
      for I in Ranges'Range loop
         for C in Ranges (I).Low .. Ranges (I).High loop
            Result.Table (C) := True;
         end loop;
      end loop;
      return Result;
   end To_Set;

   function To_Set (Span : in Character_Range) return Character_Set is
      Result : Character_Set;
   begin
      for C in Span.Low .. Span.High loop
         Result.Table (C) := True;
      end loop;
      return Result;
   end To_Set;

   function To_Set (Sequence : in Character_Sequence) return Character_Set is
      Result : Character_Set;
   begin
      for I in Sequence'Range loop
         Result.Table (Sequence (I)) := True;
      end loop;
      return Result;
   end To_Set;

   function To_Set (Singleton : in Character) return Character_Set is
      Result : Character_Set;
   begin
      Result.Table (Singleton) := True;
      return Result;
   end To_Set;

   function To_Ranges (Set : in Character_Set) return Character_Ranges is
      Result : Character_Ranges (1 .. 128);
      Last   : Natural := 0;
      Inside : Boolean := False;
   begin
      for C in Character loop
         if Set.Table (C) then
            if not Inside then
               Last := Last + 1;
               Result (Last).Low := C;
            end if;
            Result (Last).High := C;
         end if;
         Inside := Set.Table (C);
      end loop;
      return Result (1 .. Last);
   end To_Ranges;

   function To_Sequence (Set : in Character_Set) return Character_Sequence is
      Result : String (1 .. 256);
      Last   : Natural := 0;
   begin
      for C in Character loop
         if Set.Table (C) then
            Last := Last + 1;
            Result (Last) := C;
         end if;
      end loop;
      return Result (1 .. Last);
   end To_Sequence;

   function "=" (Left, Right : in Character_Set) return Boolean is
   begin
      for C in Character loop
         if Left.Table (C) /= Right.Table (C) then
            return False;
         end if;
      end loop;
      return True;
   end "=";

   function "not" (Right : in Character_Set) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := not Right.Table (C);
      end loop;
      return Result;
   end "not";

   function "and" (Left, Right : in Character_Set) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := Left.Table (C) and then Right.Table (C);
      end loop;
      return Result;
   end "and";

   function "or" (Left, Right : in Character_Set) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := Left.Table (C) or else Right.Table (C);
      end loop;
      return Result;
   end "or";

   function "xor" (Left, Right : in Character_Set) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := Left.Table (C) /= Right.Table (C);
      end loop;
      return Result;
   end "xor";

   function "-" (Left, Right : in Character_Set) return Character_Set is
      Result : Character_Set;
   begin
      for C in Character loop
         Result.Table (C) := Left.Table (C) and then not Right.Table (C);
      end loop;
      return Result;
   end "-";

   function Is_In
     (Element : in Character; Set : in Character_Set) return Boolean is
     (Set.Table (Element));

   function Is_Subset
     (Elements : in Character_Set; Set : in Character_Set) return Boolean is
   begin
      for C in Character loop
         if Elements.Table (C) and then not Set.Table (C) then
            return False;
         end if;
      end loop;
      return True;
   end Is_Subset;

   function Value
     (Map : in Character_Mapping; Element : in Character) return Character is
     (Character'Val (Character'Pos (Element) + Map.Offset (Element)));

   function To_Mapping
     (From, To : in Character_Sequence) return Character_Mapping is
      Result : Character_Mapping;
      Seen   : Character_Set;
   begin
      if From'Length /= To'Length then
         raise Translation_Error;
      end if;
      for I in From'Range loop
         if Seen.Table (From (I)) then
            raise Translation_Error;
         end if;
         Seen.Table (From (I)) := True;
         Result.Offset (From (I)) :=
           Character'Pos (To (To'First + (I - From'First)))
             - Character'Pos (From (I));
      end loop;
      return Result;
   end To_Mapping;

   function To_Domain
     (Map : in Character_Mapping) return Character_Sequence is
      Result : String (1 .. 256);
      Last   : Natural := 0;
   begin
      for C in Character loop
         if Map.Offset (C) /= 0 then
            Last := Last + 1;
            Result (Last) := C;
         end if;
      end loop;
      return Result (1 .. Last);
   end To_Domain;

   function To_Range
     (Map : in Character_Mapping) return Character_Sequence is
      Result : String (1 .. 256);
      Last   : Natural := 0;
   begin
      for C in Character loop
         if Map.Offset (C) /= 0 then
            Last := Last + 1;
            Result (Last) := Value (Map, C);
         end if;
      end loop;
      return Result (1 .. Last);
   end To_Range;

end Ada.Strings.Maps;
