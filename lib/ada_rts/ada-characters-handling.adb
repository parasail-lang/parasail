package body Ada.Characters.Handling is

   function Pos (Item : Character) return Integer is (Character'Pos (Item));

   function Is_Control (Item : in Character) return Boolean is
     (Pos (Item) in 0 .. 31 | 127 .. 159);

   function Is_Graphic (Item : in Character) return Boolean is
     (not Is_Control (Item));

   function Is_Lower (Item : in Character) return Boolean is
     (Pos (Item) in 97 .. 122 | 223 .. 246 | 248 .. 255);

   function Is_Upper (Item : in Character) return Boolean is
     (Pos (Item) in 65 .. 90 | 192 .. 214 | 216 .. 222);

   function Is_Letter (Item : in Character) return Boolean is
     (Is_Lower (Item) or else Is_Upper (Item));

   function Is_Basic (Item : in Character) return Boolean is
     (Pos (Item) in 65 .. 90 | 97 .. 122
        | 198 | 208 | 222 | 223 | 230 | 240 | 254);

   function Is_Digit (Item : in Character) return Boolean is
     (Pos (Item) in 48 .. 57);

   function Is_Hexadecimal_Digit (Item : in Character) return Boolean is
     (Pos (Item) in 48 .. 57 | 65 .. 70 | 97 .. 102);

   function Is_Alphanumeric (Item : in Character) return Boolean is
     (Is_Letter (Item) or else Is_Digit (Item));

   function Is_Special (Item : in Character) return Boolean is
     (Is_Graphic (Item) and then not Is_Alphanumeric (Item));

   function Is_Line_Terminator (Item : in Character) return Boolean is
     (Pos (Item) in 10 .. 13 | 133);

   function Is_Mark (Item : in Character) return Boolean is (False);

   function Is_Other_Format (Item : in Character) return Boolean is
     (Pos (Item) = 173);

   function Is_Punctuation_Connector (Item : in Character) return Boolean is
     (Pos (Item) = 95);

   function Is_Space (Item : in Character) return Boolean is
     (Pos (Item) in 32 | 160);

   function Is_NFKC (Item : in Character) return Boolean is
     (Pos (Item) not in 160 | 168 | 170 | 175 | 178 | 179 | 180 | 181 | 184
        | 185 | 186 | 188 | 189 | 190);

   function To_Lower (Item : in Character) return Character is
     (if Is_Upper (Item) then Character'Val (Pos (Item) + 32) else Item);

   function To_Upper (Item : in Character) return Character is
     (if Is_Lower (Item) and then Pos (Item) not in 223 | 255
      then Character'Val (Pos (Item) - 32) else Item);

   --  The letters without diacritics for positions 192 to 255
   Basic_Letters : constant String (1 .. 64) :=
     "AAAAAA*CEEEEIIII*NOOOOO*OUUUUY**aaaaaa*ceeeeiiii*nooooo*ouuuuy*y";

   function To_Basic (Item : in Character) return Character is
   begin
      if Pos (Item) >= 192 and then Basic_Letters (Pos (Item) - 191) /= '*'
      then
         return Basic_Letters (Pos (Item) - 191);
      end if;
      return Item;
   end To_Basic;

   function To_Lower (Item : in String) return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_Lower (Item (Item'First + I - 1));
      end loop;
      return Result;
   end To_Lower;

   function To_Upper (Item : in String) return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_Upper (Item (Item'First + I - 1));
      end loop;
      return Result;
   end To_Upper;

   function To_Basic (Item : in String) return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_Basic (Item (Item'First + I - 1));
      end loop;
      return Result;
   end To_Basic;

   function Is_ISO_646 (Item : in Character) return Boolean is
     (Pos (Item) <= 127);

   function Is_ISO_646 (Item : in String) return Boolean is
   begin
      for I in Item'Range loop
         if not Is_ISO_646 (Item (I)) then
            return False;
         end if;
      end loop;
      return True;
   end Is_ISO_646;

   function To_ISO_646
     (Item : in Character; Substitute : in ISO_646 := ' ') return ISO_646 is
     (if Is_ISO_646 (Item) then Item else Substitute);

   function To_ISO_646
     (Item : in String; Substitute : in ISO_646 := ' ') return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_ISO_646 (Item (Item'First + I - 1), Substitute);
      end loop;
      return Result;
   end To_ISO_646;

end Ada.Characters.Handling;
