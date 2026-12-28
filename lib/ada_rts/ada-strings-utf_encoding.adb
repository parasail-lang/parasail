--  Ada.Strings.UTF_Encoding (RM A.4.11)

package body Ada.Strings.UTF_Encoding is

   function Starts_With (Item, Prefix : String) return Boolean is
     (Item'Length >= Prefix'Length
      and then Item (Item'First .. Item'First + (Prefix'Length - 1)) = Prefix);

   function Encoding
     (Item    : UTF_String;
      Default : Encoding_Scheme := UTF_8) return Encoding_Scheme is
     (if Starts_With (Item, BOM_8) then UTF_8
      elsif Starts_With (Item, BOM_16BE) then UTF_16BE
      elsif Starts_With (Item, BOM_16LE) then UTF_16LE
      else Default);

   function Code (Item : Wide_Wide_Character) return Natural is
   --  Return the position of a character that can be encoded
      Pos : constant Natural := Wide_Wide_Character'Pos (Item);
   begin
      if Pos in 16#D800# .. 16#DFFF# or else Pos > 16#10FFFF# then
         raise Encoding_Error with "invalid character";
      end if;
      return Pos;
   end Code;

   function To_UTF_8 (Item : Wide_Wide_String) return UTF_8_String is
      Result : UTF_8_String (1 .. 4 * Item'Length);
      Last   : Natural := 0;

      procedure Add (Byte : Natural) is
      begin
         Last := Last + 1;
         Result (Last) := Character'Val (Byte);
      end Add;

      Pos : Natural;
   begin
      for C of Item loop
         Pos := Code (C);
         if Pos < 16#80# then
            Add (Pos);
         elsif Pos < 16#800# then
            Add (16#C0# + Pos / 64);
            Add (16#80# + Pos mod 64);
         elsif Pos < 16#1_0000# then
            Add (16#E0# + Pos / 64**2);
            Add (16#80# + Pos / 64 mod 64);
            Add (16#80# + Pos mod 64);
         else
            Add (16#F0# + Pos / 64**3);
            Add (16#80# + Pos / 64**2 mod 64);
            Add (16#80# + Pos / 64 mod 64);
            Add (16#80# + Pos mod 64);
         end if;
      end loop;
      return Result (1 .. Last);
   end To_UTF_8;

   function To_UTF_16
     (Item : Wide_Wide_String; BOM : Boolean) return UTF_16_Wide_String
   is
      Result : UTF_16_Wide_String (1 .. 2 * Item'Length + 1);
      Last   : Natural := 0;

      procedure Add (Pos : Natural) is
      begin
         Last := Last + 1;
         Result (Last) := Wide_Character'Val (Pos);
      end Add;

      Pos : Natural;
   begin
      if BOM then
         Add (16#FEFF#);
      end if;
      for C of Item loop
         Pos := Code (C);
         if Pos < 16#1_0000# then
            Add (Pos);
         else
            Add (16#D800# + (Pos - 16#1_0000#) / 16#400#);
            Add (16#DC00# + (Pos - 16#1_0000#) mod 16#400#);
         end if;
      end loop;
      return Result (1 .. Last);
   end To_UTF_16;

   function To_UTF
     (Item : Wide_Wide_String; Scheme : Encoding_Scheme; BOM : Boolean)
      return UTF_String is
   begin
      if Scheme = UTF_8 then
         if BOM then
            return BOM_8 & To_UTF_8 (Item);
         else
            return To_UTF_8 (Item);
         end if;
      end if;
      declare
         Wide   : constant UTF_16_Wide_String := To_UTF_16 (Item, BOM);
         Result : UTF_String (1 .. 2 * Wide'Length);
         Pos    : Natural;
         High   : constant Natural := (if Scheme = UTF_16BE then 1 else 0);
      begin
         for I in Wide'Range loop
            Pos := Wide_Character'Pos (Wide (I));
            Result (2 * I - High) := Character'Val (Pos / 256);
            Result (2 * I - (1 - High)) := Character'Val (Pos mod 256);
         end loop;
         return Result;
      end;
   end To_UTF;

   procedure Bad_Sequence is
   begin
      raise Encoding_Error with "invalid sequence";
   end Bad_Sequence;

   function From_UTF_16 (Item : UTF_16_Wide_String) return Wide_Wide_String is
      Result : Wide_Wide_String (1 .. Item'Length);
      Last   : Natural := 0;
      I      : Natural := Item'First;
      Pos    : Natural;
   begin
      if Item'Length > 0 then
         Pos := Wide_Character'Pos (Item (I));
         if Pos = 16#FEFF# then
            I := I + 1;
         elsif Pos = 16#FFFE# then
            raise Encoding_Error with "wrong byte-order mark";
         end if;
      end if;
      while I <= Item'Last loop
         Pos := Wide_Character'Pos (Item (I));
         if Pos in 16#D800# .. 16#DBFF# then
            I := I + 1;
            if I > Item'Last
              or else Wide_Character'Pos (Item (I)) not in 16#DC00# .. 16#DFFF#
            then
               Bad_Sequence;
            end if;
            Pos := 16#1_0000# + (Pos - 16#D800#) * 16#400#
              + (Wide_Character'Pos (Item (I)) - 16#DC00#);
         elsif Pos in 16#DC00# .. 16#DFFF# or else Pos >= 16#FFFE# then
            Bad_Sequence;
         end if;
         Last := Last + 1;
         Result (Last) := Wide_Wide_Character'Val (Pos);
         I := I + 1;
      end loop;
      return Result (1 .. Last);
   end From_UTF_16;

   function From_UTF_8 (Item : UTF_8_String) return Wide_Wide_String is
      Result : Wide_Wide_String (1 .. Item'Length);
      Last   : Natural := 0;
      I      : Natural := Item'First;
      Pos    : Natural;
      More   : Natural;
   begin
      if Starts_With (Item, BOM_8) then
         I := I + 3;
      elsif Starts_With (Item, BOM_16BE) or else Starts_With (Item, BOM_16LE)
      then
         raise Encoding_Error with "wrong byte-order mark";
      end if;
      while I <= Item'Last loop
         Pos := Character'Pos (Item (I));
         More := 0;
         case Pos is
            when 0 .. 16#7F# =>
               null;
            when 16#C0# .. 16#DF# =>
               Pos := Pos - 16#C0#;
               More := 1;
            when 16#E0# .. 16#EF# =>
               Pos := Pos - 16#E0#;
               More := 2;
            when 16#F0# .. 16#F7# =>
               Pos := Pos - 16#F0#;
               More := 3;
            when others =>
               Bad_Sequence;
         end case;
         if More > Item'Last - I then
            Bad_Sequence;
         end if;
         for J in 1 .. More loop
            I := I + 1;
            if Character'Pos (Item (I)) not in 16#80# .. 16#BF# then
               Bad_Sequence;
            end if;
            Pos := Pos * 64 + (Character'Pos (Item (I)) - 16#80#);
         end loop;
         if Pos in 16#D800# .. 16#DFFF# or else Pos > 16#10FFFF# then
            Bad_Sequence;
         end if;
         Last := Last + 1;
         Result (Last) := Wide_Wide_Character'Val (Pos);
         I := I + 1;
      end loop;
      return Result (1 .. Last);
   end From_UTF_8;

   function From_UTF
     (Item : UTF_String; Scheme : Encoding_Scheme) return Wide_Wide_String is
   begin
      if Scheme = UTF_8 then
         return From_UTF_8 (Item);
      elsif Starts_With (Item, BOM_8) then
         raise Encoding_Error with "wrong byte-order mark";
      elsif Item'Length mod 2 /= 0 then
         raise Encoding_Error with "odd length";
      end if;
      declare
         Wide : UTF_16_Wide_String (1 .. Item'Length / 2);
         High : constant Natural := (if Scheme = UTF_16BE then 0 else 1);
         Base : Natural;
      begin
         for I in Wide'Range loop
            Base := Item'First + 2 * (I - 1);
            Wide (I) := Wide_Character'Val
              (256 * Character'Pos (Item (Base + High))
               + Character'Pos (Item (Base + (1 - High))));
         end loop;
         return From_UTF_16 (Wide);
      end;
   end From_UTF;

end Ada.Strings.UTF_Encoding;
