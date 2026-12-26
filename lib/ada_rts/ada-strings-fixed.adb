package body Ada.Strings.Fixed is

   function Based_At_1 (Source : String) return String is
      subtype Result is String (1 .. Source'Length);
   begin
      return Result (Source);
   end Based_At_1;

   procedure Move
     (Source  : in String;
      Target  : out String;
      Drop    : in Truncation := Error;
      Justify : in Alignment := Left;
      Pad     : in Character := Space)
   is
      Old   : constant String := Source;
      --  Source and Target might overlap
      First : Integer := Old'First;
      Last  : Integer := Old'Last;
      Start : Integer;
   begin
      if Old'Length > Target'Length then
         case Drop is
            when Left =>
               First := Last - Target'Length + 1;
            when Right =>
               Last := First + Target'Length - 1;
            when Error =>
               --  Only padding can be removed
               case Justify is
                  when Left =>
                     Last := First + Target'Length - 1;
                     for I in Last + 1 .. Old'Last loop
                        if Old (I) /= Pad then
                           raise Length_Error;
                        end if;
                     end loop;
                  when Right =>
                     First := Last - Target'Length + 1;
                     for I in Old'First .. First - 1 loop
                        if Old (I) /= Pad then
                           raise Length_Error;
                        end if;
                     end loop;
                  when Center =>
                     raise Length_Error;
               end case;
         end case;
      end if;

      Start :=
        (case Justify is
            when Left   => Target'First,
            when Right  => Target'Last - (Last - First),
            when Center =>
              Target'First + (Target'Length - (Last - First + 1)) / 2);
      for I in Target'Range loop
         if I - Start in 0 .. Last - First then
            Target (I) := Old (First + (I - Start));
         else
            Target (I) := Pad;
         end if;
      end loop;
   end Move;

   ---------------
   -- Searching --
   ---------------

   function Search
     (Source, Pattern : String; From : Integer; Going : Direction)
      return Natural
   is
   --  From is where a match can start (or end, when going backward)
      function Matches (At_Index : Integer) return Boolean is
      begin
         for J in 0 .. Pattern'Length - 1 loop
            if Source (At_Index + J) /= Pattern (Pattern'First + J) then
               return False;
            end if;
         end loop;
         return True;
      end Matches;
   begin
      if Pattern'Length = 0 then
         raise Pattern_Error;
      end if;
      if Going = Forward then
         for I in From .. Source'Last - Pattern'Length + 1 loop
            if Matches (I) then
               return I;
            end if;
         end loop;
      else
         for I in reverse Source'First .. From - Pattern'Length + 1 loop
            if Matches (I) then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Search;

   procedure Check_From
     (Source : String; From : Positive; Going : Direction) is
   begin
      if (Going = Forward and then From < Source'First)
        or else (Going = Backward and then From > Source'Last)
      then
         raise Index_Error;
      end if;
   end Check_From;

   function Mapped (Source : String; Mapping : Maps.Character_Mapping)
     return String is
   --  Like Translate, but with the bounds of Source
      Result : String (Source'Range);
   begin
      for I in Source'Range loop
         Result (I) := Maps.Value (Mapping, Source (I));
      end loop;
      return Result;
   end Mapped;

   function Mapped
     (Source : String; Mapping : Maps.Character_Mapping_Function)
      return String is
      Result : String (Source'Range);
   begin
      for I in Source'Range loop
         Result (I) := Mapping (Source (I));
      end loop;
      return Result;
   end Mapped;

   function Index
     (Source  : in String;
      Pattern : in String;
      From    : in Positive;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
   begin
      if Pattern'Length > 0 and then Source'Length = 0 then
         return 0;
      end if;
      Check_From (Source, From, Going);
      return Search (Mapped (Source, Mapping), Pattern, From, Going);
   end Index;

   function Index
     (Source  : in String;
      Pattern : in String;
      From    : in Positive;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping_Function) return Natural is
   begin
      if Pattern'Length > 0 and then Source'Length = 0 then
         return 0;
      end if;
      Check_From (Source, From, Going);
      return Search (Mapped (Source, Mapping), Pattern, From, Going);
   end Index;

   function Index
     (Source  : in String;
      Pattern : in String;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
     (Search
        (Mapped (Source, Mapping), Pattern,
         (if Going = Forward then Source'First else Source'Last), Going));

   function Index
     (Source  : in String;
      Pattern : in String;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping_Function) return Natural is
     (Search
        (Mapped (Source, Mapping), Pattern,
         (if Going = Forward then Source'First else Source'Last), Going));

   function Search_Set
     (Source : String; Set : Maps.Character_Set; From : Integer;
      Test   : Membership; Going : Direction) return Natural is
   begin
      if Going = Forward then
         for I in From .. Source'Last loop
            if Maps.Is_In (Source (I), Set) = (Test = Inside) then
               return I;
            end if;
         end loop;
      else
         for I in reverse Source'First .. From loop
            if Maps.Is_In (Source (I), Set) = (Test = Inside) then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end Search_Set;

   function Index
     (Source : in String;
      Set    : in Maps.Character_Set;
      From   : in Positive;
      Test   : in Membership := Inside;
      Going  : in Direction := Forward) return Natural is
   begin
      if Source'Length = 0 then
         return 0;
      end if;
      Check_From (Source, From, Going);
      return Search_Set (Source, Set, From, Test, Going);
   end Index;

   function Index
     (Source : in String;
      Set    : in Maps.Character_Set;
      Test   : in Membership := Inside;
      Going  : in Direction := Forward) return Natural is
     (Search_Set
        (Source, Set,
         (if Going = Forward then Source'First else Source'Last),
         Test, Going));

   function Index_Non_Blank
     (Source : in String;
      From   : in Positive;
      Going  : in Direction := Forward) return Natural is
     (Index (Source, Maps.To_Set (Space), From, Outside, Going));

   function Index_Non_Blank
     (Source : in String; Going : in Direction := Forward) return Natural is
     (Index (Source, Maps.To_Set (Space), Outside, Going));

   function Count_Matches (Source, Pattern : String) return Natural is
      Result : Natural := 0;
      Next   : Integer := Source'First;
      Found  : Natural;
   begin
      loop
         Found := Search (Source, Pattern, Next, Forward);
         exit when Found = 0;
         Result := Result + 1;
         Next := Found + Pattern'Length;
      end loop;
      return Result;
   end Count_Matches;

   function Count
     (Source  : in String;
      Pattern : in String;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
     (Count_Matches (Mapped (Source, Mapping), Pattern));

   function Count
     (Source  : in String;
      Pattern : in String;
      Mapping : in Maps.Character_Mapping_Function) return Natural is
     (Count_Matches (Mapped (Source, Mapping), Pattern));

   function Count
     (Source : in String; Set : in Maps.Character_Set) return Natural is
      Result : Natural := 0;
   begin
      for I in Source'Range loop
         if Maps.Is_In (Source (I), Set) then
            Result := Result + 1;
         end if;
      end loop;
      return Result;
   end Count;

   procedure Find_Token
     (Source : in String;
      Set    : in Maps.Character_Set;
      From   : in Positive;
      Test   : in Membership;
      First  : out Positive;
      Last   : out Natural)
   is
      Start : Natural;
   begin
      if Source'Length /= 0 and then From not in Source'Range then
         raise Index_Error;
      end if;
      Start := Search_Set (Source, Set, From, Test, Forward);
      if Start = 0 then
         First := From;
         Last := 0;
         return;
      end if;
      First := Start;
      Last := Start;
      while Last < Source'Last
        and then Maps.Is_In (Source (Last + 1), Set) = (Test = Inside)
      loop
         Last := Last + 1;
      end loop;
   end Find_Token;

   procedure Find_Token
     (Source : in String;
      Set    : in Maps.Character_Set;
      Test   : in Membership;
      First  : out Positive;
      Last   : out Natural) is
   begin
      Find_Token (Source, Set, Source'First, Test, First, Last);
   end Find_Token;

   -----------------
   -- Translation --
   -----------------

   function Translate
     (Source : in String; Mapping : in Maps.Character_Mapping)
      return String is
     (Based_At_1 (Mapped (Source, Mapping)));

   procedure Translate
     (Source : in out String; Mapping : in Maps.Character_Mapping) is
   begin
      for I in Source'Range loop
         Source (I) := Maps.Value (Mapping, Source (I));
      end loop;
   end Translate;

   function Translate
     (Source : in String; Mapping : in Maps.Character_Mapping_Function)
      return String is
     (Based_At_1 (Mapped (Source, Mapping)));

   procedure Translate
     (Source : in out String; Mapping : in Maps.Character_Mapping_Function)
   is
   begin
      for I in Source'Range loop
         Source (I) := Mapping (Source (I));
      end loop;
   end Translate;

   --------------------
   -- Transformation --
   --------------------

   function Replace_Slice
     (Source : in String; Low : in Positive; High : in Natural;
      By     : in String) return String is
   begin
      if Low > Source'Last + 1 or else High < Source'First - 1 then
         raise Index_Error;
      end if;
      if High < Low then
         return Insert (Source, Before => Low, New_Item => By);
      end if;
      return Based_At_1
        (Source (Source'First .. Low - 1) & By
           & Source (High + 1 .. Source'Last));
   end Replace_Slice;

   procedure Replace_Slice
     (Source  : in out String;
      Low     : in Positive;
      High    : in Natural;
      By      : in String;
      Drop    : in Truncation := Error;
      Justify : in Alignment := Left;
      Pad     : in Character := Space) is
   begin
      Move (Replace_Slice (Source, Low, High, By), Source, Drop, Justify,
            Pad);
   end Replace_Slice;

   function Insert
     (Source : in String; Before : in Positive; New_Item : in String)
      return String is
   begin
      if Before not in Source'First .. Source'Last + 1 then
         raise Index_Error;
      end if;
      return Based_At_1
        (Source (Source'First .. Before - 1) & New_Item
           & Source (Before .. Source'Last));
   end Insert;

   procedure Insert
     (Source   : in out String;
      Before   : in Positive;
      New_Item : in String;
      Drop     : in Truncation := Error) is
   begin
      Move (Insert (Source, Before, New_Item), Source, Drop);
   end Insert;

   function Overwrite
     (Source : in String; Position : in Positive; New_Item : in String)
      return String is
   begin
      if Position not in Source'First .. Source'Last + 1 then
         raise Index_Error;
      end if;
      return Based_At_1
        (Source (Source'First .. Position - 1) & New_Item
           & Source (Position + New_Item'Length .. Source'Last));
   end Overwrite;

   procedure Overwrite
     (Source   : in out String;
      Position : in Positive;
      New_Item : in String;
      Drop     : in Truncation := Right) is
   begin
      Move (Overwrite (Source, Position, New_Item), Source, Drop);
   end Overwrite;

   function Delete
     (Source : in String; From : in Positive; Through : in Natural)
      return String is
   begin
      if From > Through then
         return Based_At_1 (Source);
      end if;
      if From not in Source'Range or else Through > Source'Last then
         raise Index_Error;
      end if;
      return Based_At_1
        (Source (Source'First .. From - 1)
           & Source (Through + 1 .. Source'Last));
   end Delete;

   procedure Delete
     (Source  : in out String;
      From    : in Positive;
      Through : in Natural;
      Justify : in Alignment := Left;
      Pad     : in Character := Space) is
   begin
      Move (Delete (Source, From, Through), Source,
            Justify => Justify, Pad => Pad);
   end Delete;

   function Trim (Source : in String; Side : in Trim_End) return String is
      First : Integer := Source'First;
      Last  : Integer := Source'Last;
   begin
      if Side in Left | Both then
         while First <= Last and then Source (First) = Space loop
            First := First + 1;
         end loop;
      end if;
      if Side in Right | Both then
         while First <= Last and then Source (Last) = Space loop
            Last := Last - 1;
         end loop;
      end if;
      return Based_At_1 (Source (First .. Last));
   end Trim;

   procedure Trim
     (Source  : in out String;
      Side    : in Trim_End;
      Justify : in Alignment := Left;
      Pad     : in Character := Space) is
   begin
      Move (Trim (Source, Side), Source, Justify => Justify, Pad => Pad);
   end Trim;

   function Trim
     (Source : in String;
      Left   : in Maps.Character_Set;
      Right  : in Maps.Character_Set) return String
   is
      First : Integer := Source'First;
      Last  : Integer := Source'Last;
   begin
      while First <= Last and then Maps.Is_In (Source (First), Left) loop
         First := First + 1;
      end loop;
      while First <= Last and then Maps.Is_In (Source (Last), Right) loop
         Last := Last - 1;
      end loop;
      return Based_At_1 (Source (First .. Last));
   end Trim;

   procedure Trim
     (Source  : in out String;
      Left    : in Maps.Character_Set;
      Right   : in Maps.Character_Set;
      Justify : in Alignment := Strings.Left;
      Pad     : in Character := Space) is
   begin
      Move (Trim (Source, Left, Right), Source,
            Justify => Justify, Pad => Pad);
   end Trim;

   function Head
     (Source : in String; Count : in Natural; Pad : in Character := Space)
      return String is
   begin
      if Count <= Source'Length then
         return Based_At_1
           (Source (Source'First .. Source'First + Count - 1));
      end if;
      return Based_At_1 (Source & (Count - Source'Length) * Pad);
   end Head;

   procedure Head
     (Source  : in out String;
      Count   : in Natural;
      Justify : in Alignment := Left;
      Pad     : in Character := Space) is
   begin
      Move (Head (Source, Count, Pad), Source, Drop => Error,
            Justify => Justify, Pad => Pad);
   end Head;

   function Tail
     (Source : in String; Count : in Natural; Pad : in Character := Space)
      return String is
   begin
      if Count <= Source'Length then
         return Based_At_1 (Source (Source'Last - Count + 1 .. Source'Last));
      end if;
      return Based_At_1 ((Count - Source'Length) * Pad & Source);
   end Tail;

   procedure Tail
     (Source  : in out String;
      Count   : in Natural;
      Justify : in Alignment := Left;
      Pad     : in Character := Space) is
   begin
      Move (Tail (Source, Count, Pad), Source, Drop => Error,
            Justify => Justify, Pad => Pad);
   end Tail;

   function "*" (Left : in Natural; Right : in Character) return String is
      Result : constant String (1 .. Left) := (others => Right);
   begin
      return Result;
   end "*";

   function "*" (Left : in Natural; Right : in String) return String is
      Result : String (1 .. Left * Right'Length);
   begin
      for I in Result'Range loop
         Result (I) := Right (Right'First + (I - 1) mod Right'Length);
      end loop;
      return Result;
   end "*";

end Ada.Strings.Fixed;
