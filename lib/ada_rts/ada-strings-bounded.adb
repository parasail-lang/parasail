with Ada.Strings.Fixed;

package body Ada.Strings.Bounded is

   package body Generic_Bounded_Length is

      function New_Value
        (Source : in String; Drop : in Truncation := Error)
         return Bounded_String is
         Result : Bounded_String;
         First  : Integer := Source'First;
         Count  : Natural := Source'Length;
      begin
         if Count > Max_Length then
            case Drop is
               when Left  => First := Source'Last - Max_Length + 1;
               when Right => null;
               when Error => raise Length_Error;
            end case;
            Count := Max_Length;
         end if;
         Result.Last := Count;
         for I in 1 .. Count loop
            Result.Data (I) := Source (First + I - 1);
         end loop;
         return Result;
      end New_Value;

      function Length (Source : in Bounded_String) return Length_Range is
        (Source.Last);

      function To_Bounded_String
        (Source : in String; Drop : in Truncation := Error)
         return Bounded_String is
        (New_Value (Source, Drop));

      function To_String (Source : in Bounded_String) return String is
        (Source.Data (1 .. Source.Last));

      procedure Set_Bounded_String
        (Target : out Bounded_String;
         Source : in String;
         Drop   : in Truncation := Error) is
      begin
         Target := New_Value (Source, Drop);
      end Set_Bounded_String;

      function Append
        (Left : in Bounded_String; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String is
        (New_Value (To_String (Left) & To_String (Right), Drop));

      function Append
        (Left : in Bounded_String; Right : in String;
         Drop : in Truncation := Error) return Bounded_String is
        (New_Value (To_String (Left) & Right, Drop));

      function Append
        (Left : in String; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String is
        (New_Value (Left & To_String (Right), Drop));

      function Append
        (Left : in Bounded_String; Right : in Character;
         Drop : in Truncation := Error) return Bounded_String is
        (New_Value (To_String (Left) & Right, Drop));

      function Append
        (Left : in Character; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String is
        (New_Value (Left & To_String (Right), Drop));

      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in Bounded_String;
         Drop     : in Truncation := Error) is
      begin
         Source := Append (Source, New_Item, Drop);
      end Append;

      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in String;
         Drop     : in Truncation := Error) is
      begin
         Source := Append (Source, New_Item, Drop);
      end Append;

      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in Character;
         Drop     : in Truncation := Error) is
      begin
         Source := Append (Source, New_Item, Drop);
      end Append;

      function "&"
        (Left : in Bounded_String; Right : in Bounded_String)
        return Bounded_String is
        (New_Value (To_String (Left) & To_String (Right)));

      function "&"
        (Left : in Bounded_String; Right : in String) return Bounded_String is
        (New_Value (To_String (Left) & Right));

      function "&"
        (Left : in String; Right : in Bounded_String) return Bounded_String is
        (New_Value (Left & To_String (Right)));

      function "&"
        (Left : in Bounded_String; Right : in Character)
        return Bounded_String is
        (New_Value (To_String (Left) & Right));

      function "&"
        (Left : in Character; Right : in Bounded_String)
        return Bounded_String is
        (New_Value (Left & To_String (Right)));

      function Element
        (Source : in Bounded_String; Index : in Positive) return Character is
      begin
         if Index > Source.Last then
            raise Index_Error;
         end if;
         return Source.Data (Index);
      end Element;

      procedure Replace_Element
        (Source : in out Bounded_String;
         Index  : in Positive;
         By     : in Character) is
      begin
         if Index > Source.Last then
            raise Index_Error;
         end if;
         Source.Data (Index) := By;
      end Replace_Element;

      function Slice
        (Source : in Bounded_String; Low : in Positive; High : in Natural)
         return String is
      begin
         if Low > Source.Last + 1 or else High > Source.Last then
            raise Index_Error;
         end if;
         return Source.Data (Low .. High);
      end Slice;

      function Bounded_Slice
        (Source : in Bounded_String; Low : in Positive; High : in Natural)
         return Bounded_String is
        (New_Value (Slice (Source, Low, High)));

      procedure Bounded_Slice
        (Source : in Bounded_String;
         Target : out Bounded_String;
         Low    : in Positive;
         High   : in Natural) is
      begin
         Target := New_Value (Slice (Source, Low, High));
      end Bounded_Slice;

      function "="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean is
        (To_String (Left) = To_String (Right));

      function "="
        (Left : in Bounded_String; Right : in String) return Boolean is
        (To_String (Left) = Right);

      function "="
        (Left : in String; Right : in Bounded_String) return Boolean is
        (Left = To_String (Right));

      function "<"
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean is
        (To_String (Left) < To_String (Right));

      function "<"
        (Left : in Bounded_String; Right : in String) return Boolean is
        (To_String (Left) < Right);

      function "<"
        (Left : in String; Right : in Bounded_String) return Boolean is
        (Left < To_String (Right));

      function "<="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean is
        (To_String (Left) <= To_String (Right));

      function "<="
        (Left : in Bounded_String; Right : in String) return Boolean is
        (To_String (Left) <= Right);

      function "<="
        (Left : in String; Right : in Bounded_String) return Boolean is
        (Left <= To_String (Right));

      function ">"
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean is
        (To_String (Left) > To_String (Right));

      function ">"
        (Left : in Bounded_String; Right : in String) return Boolean is
        (To_String (Left) > Right);

      function ">"
        (Left : in String; Right : in Bounded_String) return Boolean is
        (Left > To_String (Right));

      function ">="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean is
        (To_String (Left) >= To_String (Right));

      function ">="
        (Left : in Bounded_String; Right : in String) return Boolean is
        (To_String (Left) >= Right);

      function ">="
        (Left : in String; Right : in Bounded_String) return Boolean is
        (Left >= To_String (Right));

      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         From    : in Positive;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural is
        (Fixed.Index
           (To_String (Source), Pattern, From, Going, Mapping));

      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         From    : in Positive;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural is
        (Fixed.Index
           (To_String (Source), Pattern, From, Going, Mapping));

      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural is
        (Fixed.Index
           (To_String (Source), Pattern, Going, Mapping));

      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural is
        (Fixed.Index
           (To_String (Source), Pattern, Going, Mapping));

      function Index
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         From   : in Positive;
         Test   : in Membership := Inside;
         Going  : in Direction := Forward) return Natural is
        (Fixed.Index
           (To_String (Source), Set, From, Test, Going));

      function Index
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         Test   : in Membership := Inside;
         Going  : in Direction := Forward) return Natural is
        (Fixed.Index
           (To_String (Source), Set, Test, Going));

      function Index_Non_Blank
        (Source : in Bounded_String;
         From   : in Positive;
         Going  : in Direction := Forward) return Natural is
        (Fixed.Index_Non_Blank (To_String (Source), From, Going));

      function Index_Non_Blank
        (Source : in Bounded_String;
         Going  : in Direction := Forward) return Natural is
        (Fixed.Index_Non_Blank (To_String (Source), Going));

      function Count
        (Source  : in Bounded_String;
         Pattern : in String;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural is
        (Fixed.Count (To_String (Source), Pattern, Mapping));

      function Count
        (Source  : in Bounded_String;
         Pattern : in String;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural is
        (Fixed.Count (To_String (Source), Pattern, Mapping));

      function Count
        (Source : in Bounded_String; Set : in Maps.Character_Set)
         return Natural is
        (Fixed.Count (To_String (Source), Set));

      procedure Find_Token
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         From   : in Positive;
         Test   : in Membership;
         First  : out Positive;
         Last   : out Natural) is
      begin
         Fixed.Find_Token
           (To_String (Source), Set, From, Test, First, Last);
      end Find_Token;

      procedure Find_Token
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         Test   : in Membership;
         First  : out Positive;
         Last   : out Natural) is
      begin
         Fixed.Find_Token
           (To_String (Source), Set, Test, First, Last);
      end Find_Token;

      function Translate
        (Source : in Bounded_String; Mapping : in Maps.Character_Mapping)
         return Bounded_String is
        (New_Value (Fixed.Translate (To_String (Source), Mapping)));

      procedure Translate
        (Source  : in out Bounded_String;
         Mapping : in Maps.Character_Mapping) is
      begin
         Source := Translate (Source, Mapping);
      end Translate;

      function Translate
        (Source : in Bounded_String;
         Mapping : in Maps.Character_Mapping_Function)
         return Bounded_String is
        (New_Value (Fixed.Translate (To_String (Source), Mapping)));

      procedure Translate
        (Source  : in out Bounded_String;
         Mapping : in Maps.Character_Mapping_Function) is
      begin
         Source := Translate (Source, Mapping);
      end Translate;

      function Replace_Slice
        (Source   : in Bounded_String;
         Low      : in Positive;
         High     : in Natural;
         By       : in String;
         Drop     : in Truncation := Error)
         return Bounded_String is
        (New_Value
           (Fixed.Replace_Slice (To_String (Source), Low, High, By), Drop));

      procedure Replace_Slice
        (Source   : in out Bounded_String;
         Low      : in Positive;
         High     : in Natural;
         By       : in String;
         Drop     : in Truncation := Error) is
      begin
         Source := Replace_Slice (Source, Low, High, By, Drop);
      end Replace_Slice;

      function Insert
        (Source   : in Bounded_String;
         Before   : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error)
         return Bounded_String is
        (New_Value
           (Fixed.Insert (To_String (Source), Before, New_Item), Drop));

      procedure Insert
        (Source   : in out Bounded_String;
         Before   : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error) is
      begin
         Source := Insert (Source, Before, New_Item, Drop);
      end Insert;

      function Overwrite
        (Source   : in Bounded_String;
         Position : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error)
         return Bounded_String is
        (New_Value
           (Fixed.Overwrite (To_String (Source), Position, New_Item), Drop));

      procedure Overwrite
        (Source   : in out Bounded_String;
         Position : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error) is
      begin
         Source := Overwrite (Source, Position, New_Item, Drop);
      end Overwrite;

      function Delete
        (Source   : in Bounded_String;
         From     : in Positive;
         Through  : in Natural)
         return Bounded_String is
        (New_Value
           (Fixed.Delete (To_String (Source), From, Through)));

      procedure Delete
        (Source   : in out Bounded_String;
         From     : in Positive;
         Through  : in Natural) is
      begin
         Source := Delete (Source, From, Through);
      end Delete;

      function Trim
        (Source   : in Bounded_String;
         Side     : in Trim_End)
         return Bounded_String is
        (New_Value
           (Fixed.Trim (To_String (Source), Side)));

      procedure Trim
        (Source   : in out Bounded_String;
         Side     : in Trim_End) is
      begin
         Source := Trim (Source, Side);
      end Trim;

      function Trim
        (Source   : in Bounded_String;
         Left     : in Maps.Character_Set;
         Right    : in Maps.Character_Set)
         return Bounded_String is
        (New_Value
           (Fixed.Trim (To_String (Source), Left, Right)));

      procedure Trim
        (Source   : in out Bounded_String;
         Left     : in Maps.Character_Set;
         Right    : in Maps.Character_Set) is
      begin
         Source := Trim (Source, Left, Right);
      end Trim;

      function Head
        (Source   : in Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error)
         return Bounded_String is
        (New_Value
           (Fixed.Head (To_String (Source), Count, Pad), Drop));

      procedure Head
        (Source   : in out Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error) is
      begin
         Source := Head (Source, Count, Pad, Drop);
      end Head;

      function Tail
        (Source   : in Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error)
         return Bounded_String is
        (New_Value
           (Fixed.Tail (To_String (Source), Count, Pad), Drop));

      procedure Tail
        (Source   : in out Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error) is
      begin
         Source := Tail (Source, Count, Pad, Drop);
      end Tail;

      function "*"
        (Left : in Natural; Right : in Character) return Bounded_String is
        (New_Value (Fixed."*" (Left, Right)));

      function "*"
        (Left : in Natural; Right : in String) return Bounded_String is
        (New_Value (Fixed."*" (Left, Right)));

      function "*"
        (Left : in Natural; Right : in Bounded_String) return Bounded_String is
        (New_Value (Fixed."*" (Left, To_String (Right))));

      function Replicate
        (Count : in Natural; Item : in Character;
         Drop  : in Truncation := Error) return Bounded_String is
        (New_Value (Fixed."*" (Count, Item), Drop));

      function Replicate
        (Count : in Natural; Item : in String;
         Drop  : in Truncation := Error) return Bounded_String is
        (New_Value (Fixed."*" (Count, Item), Drop));

      function Replicate
        (Count : in Natural; Item : in Bounded_String;
         Drop  : in Truncation := Error) return Bounded_String is
        (New_Value (Fixed."*" (Count, To_String (Item)), Drop));

      procedure Put_Image
        (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
         Arg    : in Bounded_String) is
      begin
         String'Put_Image (Buffer, To_String (Arg));
      end Put_Image;

   end Generic_Bounded_Length;

end Ada.Strings.Bounded;
