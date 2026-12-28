with Ada.Strings.Fixed;
with Ada.Unchecked_Deallocation;

package body Ada.Strings.Unbounded is

   procedure Deallocate is new
     Ada.Unchecked_Deallocation (String, String_Access);

   procedure Free (X : in out String_Access) is
   begin
      Deallocate (X);
   end Free;

   procedure Adjust (Object : in out Unbounded_String) is
   begin
      if Object.Last = 0 then
         Object.Data := null;
      else
         Object.Data := new String'(Object.Data (1 .. Object.Last));
      end if;
   end Adjust;

   procedure Finalize (Object : in out Unbounded_String) is
   begin
      if Object.Data /= null then
         Deallocate (Object.Data);
      end if;
      Object.Last := 0;
   end Finalize;

   procedure Read_Text
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Unbounded_String) is
   begin
      Item := To_Unbounded_String (String'Input (Stream));
   end Read_Text;

   procedure Write_Text
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Unbounded_String) is
   begin
      String'Output (Stream, To_String (Item));
   end Write_Text;

   function Length (Source : in Unbounded_String) return Natural is
     (Source.Last);

   function To_Unbounded_String (Source : in String) return Unbounded_String
   is
   begin
      return Result : Unbounded_String do
         if Source'Length > 0 then
            declare
               subtype Value is String (1 .. Source'Length);
            begin
               Result.Data := new String'(Value (Source));
               Result.Last := Source'Length;
            end;
         end if;
      end return;
   end To_Unbounded_String;

   function New_Value (Source : in String) return Unbounded_String
     renames To_Unbounded_String;

   function To_Unbounded_String
     (Length : in Natural) return Unbounded_String is
     (Length * ' ');

   function To_String (Source : in Unbounded_String) return String is
   begin
      if Source.Last = 0 then
         return "";
      end if;
      return Source.Data (1 .. Source.Last);
   end To_String;

   procedure Set_Unbounded_String
     (Target : out Unbounded_String; Source : in String) is
   begin
      Target := New_Value (Source);
   end Set_Unbounded_String;

   procedure Reserve (Source : in out Unbounded_String; Extra : Natural) is
   --  Make room for Extra more characters
      New_Data : String_Access;
   begin
      if Source.Data = null then
         Source.Data := new String (1 .. Extra + 8);
      elsif Source.Last + Extra > Source.Data.all'Last then
         New_Data := new String (1 .. 2 * (Source.Last + Extra));
         New_Data (1 .. Source.Last) := Source.Data (1 .. Source.Last);
         Deallocate (Source.Data);
         Source.Data := New_Data;
      end if;
   end Reserve;

   procedure Append
     (Source : in out Unbounded_String; New_Item : in Unbounded_String) is
   begin
      Append (Source, To_String (New_Item));
   end Append;

   procedure Append
     (Source : in out Unbounded_String; New_Item : in String) is
   begin
      if New_Item'Length > 0 then
         Reserve (Source, New_Item'Length);
         Source.Data (Source.Last + 1 .. Source.Last + New_Item'Length) :=
           New_Item;
         Source.Last := Source.Last + New_Item'Length;
      end if;
   end Append;

   procedure Append
     (Source : in out Unbounded_String; New_Item : in Character) is
   begin
      Reserve (Source, 1);
      Source.Last := Source.Last + 1;
      Source.Data (Source.Last) := New_Item;
   end Append;

   function "&"
     (Left, Right : in Unbounded_String) return Unbounded_String is
     (New_Value (To_String (Left) & To_String (Right)));

   function "&"
     (Left : in Unbounded_String; Right : in String) return Unbounded_String
   is
     (New_Value (To_String (Left) & Right));

   function "&"
     (Left : in String; Right : in Unbounded_String) return Unbounded_String
   is
     (New_Value (Left & To_String (Right)));

   function "&"
     (Left : in Unbounded_String; Right : in Character)
      return Unbounded_String is
     (New_Value (To_String (Left) & Right));

   function "&"
     (Left : in Character; Right : in Unbounded_String)
      return Unbounded_String is
     (New_Value (Left & To_String (Right)));

   function Element
     (Source : in Unbounded_String; Index : in Positive) return Character is
   begin
      if Index > Source.Last then
         raise Index_Error;
      end if;
      return Source.Data (Index);
   end Element;

   procedure Replace_Element
     (Source : in out Unbounded_String; Index : in Positive;
      By     : in Character) is
   begin
      if Index > Source.Last then
         raise Index_Error;
      end if;
      Source.Data (Index) := By;
   end Replace_Element;

   function Slice
     (Source : in Unbounded_String; Low : in Positive; High : in Natural)
      return String is
   begin
      if Low > Source.Last + 1 or else High > Source.Last then
         raise Index_Error;
      end if;
      if Low > High then
         return "";
      end if;
      return Source.Data (Low .. High);
   end Slice;

   function Unbounded_Slice
     (Source : in Unbounded_String; Low : in Positive; High : in Natural)
      return Unbounded_String is
     (New_Value (Slice (Source, Low, High)));

   procedure Unbounded_Slice
     (Source : in Unbounded_String; Target : out Unbounded_String;
      Low    : in Positive; High : in Natural) is
   begin
      Target := New_Value (Slice (Source, Low, High));
   end Unbounded_Slice;

   function "="
     (Left : in Unbounded_String; Right : in Unbounded_String)
     return Boolean is
     (To_String (Left) = To_String (Right));

   function "="
     (Left : in Unbounded_String; Right : in String) return Boolean is
     (To_String (Left) = Right);

   function "="
     (Left : in String; Right : in Unbounded_String) return Boolean is
     (Left = To_String (Right));

   function "<"
     (Left : in Unbounded_String; Right : in Unbounded_String)
     return Boolean is
     (To_String (Left) < To_String (Right));

   function "<"
     (Left : in Unbounded_String; Right : in String) return Boolean is
     (To_String (Left) < Right);

   function "<"
     (Left : in String; Right : in Unbounded_String) return Boolean is
     (Left < To_String (Right));

   function "<="
     (Left : in Unbounded_String; Right : in Unbounded_String)
     return Boolean is
     (To_String (Left) <= To_String (Right));

   function "<="
     (Left : in Unbounded_String; Right : in String) return Boolean is
     (To_String (Left) <= Right);

   function "<="
     (Left : in String; Right : in Unbounded_String) return Boolean is
     (Left <= To_String (Right));

   function ">"
     (Left : in Unbounded_String; Right : in Unbounded_String)
     return Boolean is
     (To_String (Left) > To_String (Right));

   function ">"
     (Left : in Unbounded_String; Right : in String) return Boolean is
     (To_String (Left) > Right);

   function ">"
     (Left : in String; Right : in Unbounded_String) return Boolean is
     (Left > To_String (Right));

   function ">="
     (Left : in Unbounded_String; Right : in Unbounded_String)
     return Boolean is
     (To_String (Left) >= To_String (Right));

   function ">="
     (Left : in Unbounded_String; Right : in String) return Boolean is
     (To_String (Left) >= Right);

   function ">="
     (Left : in String; Right : in Unbounded_String) return Boolean is
     (Left >= To_String (Right));

   function Index
     (Source  : in Unbounded_String;
      Pattern : in String;
      From    : in Positive;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
     (Fixed.Index
        (To_String (Source), Pattern, From, Going, Mapping));

   function Index
     (Source  : in Unbounded_String;
      Pattern : in String;
      From    : in Positive;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping_Function)
      return Natural is
     (Fixed.Index
        (To_String (Source), Pattern, From, Going, Mapping));

   function Index
     (Source  : in Unbounded_String;
      Pattern : in String;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
     (Fixed.Index
        (To_String (Source), Pattern, Going, Mapping));

   function Index
     (Source  : in Unbounded_String;
      Pattern : in String;
      Going   : in Direction := Forward;
      Mapping : in Maps.Character_Mapping_Function)
      return Natural is
     (Fixed.Index
        (To_String (Source), Pattern, Going, Mapping));

   function Index
     (Source : in Unbounded_String;
      Set    : in Maps.Character_Set;
      From   : in Positive;
      Test   : in Membership := Inside;
      Going  : in Direction := Forward) return Natural is
     (Fixed.Index
        (To_String (Source), Set, From, Test, Going));

   function Index
     (Source : in Unbounded_String;
      Set    : in Maps.Character_Set;
      Test   : in Membership := Inside;
      Going  : in Direction := Forward) return Natural is
     (Fixed.Index
        (To_String (Source), Set, Test, Going));

   function Index_Non_Blank
     (Source : in Unbounded_String;
      From   : in Positive;
      Going  : in Direction := Forward) return Natural is
     (Fixed.Index_Non_Blank (To_String (Source), From, Going));

   function Index_Non_Blank
     (Source : in Unbounded_String;
      Going  : in Direction := Forward) return Natural is
     (Fixed.Index_Non_Blank (To_String (Source), Going));

   function Count
     (Source  : in Unbounded_String;
      Pattern : in String;
      Mapping : in Maps.Character_Mapping := Maps.Identity)
      return Natural is
     (Fixed.Count (To_String (Source), Pattern, Mapping));

   function Count
     (Source  : in Unbounded_String;
      Pattern : in String;
      Mapping : in Maps.Character_Mapping_Function)
      return Natural is
     (Fixed.Count (To_String (Source), Pattern, Mapping));

   function Count
     (Source : in Unbounded_String; Set : in Maps.Character_Set)
      return Natural is
     (Fixed.Count (To_String (Source), Set));

   procedure Find_Token
     (Source : in Unbounded_String;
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
     (Source : in Unbounded_String;
      Set    : in Maps.Character_Set;
      Test   : in Membership;
      First  : out Positive;
      Last   : out Natural) is
   begin
      Fixed.Find_Token
        (To_String (Source), Set, Test, First, Last);
   end Find_Token;

   function Translate
     (Source : in Unbounded_String; Mapping : in Maps.Character_Mapping)
      return Unbounded_String is
     (New_Value (Fixed.Translate (To_String (Source), Mapping)));

   procedure Translate
     (Source  : in out Unbounded_String;
      Mapping : in Maps.Character_Mapping) is
   begin
      Source := Translate (Source, Mapping);
   end Translate;

   function Translate
     (Source : in Unbounded_String;
      Mapping : in Maps.Character_Mapping_Function)
      return Unbounded_String is
     (New_Value (Fixed.Translate (To_String (Source), Mapping)));

   procedure Translate
     (Source  : in out Unbounded_String;
      Mapping : in Maps.Character_Mapping_Function) is
   begin
      Source := Translate (Source, Mapping);
   end Translate;

   function Replace_Slice
     (Source   : in Unbounded_String;
      Low      : in Positive;
      High     : in Natural;
      By       : in String)
      return Unbounded_String is
     (New_Value
        (Fixed.Replace_Slice (To_String (Source), Low, High, By)));

   procedure Replace_Slice
     (Source   : in out Unbounded_String;
      Low      : in Positive;
      High     : in Natural;
      By       : in String) is
   begin
      Source := Replace_Slice (Source, Low, High, By);
   end Replace_Slice;

   function Insert
     (Source   : in Unbounded_String;
      Before   : in Positive;
      New_Item : in String)
      return Unbounded_String is
     (New_Value
        (Fixed.Insert (To_String (Source), Before, New_Item)));

   procedure Insert
     (Source   : in out Unbounded_String;
      Before   : in Positive;
      New_Item : in String) is
   begin
      Source := Insert (Source, Before, New_Item);
   end Insert;

   function Overwrite
     (Source   : in Unbounded_String;
      Position : in Positive;
      New_Item : in String)
      return Unbounded_String is
     (New_Value
        (Fixed.Overwrite (To_String (Source), Position, New_Item)));

   procedure Overwrite
     (Source   : in out Unbounded_String;
      Position : in Positive;
      New_Item : in String) is
   begin
      Source := Overwrite (Source, Position, New_Item);
   end Overwrite;

   function Delete
     (Source   : in Unbounded_String;
      From     : in Positive;
      Through  : in Natural)
      return Unbounded_String is
     (New_Value
        (Fixed.Delete (To_String (Source), From, Through)));

   procedure Delete
     (Source   : in out Unbounded_String;
      From     : in Positive;
      Through  : in Natural) is
   begin
      Source := Delete (Source, From, Through);
   end Delete;

   function Trim
     (Source   : in Unbounded_String;
      Side     : in Trim_End)
      return Unbounded_String is
     (New_Value
        (Fixed.Trim (To_String (Source), Side)));

   procedure Trim
     (Source   : in out Unbounded_String;
      Side     : in Trim_End) is
   begin
      Source := Trim (Source, Side);
   end Trim;

   function Trim
     (Source   : in Unbounded_String;
      Left     : in Maps.Character_Set;
      Right    : in Maps.Character_Set)
      return Unbounded_String is
     (New_Value
        (Fixed.Trim (To_String (Source), Left, Right)));

   procedure Trim
     (Source   : in out Unbounded_String;
      Left     : in Maps.Character_Set;
      Right    : in Maps.Character_Set) is
   begin
      Source := Trim (Source, Left, Right);
   end Trim;

   function Head
     (Source   : in Unbounded_String;
      Count    : in Natural;
      Pad      : in Character := Space)
      return Unbounded_String is
     (New_Value
        (Fixed.Head (To_String (Source), Count, Pad)));

   procedure Head
     (Source   : in out Unbounded_String;
      Count    : in Natural;
      Pad      : in Character := Space) is
   begin
      Source := Head (Source, Count, Pad);
   end Head;

   function Tail
     (Source   : in Unbounded_String;
      Count    : in Natural;
      Pad      : in Character := Space)
      return Unbounded_String is
     (New_Value
        (Fixed.Tail (To_String (Source), Count, Pad)));

   procedure Tail
     (Source   : in out Unbounded_String;
      Count    : in Natural;
      Pad      : in Character := Space) is
   begin
      Source := Tail (Source, Count, Pad);
   end Tail;

   function "*"
     (Left : in Natural; Right : in Character) return Unbounded_String is
     (New_Value (Fixed."*" (Left, Right)));

   function "*"
     (Left : in Natural; Right : in String) return Unbounded_String is
     (New_Value (Fixed."*" (Left, Right)));

   function "*"
     (Left : in Natural; Right : in Unbounded_String)
      return Unbounded_String is
     (New_Value (Fixed."*" (Left, To_String (Right))));

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Unbounded_String) is
   begin
      String'Put_Image (Buffer, To_String (Arg));
   end Put_Image;

end Ada.Strings.Unbounded;
