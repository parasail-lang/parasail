--  Ada.Strings.Bounded (RM A.4.4)

with Ada.Strings.Maps;
with Ada.Strings.Text_Buffers;
package Ada.Strings.Bounded
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   generic
      Max : Positive;
   package Generic_Bounded_Length is

      Max_Length : constant Positive := Max;

      type Bounded_String is private;

      Null_Bounded_String : constant Bounded_String;

      subtype Length_Range is Natural range 0 .. Max_Length;

      function Length (Source : in Bounded_String) return Length_Range;

      function To_Bounded_String
        (Source : in String; Drop : in Truncation := Error)
         return Bounded_String;
      function To_String (Source : in Bounded_String) return String;
      procedure Set_Bounded_String
        (Target : out Bounded_String;
         Source : in String;
         Drop   : in Truncation := Error);

      function Append
        (Left : in Bounded_String; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String;
      function Append
        (Left : in Bounded_String; Right : in String;
         Drop : in Truncation := Error) return Bounded_String;
      function Append
        (Left : in String; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String;
      function Append
        (Left : in Bounded_String; Right : in Character;
         Drop : in Truncation := Error) return Bounded_String;
      function Append
        (Left : in Character; Right : in Bounded_String;
         Drop : in Truncation := Error) return Bounded_String;
      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in Bounded_String;
         Drop     : in Truncation := Error);
      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in String;
         Drop     : in Truncation := Error);
      procedure Append
        (Source   : in out Bounded_String;
         New_Item : in Character;
         Drop     : in Truncation := Error);
      function "&"
        (Left : in Bounded_String; Right : in Bounded_String)
        return Bounded_String;
      function "&"
        (Left : in Bounded_String; Right : in String) return Bounded_String;
      function "&"
        (Left : in String; Right : in Bounded_String) return Bounded_String;
      function "&"
        (Left : in Bounded_String; Right : in Character) return Bounded_String;
      function "&"
        (Left : in Character; Right : in Bounded_String) return Bounded_String;

      function Element
        (Source : in Bounded_String; Index : in Positive) return Character;
      procedure Replace_Element
        (Source : in out Bounded_String;
         Index  : in Positive;
         By     : in Character);
      function Slice
        (Source : in Bounded_String; Low : in Positive; High : in Natural)
         return String;
      function Bounded_Slice
        (Source : in Bounded_String; Low : in Positive; High : in Natural)
         return Bounded_String;
      procedure Bounded_Slice
        (Source : in Bounded_String;
         Target : out Bounded_String;
         Low    : in Positive;
         High   : in Natural);

      function "="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean;
      function "="
        (Left : in Bounded_String; Right : in String) return Boolean;
      function "="
        (Left : in String; Right : in Bounded_String) return Boolean;
      function "<"
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean;
      function "<"
        (Left : in Bounded_String; Right : in String) return Boolean;
      function "<"
        (Left : in String; Right : in Bounded_String) return Boolean;
      function "<="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean;
      function "<="
        (Left : in Bounded_String; Right : in String) return Boolean;
      function "<="
        (Left : in String; Right : in Bounded_String) return Boolean;
      function ">"
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean;
      function ">"
        (Left : in Bounded_String; Right : in String) return Boolean;
      function ">"
        (Left : in String; Right : in Bounded_String) return Boolean;
      function ">="
        (Left : in Bounded_String; Right : in Bounded_String) return Boolean;
      function ">="
        (Left : in Bounded_String; Right : in String) return Boolean;
      function ">="
        (Left : in String; Right : in Bounded_String) return Boolean;
      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         From    : in Positive;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural;
      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         From    : in Positive;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural;
      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural;
      function Index
        (Source  : in Bounded_String;
         Pattern : in String;
         Going   : in Direction := Forward;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural;
      function Index
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         From   : in Positive;
         Test   : in Membership := Inside;
         Going  : in Direction := Forward) return Natural;
      function Index
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         Test   : in Membership := Inside;
         Going  : in Direction := Forward) return Natural;
      function Index_Non_Blank
        (Source : in Bounded_String;
         From   : in Positive;
         Going  : in Direction := Forward) return Natural;
      function Index_Non_Blank
        (Source : in Bounded_String;
         Going  : in Direction := Forward) return Natural;
      function Count
        (Source  : in Bounded_String;
         Pattern : in String;
         Mapping : in Maps.Character_Mapping := Maps.Identity)
         return Natural;
      function Count
        (Source  : in Bounded_String;
         Pattern : in String;
         Mapping : in Maps.Character_Mapping_Function)
         return Natural;
      function Count
        (Source : in Bounded_String; Set : in Maps.Character_Set)
         return Natural;
      procedure Find_Token
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         From   : in Positive;
         Test   : in Membership;
         First  : out Positive;
         Last   : out Natural);
      procedure Find_Token
        (Source : in Bounded_String;
         Set    : in Maps.Character_Set;
         Test   : in Membership;
         First  : out Positive;
         Last   : out Natural);
      function Translate
        (Source : in Bounded_String; Mapping : in Maps.Character_Mapping)
         return Bounded_String;
      procedure Translate
        (Source  : in out Bounded_String;
         Mapping : in Maps.Character_Mapping);
      function Translate
        (Source : in Bounded_String;
         Mapping : in Maps.Character_Mapping_Function)
         return Bounded_String;
      procedure Translate
        (Source  : in out Bounded_String;
         Mapping : in Maps.Character_Mapping_Function);
      function Replace_Slice
        (Source   : in Bounded_String;
         Low      : in Positive;
         High     : in Natural;
         By       : in String;
         Drop     : in Truncation := Error)
         return Bounded_String;
      procedure Replace_Slice
        (Source   : in out Bounded_String;
         Low      : in Positive;
         High     : in Natural;
         By       : in String;
         Drop     : in Truncation := Error);
      function Insert
        (Source   : in Bounded_String;
         Before   : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error)
         return Bounded_String;
      procedure Insert
        (Source   : in out Bounded_String;
         Before   : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error);
      function Overwrite
        (Source   : in Bounded_String;
         Position : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error)
         return Bounded_String;
      procedure Overwrite
        (Source   : in out Bounded_String;
         Position : in Positive;
         New_Item : in String;
         Drop     : in Truncation := Error);
      function Delete
        (Source   : in Bounded_String;
         From     : in Positive;
         Through  : in Natural)
         return Bounded_String;
      procedure Delete
        (Source   : in out Bounded_String;
         From     : in Positive;
         Through  : in Natural);
      function Trim
        (Source   : in Bounded_String;
         Side     : in Trim_End)
         return Bounded_String;
      procedure Trim
        (Source   : in out Bounded_String;
         Side     : in Trim_End);
      function Trim
        (Source   : in Bounded_String;
         Left     : in Maps.Character_Set;
         Right    : in Maps.Character_Set)
         return Bounded_String;
      procedure Trim
        (Source   : in out Bounded_String;
         Left     : in Maps.Character_Set;
         Right    : in Maps.Character_Set);
      function Head
        (Source   : in Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error)
         return Bounded_String;
      procedure Head
        (Source   : in out Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error);
      function Tail
        (Source   : in Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error)
         return Bounded_String;
      procedure Tail
        (Source   : in out Bounded_String;
         Count    : in Natural;
         Pad      : in Character := Space;
         Drop     : in Truncation := Error);

      function "*"
        (Left : in Natural; Right : in Character) return Bounded_String;
      function "*"
        (Left : in Natural; Right : in String) return Bounded_String;
      function "*"
        (Left : in Natural; Right : in Bounded_String) return Bounded_String;
      function Replicate
        (Count : in Natural; Item : in Character;
         Drop  : in Truncation := Error) return Bounded_String;
      function Replicate
        (Count : in Natural; Item : in String;
         Drop  : in Truncation := Error) return Bounded_String;
      function Replicate
        (Count : in Natural; Item : in Bounded_String;
         Drop  : in Truncation := Error) return Bounded_String;

   private

      type Bounded_String is record
         Last : Length_Range := 0;
         Data : String (1 .. Max_Length) := (others => ASCII.NUL);
         --  The unused part is all nulls, so that the predefined equality
         --  works
      end record
        with Put_Image => Put_Image;
      procedure Put_Image
        (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
         Arg    : in Bounded_String);

      Null_Bounded_String : constant Bounded_String :=
        (Last => 0, Data => (others => ASCII.NUL));

   end Generic_Bounded_Length;

end Ada.Strings.Bounded;
