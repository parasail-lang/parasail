--  The aspect Constrained of objects, types, subtypes and components
with Ada.Text_IO; use Ada.Text_IO;
procedure Aspect_Values is

   subtype Flexible is String with Constrained => False;
   subtype Pinned   is String with Constrained => True;
   type Matrix is array (Positive range <>, Positive range <>) of Integer
     with Constrained => False;

   type Sized (Length : Natural := 0) is record
      Text : String (1 .. Length);
   end record;
   subtype Fixed is Sized with Constrained => True;

   type Tagged_Text (Length : Natural) is tagged record
      Text : String (1 .. Length);
   end record;
   type More_Text is new Tagged_Text with record
      Number : Integer;
   end record;

   generic
      type Element is private;
      type List is array (Positive range <>) of Element;
   package Lists is
      subtype Flexible_List is List with Constrained => False;
      Value : Flexible_List;
      procedure Add (Item : Element);
   end Lists;

   package body Lists is
      procedure Add (Item : Element) is
      begin
         Value := Value & Item;
      end Add;
   end Lists;

   package Hidden is
      type Text (<>) is private;
      function Make (S : String) return Text;
      function Image (T : Text) return String;
   private
      type Text is new String;
   end Hidden;

   package body Hidden is
      function Make (S : String) return Text is (Text (S));
      function Image (T : Text) return String is (String (T));
   end Hidden;

   protected Shared is
      procedure Set (S : String);
      function Get return String;
      function Kept_Length return Natural;
   private
      Free : String;
      Kept : aliased String := "xy" with Constrained => True;
   end Shared;

   protected body Shared is
      procedure Set (S : String) is
      begin
         Free := S;
         Kept := S;
      end Set;

      function Get return String is (Free & "," & Kept);

      function Kept_Length return Natural is
         type Reader is access constant String;
         R : constant Reader := Kept'Unchecked_Access;
      begin
         return R'Length;
      end Kept_Length;
   end Shared;

   package Strings is new Lists (Character, String);

   function Repeat (N : Natural) return String is
      Result : Flexible := "";
   begin
      for I in 1 .. N loop
         Result := Result & "ab";
      end loop;
      return Result;
   end Repeat;

   function Exclaim (S : String) return Flexible is
   begin
      return Result : Flexible := S do
         Result := Result & "!";
      end return;
   end Exclaim;

   type Two is record
      Free : Flexible := "q";
      Kept : String   := "q" with Constrained => True;
   end record;

   Free    : Flexible := "abc";
   Alias   : String renames Free;
   Kept    : Pinned := "abc";
   A, B    : String := "ab" with Constrained => False;
   Table   : Matrix := ((1, 2), (3, 4));
   Small   : Fixed := (2, "xy");
   Tagd    : Tagged_Text := (1, "a") with Constrained => False;
   More    : More_Text := (1, "a", 2) with Constrained => False;
   Secret  : Hidden.Text := Hidden.Make ("a") with Constrained => False;
   Pair    : Two;
   Pair_2  : Two;
begin
   Alias := "longer";
   Put_Line (Free & Free'Constrained'Image & Alias'Constrained'Image);
   Free (2 .. 3) := "zz";
   Put_Line (Free);
   begin
      Kept := "no";
      Put_Line ("not reached");
   exception
      when Constraint_Error =>
         Put_Line ("Kept stays " & Kept & Kept'Constrained'Image);
   end;
   A := "abc";
   B := "";
   Put_Line (A & "," & B & ".");

   Table := (1 .. 1 => (1 .. 3 => 0));
   Put_Line (Table'Length (1)'Image & Table'Length (2)'Image);
   begin
      Small := (1, "z");
      Put_Line ("not reached");
   exception
      when Constraint_Error =>
         Put_Line ("Small stays " & Small.Text & Small'Constrained'Image);
   end;
   Tagd := (2, "ab");
   Put_Line (Tagd.Text & Tagd'Constrained'Image);
   More := (3, "abc", 4);
   Put_Line (More.Text & More.Number'Image);
   Secret := Hidden.Make ("secret");
   Put_Line (Hidden.Image (Secret));

   Strings.Add ('x');
   Strings.Add ('y');
   Put_Line (Strings.Value & Strings.Value'Constrained'Image);
   Put_Line (Repeat (3) & Exclaim ("hi"));

   Shared.Set ("ab");
   Put_Line (Shared.Get & Shared.Kept_Length'Image);
   begin
      Shared.Set ("abc");
      Put_Line ("not reached");
   exception
      when Constraint_Error =>
         Put_Line (Shared.Get);
   end;

   --  The aspect of a component matters only if the component itself is the
   --  target
   Pair_2 := (Free => "free", Kept => "kept");
   Pair := Pair_2;
   Put_Line (Pair.Free & Pair.Kept);
   Pair.Free := "";
   begin
      Pair.Kept := "";
      Put_Line ("not reached");
   exception
      when Constraint_Error =>
         Put_Line (Pair.Free & Pair.Kept);
   end;
end Aspect_Values;
