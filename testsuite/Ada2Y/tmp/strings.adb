--  String_Literal (4.2.1)
with Ada.Text_IO; use Ada.Text_IO;
procedure Strings is
   package Pkg is
      type Text is private with String_Literal => To_Text;
      function To_Text (S : Wide_Wide_String) return Text;
      function Length (T : Text) return Natural;
      function First_Code (T : Text) return Natural;
      function "&" (Left, Right : Text) return Text;
   private
      type Text is record
         Len, Code : Natural := 0;
      end record;
      function To_Text (S : Wide_Wide_String) return Text is
        (Len => S'Length,
         Code => (if S'Length = 0 then 0
                  else Wide_Wide_Character'Pos (S (S'First))));
      function Length (T : Text) return Natural is (T.Len);
      function First_Code (T : Text) return Natural is (T.Code);
      function "&" (Left, Right : Text) return Text is
        (Len => Left.Len + Right.Len, Code => Left.Code);
   end Pkg;
   use Pkg;
   procedure Show (T : Text) is
   begin
      Put_Line (Length (T)'Image & First_Code (T)'Image);
   end Show;
   Yes : constant Boolean := Integer'Value ("1") = 1;
   T : Text := "abc";
begin
   Show (T);
   Show ("");
   Show ("say ""hi""");
   T := "x" & T;
   Show (T);
   T := (if Yes then "yes" else "no");
   Show (T);
end Strings;
