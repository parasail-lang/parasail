--  Uses a generic tree whose nodes are managed by a controlled type

with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
with Sorted_Trees;
procedure Tree_Sort is

   package Phone_Books is new Sorted_Trees (Unbounded_String, Positive);
   use Phone_Books;

   procedure Put_Entry (Name : Unbounded_String; Number : Positive) is
   begin
      Put_Line ("  " & To_String (Name) & Number'Image);
   end Put_Entry;

   procedure Put_All is new Iterate (Put_Entry);

   procedure Add (Book : in out Tree; Name : String; Number : Positive) is
   begin
      Insert (Book, To_Unbounded_String (Name), Number);
   end Add;
begin
   declare
      Friends : Tree;
   begin
      Add (Friends, "Grace", 1906);
      Add (Friends, "Ada", 1815);
      Add (Friends, "Jean", 1928);
      Add (Friends, "Barbara", 1939);
      Add (Friends, "Ada", 1816);

      declare
         Family : Tree := Friends;  --  A copy
      begin
         Add (Family, "Byron", 1788);
         Put_Line ("Family:" & Size (Family)'Image);
         Put_All (Family);
         Put_Line ("Nodes in use:" & Nodes_In_Use'Image);
      end;

      Put_Line ("Friends:" & Size (Friends)'Image & ", height"
                & Height (Friends)'Image);
      Put_All (Friends);
      Put_Line ("Nodes in use:" & Nodes_In_Use'Image);
      Put_Line ("Grace has"
                & Element (Friends, To_Unbounded_String ("Grace"))'Image);
      Put_Line ("Byron has"
                & Element (Friends, To_Unbounded_String ("Byron"))'Image);
   exception
      when Not_Found => Put_Line ("Byron is not in the book");
   end;
   Put_Line ("Nodes in use:" & Nodes_In_Use'Image);
end Tree_Sort;
