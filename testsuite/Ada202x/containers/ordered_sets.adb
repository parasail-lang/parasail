with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Sets;
procedure Ordered_Sets is
   package CS is new Ada.Containers.Ordered_Sets (Character); use CS;
   A, B : Set;
   procedure Show (T : String; S : Set) is
   begin
      Put (T & ":"); for C of S loop Put (C); end loop; New_Line;
   end Show;
   function Make (S : String) return Set is
   begin
      return R : Set do for C of S loop R.Include (C); end loop; end return;
   end Make;
begin
   A := Make ("hello world"); B := Make ("order");
   Show ("A", A);
   Show ("B", B);
   Show ("or", A or B);
   Show ("and", A and B);
   Show ("-", A - B);
   Show ("xor", A xor B);
   Put_Line (Boolean'Image (A.Overlap (B)) & Boolean'Image (B.Is_Subset (A))
     & Boolean'Image (Make ("od").Is_Subset (A)));
   Put_Line (Boolean'Image (Make ("abc") = Make ("cba"))
     & Boolean'Image (A = B));
   A.Union (B);
   A.Delete ('h');
   Show ("A", A);
   Put_Line (A.First_Element & A.Last_Element
     & Integer'Image (Integer (A.Length)));
   for C in reverse A.Iterate loop Put (Element (C)); end loop; New_Line;
   begin A.Insert ('e');
   exception when Constraint_Error => Put_Line ("CE");
   end;
end Ordered_Sets;
