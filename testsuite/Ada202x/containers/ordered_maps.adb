with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Maps;
procedure Ordered_Maps is
   package IM is new Ada.Containers.Ordered_Maps (Integer, Integer);
   package SM is new Ada.Containers.Indefinite_Ordered_Maps (String, String);
   use IM;
   M, N : Map; C : Cursor; B : Boolean;
   S : SM.Map;
   procedure Show (T : String; M : Map) is
   begin
      Put (T);
      for C in M.Iterate
        loop Put (Integer'Image (Key (C)) & "=>"
        & Integer'Image (Element (C)));
      end loop;
      New_Line;
   end Show;
begin
   for I in 1 .. 20 loop M.Include (I * 7 mod 23, I); end loop;
   Show ("M", M);
   for E of M loop E := E + 100; end loop;
   for E of reverse M loop Put (Integer'Image (E)); end loop; New_Line;
   N := M;
   for I in 1 .. 15 loop N.Exclude (I); end loop;
   Show ("N", N);
   Put_Line (Integer'Image (Integer (M.Length))
     & Integer'Image (Integer (N.Length)));
   M (7) := 5; M.Reference (14) := 6;
   Put_Line (Integer'Image (M (7)) & Integer'Image (M.Element (14)));
   M.Insert (7, 1, C, B);
   Put_Line (Boolean'Image (B) & Integer'Image (Element (C)));
   begin M.Insert (7, 1);
   exception when Constraint_Error => Put_Line ("CE insert");
   end;
   begin M.Delete (77);
   exception when Constraint_Error => Put_Line ("CE delete");
   end;
   begin B := M (77) = 1;
   exception when Constraint_Error => Put_Line ("CE ref");
   end;
   Put_Line (Integer'Image (N.First_Key) & Integer'Image (N.Last_Key)
     & Integer'Image (N.First_Element));
   C := N.Floor (100);
   Put_Line (Integer'Image (Key (C)));
   C := N.Ceiling (3);
   Put_Line (Integer'Image (Key (C)));
   C := N.Find (18);
   N.Delete (C);
   Put_Line (Boolean'Image (C = No_Element));
   N.Delete_First;
   N.Delete_Last;
   Show ("N", N);
   N.Clear; Put_Line (Boolean'Image (N.Is_Empty) & Boolean'Image (N = M));
   S.Insert ("one", "uno");
   S.Insert ("two", "dos");
   S.Insert ("three", "tres");
   S.Replace ("two", "zwei");
   for C in S.Iterate loop Put (SM.Key (C) & "=" & S (C) & " ");
   end loop;
   New_Line;
   Put_Line (S ("one") & Boolean'Image (S.Contains ("four")));
end Ordered_Maps;
