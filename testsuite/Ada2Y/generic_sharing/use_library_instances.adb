with Ada.Text_IO; use Ada.Text_IO;
with Library_Instances; use Library_Instances;
procedure Use_Library_Instances is
   Total : Rec := (0, 0);
begin
   RL.Show_Default;
   RL.Show ((1, 2));
   Put_Line (RL.Same ((1, 2), (1, 2))'Image);

   --  The formal object is evaluated once for each instance
   IL.Show_Default;
   IL2.Show_Default;
   IL.Show_Default;

   Put_Line (Dif (9, 3, 2)'Image & Img (Sum ((1, 2), (3, 4), (5, 6))));
   Put_Line (IS1.Three (1, 2, 3)'Image & IS1.Is_Zero (1)'Image);

   --  Many calls: the actual subprogram must remain valid
   for I in 1 .. 5_000 loop
      Total := RS.Three (Total, (I, 1), (-1, 1));
   end loop;
   Put_Line (Img (Total));
end Use_Library_Instances;
