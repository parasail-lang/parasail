with Ada.Text_IO; with Instances_With_Use;
procedure Use_Clause_On_Body is
begin
   Ada.Text_IO.Put_Line (Instances_With_Use.I (1)'Image & Instances_With_Use.P.F (2)'Image);
end Use_Clause_On_Body;
