--  Two tasks at once in a body with a local task type and a local task
with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Types is
   --  Two tasks at once in a body with a local task type
   task type Outer (N : Integer) is
      entry Go;
   end Outer;
   task body Outer is
      V : Integer := 0;
      task type Inner (K : Integer);
      task body Inner is
      begin
         if V /= N * 10 or else Outer.N /= N then
            Put_Line ("Inner sees" & V'Image);
         end if;
      end Inner;
      task Single is
         entry Start;
      end Single;
      task body Single is
      begin
         accept Start;
         if V /= N * 10 then
            Put_Line ("Single sees" & V'Image);
         end if;
      end Single;
   begin
      accept Go do V := N * 10; end Go;
      Single.Start;
      declare
         I : Inner (N);
      begin
         null;
      end;
   end Outer;
   A : Outer (1);
   B : Outer (2);
begin
   A.Go; B.Go;
   Put_Line ("done");
end Nested_Types;
