--  Misspelled reserved words, and habits from other languages
with Ada.Text_IO; use Ada.Text_IO;
porcedure Misspelled_Words is
   Count : Integer := 10;
   Done : Boolean := False;

   funtion Half (X : Integer) return Integer is
   begin
      retrun X / 2;
   end Half;
begin
   whlie not Done loop
      Count := Half (Count);
      Count += 1;
      if Count == 2 then
         Done := True;
      else if Count != 3 then
         Put_Line ("still going");
      end if;
   end loop;
   Put_Line (Count'Image);
end Misspelled_Words;
