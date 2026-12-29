--  Conditional expressions without "else", and declare expressions in a
--  quantified expression that is a condition
with Ada.Text_IO; use Ada.Text_IO;
procedure In_Condition is
   type Flag is new Boolean;

   package Values is
      function Low return Integer;
   end Values;
   package body Values is
      function Low return Integer is (1);
   end Values;
   use Values;

   procedure Say (Name : String; Value : Boolean) is
   begin
      Put_Line (Name & " " & Value'Image);
   end Say;

   K : Integer := 1;
   F : Flag;
begin
   --  RM 4.5.7 (20/3)
   Say ("no else, false condition", (if K > 2 then K < 0));
   Say ("no else, true condition", (if K > 0 then K < 0));
   Say ("elsif", (if K > 2 then False elsif K > 1 then False));
   F := (if K > 2 then Flag'(False));
   Put_Line ("derived " & F'Image);
   if (if K > 2 then K > 1 and then K < 9) then
      Put_Line ("no else, in a condition");
   end if;
   if (for all I in 2 .. 4 => (if I > 2 then I > 1 and then I < 9)) then
      Put_Line ("no else, for all");
   end if;

   if (for all I in 2 .. 4 =>
         (declare R : constant Integer := Low; begin I > R))
   then
      Put_Line ("for all");
   end if;
   if (for some I in 2 .. 4 =>
         (declare R : constant Integer := Low; begin I > R and then I > 3))
   then
      Put_Line ("for some");
   end if;
   if (for all I in 2 .. 4 =>
         (declare R : constant Integer := Low; begin I > R and then I > 3))
   then
      Put_Line ("wrong");
   end if;
   while (for all I in 2 .. 4 =>
            (declare R : constant Integer := Low; begin I > R and K < 3))
   loop
      Put_Line ("while" & K'Image);
      K := K + 1;
   end loop;
end In_Condition;
