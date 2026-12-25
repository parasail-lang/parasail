WITH SHAPES.MORE;
WITH Report;
PROCEDURE Main
IS PRAGMA Page;
USE REPORT; Total : Integer := -7 MOD 4;  -- the sign applies to all of it
   Based : constant Integer := 16#FF# + 2:101:;
   Percent : constant Univ_String := %percents%;
BEGIN
   Test ("MAIN", "Try strict Ada");
   Shapes.More.SHOW_ALL;
   FOR I IN REVERSE 1 .. 3 LOOP total := Total + SHAPES.Twice (I);
      EXIT WHEN I = 1; END LOOP;
   <<Label>> Outer : loop
      declare K : constant UNIV_CHARACTER := ''';
      begin
         if Total /= -3 + 2 + 4 + 6 OR ELSE NOT (Based = 260) THEN
            Failed ("wrong total" & Integer'IMAGE (TOTAL));
         elsif K = '''
         then Comment (Percent & ", total" & Integer'Image (Total));
         end if;
         exit OUTER;
      end;
   end loop outer;
   Result;
END MAIN;
