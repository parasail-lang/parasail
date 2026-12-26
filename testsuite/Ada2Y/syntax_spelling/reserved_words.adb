with Ada.Text_IO; use Ada.Text_IO;
procedur Reserved_Words is
   X : contant Integer := 1;
   tpye Color is (Red, Green);
   subtyp Small is Integer rnage 1 .. 10;
   type Point is recrod
      A, B : Integer;
   end record;

   funtion Twice (N : Integer) retrun Integer is
   bigin
      retrun N * 2;
   end Twice;
begin
   fro I in 1 .. 3 loop
      if I = 2 thne
         Put_Line ("two");
      esle
         Put_Line ("other");
      end if;
   end lop;
   whlie X = 2 loop
      eixt;
   end loop;
   caes X is
      wehn 1 => nul;
      when ohters => null;
   end case;
excpetion
   when others => null;
edn Reserved_Words;
