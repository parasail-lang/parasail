package body Interfaces.Fortran is

   function To_Fortran (Item : Character) return Character_Set is
     (Character_Set'Val (Character'Pos (Item)));

   function To_Ada (Item : Character_Set) return Character is
     (Character'Val (Character_Set'Pos (Item)));

   function To_Fortran (Item : String) return Fortran_Character is
      Result : Fortran_Character (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_Fortran (Item (Item'First + I - 1));
      end loop;
      return Result;
   end To_Fortran;

   function To_Ada (Item : Fortran_Character) return String is
      Result : String (1 .. Item'Length);
   begin
      for I in Result'Range loop
         Result (I) := To_Ada (Item (Item'First + I - 1));
      end loop;
      return Result;
   end To_Ada;

   procedure To_Fortran
     (Item   : String;
      Target : out Fortran_Character;
      Last   : out Natural) is
   begin
      if Item'Length = 0 then
         Last := 0;
         return;
      elsif Item'Length > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + I - 1) :=
           To_Fortran (Item (Item'First + I - 1));
      end loop;
      Last := Target'First + Item'Length - 1;
   end To_Fortran;

   procedure To_Ada
     (Item   : Fortran_Character;
      Target : out String;
      Last   : out Natural) is
   begin
      if Item'Length = 0 then
         Last := 0;
         return;
      elsif Item'Length > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + I - 1) :=
           To_Ada (Item (Item'First + I - 1));
      end loop;
      Last := Target'First + Item'Length - 1;
   end To_Ada;

end Interfaces.Fortran;
