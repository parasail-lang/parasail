--  Interfaces.Fortran (RM B.5)

with Ada.Numerics.Generic_Complex_Types;
pragma Elaborate_All (Ada.Numerics.Generic_Complex_Types);
package Interfaces.Fortran is
   pragma Pure;

   type Fortran_Integer is new Integer;

   type Real is new Float;
   type Double_Precision is new Long_Float;

   type Logical is new Boolean;

   package Single_Precision_Complex_Types is
     new Ada.Numerics.Generic_Complex_Types (Real);
   type Complex is new Single_Precision_Complex_Types.Complex;

   package Double_Precision_Complex_Types is
     new Ada.Numerics.Generic_Complex_Types (Double_Precision);
   type Double_Complex is new Double_Precision_Complex_Types.Complex;

   type Character_Set is new Character;

   type Fortran_Character is array (Positive range <>) of Character_Set;

   function To_Fortran (Item : Character) return Character_Set;
   function To_Ada (Item : Character_Set) return Character;

   function To_Fortran (Item : String) return Fortran_Character;
   function To_Ada (Item : Fortran_Character) return String;

   procedure To_Fortran
     (Item   : String;
      Target : out Fortran_Character;
      Last   : out Natural);
   procedure To_Ada
     (Item   : Fortran_Character;
      Target : out String;
      Last   : out Natural);

end Interfaces.Fortran;
