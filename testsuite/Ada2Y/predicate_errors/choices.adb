--  Mistakes in the choices of a case, RM 5.4 (5-10)
procedure Choices is
   N : Integer := 5;
   type Color is (Red, Orange, Yellow, Green, Blue);
   subtype RGB is Color with Static_Predicate => RGB in Red | Green | Blue;
   subtype Warm is Color range Red .. Yellow;
   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   subtype Dyn is Integer range 1 .. N;
   type M is mod 4;
   C : Color := Red;
   R : RGB := Red;
   W : Warm := Red;
   X : M := 0;
begin
   case C is                                --  Blue is missing
      when Warm  => null;
      when Green => null;
   end case;
   case C is
      when Warm  => null;
      when RGB   => null;                   --  Red is already covered
   end case;
   case R is                                --  correct
      when Red | Green => null;
      when Blue        => null;
   end case;
   case R is
      when Red | Green | Blue => null;
      when Orange             => null;      --  not a value of RGB
   end case;
   case W is                                --  correct
      when Red | Orange => null;
      when Yellow       => null;
   end case;
   case N is                                --  the others are missing
      when 1 .. 10 => null;
   end case;
   case N is
      when Even   => null;                  --  not static
      when Dyn    => null;                  --  not static
      when N      => null;                  --  not static
      when others => null;
   end case;
   case X is                                --  3 is missing
      when 0 .. 2 => null;
   end case;
   case X is
      when 0 .. 2 | 1 => null;              --  1 is there twice
      when others     => null;
   end case;
   case N is                                --  correct; this took very long
      when 1 | 2 | 3 | 5 | 7 | 11 | 13 | 17 | 19 | 23 | 29 | 31 | 37 => null;
      when others => null;
   end case;
   C := (case W is when Red => Blue, when Yellow => Red);  --  Orange is missing
end Choices;
