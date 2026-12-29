package Kinds_Types is
   type Kind_Type is (Circle, Square, Point);
   type Shape (Kind : Kind_Type := Point) is record
      Name : Integer := 0;
      case Kind is when Circle => Radius : aliased Integer := 1;
         when Square => Side : Integer := 1; when Point => null; end case;
   end record;
   procedure Area (S : in out Shape);
   procedure Text_Of (S : Shape; T : out String);
   generic type Item is private; Num : Integer;
   package Gen is
      type Rec (B : Boolean) is limited record
         case B is when True => V : Item; Al : aliased Integer := Num;
            when False => W : Integer; Al2 : aliased Integer := Num; end case;
      end record;
   end Gen;
   type Lim (D : Integer) is limited record
      case D is when 1 => A : Integer; when 2 => B : Integer; when others =>
         Rest : Integer; end case;
   end record;
   type Base (D : Integer) is record
      case D is when 1 => A : Integer; when 2 => B : Integer; when others =>
         Rest : Integer; end case;
   end record;
   type Deriv is new Base;
   type Ch (C : Character) is record
      case C is when 'a' .. 'z' | 'A' .. 'Z' => Letter : Integer;
         when '0' .. '9' => Digit : Integer; when others => null; end case;
   end record;
   type Tag (B : Boolean) is tagged record
      case B is when True => On : Integer := 0; when False => null; end case;
   end record;
   type Tag_Ext is new Tag with record Extra : Integer := 0; end record;
   Two : constant := 2;
   subtype Low is Integer range Integer'First .. -1;
   type Mult (N : Integer; F1 : Boolean) is record
      case N is
         when 1 => I1 : Integer;
         when Two | 5 .. 7 => I2 : Integer;
            case F1 is when True => null; when False => F : Integer; end case;
         when others => null;
      end case;
   end record;
   type Rng (N : Integer) is record
      case N is when Low => Minus : Integer; when 0 => Zero : Integer;
         when others => null; end case;
   end record;
   package Priv is
      type T (B : Boolean := False) is private;
         procedure Check (N : out Integer);
         procedure Check_Bad (N : out Integer);
   private
      type T (B : Boolean := False) is record case B is when True =>
         X : Integer := 3; when False => Y : Integer := 4; end case;
         end record;
   end Priv;
end Kinds_Types;
