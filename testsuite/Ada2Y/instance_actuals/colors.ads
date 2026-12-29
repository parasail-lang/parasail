with Keeper;
package Colors is
   type Color is private;
   function Code return Integer;
private
   type Color is (Red, Green, 'c');
   type Light is (Green, Amber);   --  Green is overloaded
   function Best (X : Color := Green) return Color is (X);
   package K1 is new Keeper (Color, Green);
   package K2 is new Keeper (Color, 'c');
   package K3 is new Keeper (Light, Green);
   package K4 is new Keeper (Color, Color'(Green));
   package K5 is new Keeper (Light, Light'Succ (Green));
end Colors;
