generic
   type T is private;
   with function Image (X : T) return String;
   Default : T;
package Shown is
   procedure Show (X : T);
   procedure Show_Default;
   function Same (X, Y : T) return Boolean;
end Shown;
