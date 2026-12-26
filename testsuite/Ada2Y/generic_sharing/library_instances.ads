with Counter; pragma Elaborate_All (Counter);
with Sums; with Shown; with Fold;
package Library_Instances is
   type Rec is record A, B : Integer; end record;
   function Add (X, Y : Rec) return Rec is (X.A + Y.A, X.B + Y.B);
   function Img (X : Rec) return String is (X.A'Image & X.B'Image);
   package IS1 is new Sums (Integer, "+", 0);
   package RS is new Sums (Rec, Add, (0, 0));
   package IL is new Shown (Integer, Integer'Image, Counter.Next);
   package IL2 is new Shown (Integer, Integer'Image, Counter.Next);
   package RL is new Shown (Rec, Img, (42, 43));
   function Dif is new Fold (Integer, "-");
   function Sum is new Fold (Rec, Add);
end Library_Instances;
