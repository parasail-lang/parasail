package body Expressions is

   function Is_Constant (E : Expression; Item : Float) return Boolean is
     (E.all in Constant_Node and then Constant_Node (E.all).Item = Item);

   function Constant_Value (Value : Float) return Expression is
     (new Constant_Node'(Item => Value));

   function Variable return Expression is (new Variable_Node);

   function "+" (Left, Right : Expression) return Expression is
     (if Is_Constant (Left, 0.0) then Right
      elsif Is_Constant (Right, 0.0) then Left
      else new Binary_Node'(Plus, Left, Right));

   function "-" (Left, Right : Expression) return Expression is
     (if Is_Constant (Right, 0.0) then Left
      else new Binary_Node'(Minus, Left, Right));

   function "*" (Left, Right : Expression) return Expression is
     (if Is_Constant (Left, 0.0) or else Is_Constant (Right, 1.0) then Left
      elsif Is_Constant (Right, 0.0) or else Is_Constant (Left, 1.0)
      then Right
      else new Binary_Node'(Times, Left, Right));

   function Value (N : Constant_Node; X : Float) return Float is (N.Item);

   function Derivative (N : Constant_Node) return Expression is
     (Constant_Value (0.0));

   function Image (N : Constant_Node) return String is
      Whole : constant String := Integer'Image (Integer (N.Item));
   begin
      return
        (if N.Item < 0.0 then Whole
         else Whole (Whole'First + 1 .. Whole'Last));
   end Image;

   function Value (N : Variable_Node; X : Float) return Float is (X);

   function Derivative (N : Variable_Node) return Expression is
     (Constant_Value (1.0));

   function Image (N : Variable_Node) return String is ("X");

   function Value (N : Binary_Node; X : Float) return Float is
      Left : constant Float := N.Left.Value (X);
      Right : constant Float := N.Right.Value (X);
   begin
      case N.Op is
         when Plus => return Left + Right;
         when Minus => return Left - Right;
         when Times => return Left * Right;
      end case;
   end Value;

   function Derivative (N : Binary_Node) return Expression is
     (case N.Op is
         when Plus => N.Left.Derivative + N.Right.Derivative,
         when Minus => N.Left.Derivative - N.Right.Derivative,
         when Times =>
           N.Left.Derivative * N.Right + N.Left * N.Right.Derivative);

   function Image (N : Binary_Node) return String is
      Symbols : constant array (Operator) of Character := "+-*";
   begin
      return "(" & N.Left.Image & " " & Symbols (N.Op) & " "
        & N.Right.Image & ")";
   end Image;

end Expressions;
