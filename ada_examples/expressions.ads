--  Expression trees, with a tagged type for each kind of node.
--  Compare with examples/expr_tree.psl.

package Expressions is

   type Node is abstract tagged private;
   type Expression is access all Node'Class;

   function Value (N : Node; X : Float) return Float is abstract;
   --  Return the value of the expression at X

   function Derivative (N : Node) return Expression is abstract;

   function Image (N : Node) return String is abstract;

   function Constant_Value (Value : Float) return Expression;
   function Variable return Expression;
   function "+" (Left, Right : Expression) return Expression;
   function "-" (Left, Right : Expression) return Expression;
   function "*" (Left, Right : Expression) return Expression;
   --  These simplify the result, if one of the operands is 0.0 or 1.0

private

   type Node is abstract tagged null record;

   type Constant_Node is new Node with record
      Item : Float;
   end record;
   overriding function Value (N : Constant_Node; X : Float) return Float;
   overriding function Derivative (N : Constant_Node) return Expression;
   overriding function Image (N : Constant_Node) return String;

   type Variable_Node is new Node with null record;
   overriding function Value (N : Variable_Node; X : Float) return Float;
   overriding function Derivative (N : Variable_Node) return Expression;
   overriding function Image (N : Variable_Node) return String;

   type Operator is (Plus, Minus, Times);
   type Binary_Node is new Node with record
      Op : Operator;
      Left, Right : Expression;
   end record;
   overriding function Value (N : Binary_Node; X : Float) return Float;
   overriding function Derivative (N : Binary_Node) return Expression;
   overriding function Image (N : Binary_Node) return String;

end Expressions;
