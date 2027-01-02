--  Indefinite subtypes without an initial value
procedure Indefinite is

   type Text (Len : Natural) is record
      Data : String (1 .. Len);
   end record;

   type Root is tagged null record;

   package Pkg is
      type Unknown (<>) is private;
      type Hidden is limited private;
   private
      type Unknown is new Integer;
      type Hidden is limited null record;
      Here : Unknown;                          --  The full view is definite
   end Pkg;

   type Texts is array (1 .. 2) of Text;
   type Names is array (1 .. 2) of String;
   type Text_List is array (Positive range <>) of Text;
   type Tasks is array (Positive range <>) of Pkg.Hidden;
   type Roots is array (1 .. 2) of Root'Class;
   type Two_Dims is array (1 .. 2, 1 .. 2) of Text;
   subtype Other_Name is Root'Class;

   type Text_Access is access Text;
   type String_Access is access String;
   type Root_Access is access Root'Class;
   type Names_Access is access Names;

   V1 : Text;                                  --  ERROR: no discriminant
   V2 : Root'Class;                            --  ERROR: class-wide
   V3 : Pkg.Unknown;                           --  ERROR: unknown ones
   V4 : Texts;                                 --  ERROR: component subtype
   V5 : Roots;                                 --  ERROR: component subtype
   V6 : Two_Dims;                              --  ERROR: component subtype
   V7 : Tasks;                                 --  ERROR: limited
   V8 : Other_Name;                            --  ERROR: class-wide
   V9 : constant array (Positive range <>) of Integer;  --  ERROR: a constant

   type Rec is record
      C1 : Text;                               --  ERROR: no default
      C2 : Root'Class;                         --  ERROR: no default
      C3 : Pkg.Unknown;                        --  ERROR: no default
      C4 : Texts;                              --  ERROR: no default
      C5 : Names;
      C6 : Text_List;
      C7 : Text := (1, "a");
   end record;

   type Lim is limited record
      C1 : Tasks;                              --  ERROR: limited
   end record;

   protected type Prot is
   private
      C1 : Text;                               --  ERROR: no default
      C2 : String;
   end Prot;

   protected body Prot is
   end Prot;

   P1 : Text_Access := new Text;               --  ERROR: no discriminant
   P2 : String_Access := new String;           --  ERROR: no bounds
   P3 : Root_Access := new Root'Class;         --  ERROR: class-wide
   P4 : Names_Access := new Names;
   P5 : Text_Access := new Text (3);

   A1 : Names := ("a", others => <>);
   A2 : Texts := ((1, "a"), others => <>);     --  ERROR: no value
begin
   null;
end Indefinite;
