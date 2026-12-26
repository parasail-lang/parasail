with Four_Of; with Fours;
package Instances_With_Use is
   function I is new Four_Of (Integer);
   package P is new Fours (Integer);
end Instances_With_Use;
