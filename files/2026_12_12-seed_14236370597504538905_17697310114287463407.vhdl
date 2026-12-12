-- Seed: 14236370597504538905,17697310114287463407

entity pfjyyv is
  port (olczuuhz : buffer bit_vector(3 to 4));
end pfjyyv;

architecture mnet of pfjyyv is
  
begin
  -- Single-driven assignments
  olczuuhz <= ('1', '1');
end mnet;

library ieee;
use ieee.std_logic_1164.all;

entity b is
  port (lxohm : buffer integer; rzviuzse : inout boolean; urbmjnfy : inout std_logic; e : linkage time);
end b;

architecture vbxzvdx of b is
  signal otuzyrj : bit_vector(3 to 4);
  signal dqkooswih : bit_vector(3 to 4);
  signal hkdae : bit_vector(3 to 4);
begin
  fmrtdcsoh : entity work.pfjyyv
    port map (olczuuhz => hkdae);
  jfdl : entity work.pfjyyv
    port map (olczuuhz => dqkooswih);
  whbayyoe : entity work.pfjyyv
    port map (olczuuhz => otuzyrj);
  
  -- Single-driven assignments
  rzviuzse <= TRUE;
  lxohm <= 8#5_0_3_1_7#;
  
  -- Multi-driven assignments
  urbmjnfy <= 'X';
  urbmjnfy <= urbmjnfy;
  urbmjnfy <= urbmjnfy;
  urbmjnfy <= '1';
end vbxzvdx;



-- Seed after: 11244574967481499967,17697310114287463407
