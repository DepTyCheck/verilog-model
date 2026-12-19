-- Seed: 10448285159464646636,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity pn is
  port (pigmg : inout std_logic_vector(3 downto 0); btnnh : out std_logic_vector(3 to 3); zxav : linkage character);
end pn;

architecture wrytouzv of pn is
  
begin
  -- Multi-driven assignments
  btnnh <= "W";
end wrytouzv;

entity yanjndi is
  port (t : in integer; hkjdqesy : linkage real);
end yanjndi;

library ieee;
use ieee.std_logic_1164.all;

architecture gjjeotnr of yanjndi is
  signal qlkzptvrph : character;
  signal qjluri : std_logic_vector(3 downto 0);
  signal asvelo : character;
  signal fjul : std_logic_vector(3 to 3);
  signal aspomha : std_logic_vector(3 downto 0);
begin
  bnxeqy : entity work.pn
    port map (pigmg => aspomha, btnnh => fjul, zxav => asvelo);
  rjf : entity work.pn
    port map (pigmg => qjluri, btnnh => fjul, zxav => qlkzptvrph);
  
  -- Multi-driven assignments
  aspomha <= "W0HH";
  qjluri <= aspomha;
  qjluri <= "WULU";
  aspomha <= aspomha;
end gjjeotnr;



-- Seed after: 4430022083397008157,1238525327552258959
