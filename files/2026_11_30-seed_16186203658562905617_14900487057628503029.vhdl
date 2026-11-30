-- Seed: 16186203658562905617,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity lz is
  port (dyxj : out std_logic; hojsvcvt : in std_logic);
end lz;

architecture cmbyohge of lz is
  
begin
  -- Multi-driven assignments
  dyxj <= hojsvcvt;
  dyxj <= hojsvcvt;
  dyxj <= 'H';
  dyxj <= '-';
end cmbyohge;

entity hoyj is
  port (cjbxerm : in boolean; fe : out real_vector(0 to 1));
end hoyj;

library ieee;
use ieee.std_logic_1164.all;

architecture qzfzqs of hoyj is
  signal htamstcyfg : std_logic;
begin
  rve : entity work.lz
    port map (dyxj => htamstcyfg, hojsvcvt => htamstcyfg);
  
  -- Multi-driven assignments
  htamstcyfg <= '1';
  htamstcyfg <= 'X';
end qzfzqs;

entity q is
  port (muuflxg : out time);
end q;

architecture zcsvgdom of q is
  
begin
  -- Single-driven assignments
  muuflxg <= muuflxg;
end zcsvgdom;

entity vhonyfn is
  port (lqn : out bit);
end vhonyfn;

library ieee;
use ieee.std_logic_1164.all;

architecture glcp of vhonyfn is
  signal hllsgbwdb : time;
  signal i : std_logic;
  signal rc : std_logic;
begin
  abobmzczt : entity work.lz
    port map (dyxj => rc, hojsvcvt => i);
  o : entity work.q
    port map (muuflxg => hllsgbwdb);
  hjmjturccx : entity work.lz
    port map (dyxj => i, hojsvcvt => rc);
  
  -- Multi-driven assignments
  rc <= 'W';
  rc <= 'X';
  rc <= i;
end glcp;



-- Seed after: 15925210989655524137,14900487057628503029
