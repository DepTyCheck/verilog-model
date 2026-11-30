-- Seed: 4284418875413815068,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity ahp is
  port (zxrz : out time; ukync : in time; kzcoy : buffer std_logic_vector(4 downto 1));
end ahp;

architecture s of ahp is
  
begin
  -- Single-driven assignments
  zxrz <= 16#D99F# ps;
  
  -- Multi-driven assignments
  kzcoy <= kzcoy;
end s;

library ieee;
use ieee.std_logic_1164.all;

entity vihjmtmyyh is
  port (o : linkage time; gmhnt : out std_logic_vector(3 downto 0));
end vihjmtmyyh;

architecture vngmv of vihjmtmyyh is
  signal azl : time;
  signal njqmjtgyx : time;
  signal ycknek : time;
begin
  kidblys : entity work.ahp
    port map (zxrz => ycknek, ukync => njqmjtgyx, kzcoy => gmhnt);
  knz : entity work.ahp
    port map (zxrz => njqmjtgyx, ukync => njqmjtgyx, kzcoy => gmhnt);
  z : entity work.ahp
    port map (zxrz => azl, ukync => ycknek, kzcoy => gmhnt);
  
  -- Multi-driven assignments
  gmhnt <= gmhnt;
  gmhnt <= gmhnt;
end vngmv;



-- Seed after: 15879021854620588719,14900487057628503029
