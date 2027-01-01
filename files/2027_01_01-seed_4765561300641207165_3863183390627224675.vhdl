-- Seed: 4765561300641207165,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity vaayhbfsc is
  port (zqxhxj : linkage std_logic; lrylddcp : linkage std_logic; xzxccszpw : inout std_logic_vector(0 downto 2));
end vaayhbfsc;

architecture rodocjy of vaayhbfsc is
  
begin
  -- Multi-driven assignments
  xzxccszpw <= (others => '0');
end rodocjy;

library ieee;
use ieee.std_logic_1164.all;

entity yisbdkld is
  port (kw : inout integer; vdelc : in std_logic; iemwwtixzy : in integer);
end yisbdkld;

library ieee;
use ieee.std_logic_1164.all;

architecture tqieuikrzs of yisbdkld is
  signal vqn : std_logic;
  signal duvna : std_logic_vector(0 downto 2);
  signal bkxfddhzkm : std_logic;
begin
  pvcast : entity work.vaayhbfsc
    port map (zqxhxj => bkxfddhzkm, lrylddcp => vdelc, xzxccszpw => duvna);
  wckzaw : entity work.vaayhbfsc
    port map (zqxhxj => vdelc, lrylddcp => vqn, xzxccszpw => duvna);
  
  -- Single-driven assignments
  kw <= iemwwtixzy;
  
  -- Multi-driven assignments
  bkxfddhzkm <= '-';
end tqieuikrzs;



-- Seed after: 8504790140369307919,3863183390627224675
