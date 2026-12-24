-- Seed: 12971643375811763422,2091696136730620127

entity scf is
  port (mr : buffer time_vector(0 to 1));
end scf;

architecture pa of scf is
  
begin
  -- Single-driven assignments
  mr <= (2#0_1_0# ns, 13.00 ms);
end pa;

library ieee;
use ieee.std_logic_1164.all;

entity nhbild is
  port (mab : inout std_logic_vector(4 downto 1); leakmnkmkm : linkage boolean_vector(4 to 1));
end nhbild;

architecture qeuraewf of nhbild is
  signal jxktqugvcf : time_vector(0 to 1);
begin
  ezdwjko : entity work.scf
    port map (mr => jxktqugvcf);
  
  -- Multi-driven assignments
  mab <= mab;
  mab <= mab;
  mab <= mab;
end qeuraewf;

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (vvq : buffer std_logic_vector(2 downto 2));
end t;

architecture tfkzryrvct of t is
  signal rx : time_vector(0 to 1);
  signal zkxrp : time_vector(0 to 1);
  signal qy : time_vector(0 to 1);
begin
  dmbisoklyh : entity work.scf
    port map (mr => qy);
  ybzvgdacqm : entity work.scf
    port map (mr => zkxrp);
  msnghac : entity work.scf
    port map (mr => rx);
  
  -- Multi-driven assignments
  vvq <= "H";
  vvq <= (others => 'Z');
  vvq <= vvq;
  vvq <= (others => '-');
end tfkzryrvct;

library ieee;
use ieee.std_logic_1164.all;

entity mt is
  port (jgwktbsq : out std_logic; gaa : in std_logic_vector(0 downto 0); wbxcxfb : in time; tyxqy : inout integer);
end mt;

architecture d of mt is
  signal yhuxjwx : time_vector(0 to 1);
begin
  dttq : entity work.scf
    port map (mr => yhuxjwx);
  
  -- Single-driven assignments
  tyxqy <= tyxqy;
  
  -- Multi-driven assignments
  jgwktbsq <= 'L';
  jgwktbsq <= 'X';
end d;



-- Seed after: 17189664435515826665,2091696136730620127
