-- Seed: 12258810522805876556,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity jdpwclus is
  port (zsjzw : out std_logic; dpouco : buffer time; jfek : buffer std_logic; euepv : out time);
end jdpwclus;

architecture nh of jdpwclus is
  
begin
  -- Single-driven assignments
  dpouco <= 3 ps;
  euepv <= 2_3.0 fs;
  
  -- Multi-driven assignments
  jfek <= '-';
  jfek <= 'L';
  zsjzw <= jfek;
end nh;



-- Seed after: 9134838401254380977,2091696136730620127
