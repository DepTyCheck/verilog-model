-- Seed: 9106471509341855418,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity v is
  port (wa : buffer std_logic_vector(0 to 3); w : inout time);
end v;

architecture dojajwrlyq of v is
  
begin
  -- Single-driven assignments
  w <= w;
  
  -- Multi-driven assignments
  wa <= ('-', '-', 'Z', 'Z');
  wa <= ('-', 'W', 'W', 'L');
  wa <= wa;
end dojajwrlyq;

library ieee;
use ieee.std_logic_1164.all;

entity gecdy is
  port (mcccflmwrw : linkage real; ospp : out std_logic; rbtkizvd : out std_logic; l : inout real);
end gecdy;

library ieee;
use ieee.std_logic_1164.all;

architecture obovwytzq of gecdy is
  signal shzou : time;
  signal jcnzm : time;
  signal tiqp : std_logic_vector(0 to 3);
begin
  zzhsoicbex : entity work.v
    port map (wa => tiqp, w => jcnzm);
  ktvfvnyag : entity work.v
    port map (wa => tiqp, w => shzou);
  
  -- Single-driven assignments
  l <= 1_3.334;
end obovwytzq;



-- Seed after: 16994237335094077457,14000770986744136287
