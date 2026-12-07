-- Seed: 14984349052459273336,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity locp is
  port (r : out std_logic_vector(1 downto 2); mwfol : out std_logic_vector(0 downto 4));
end locp;

architecture eaunaa of locp is
  
begin
  -- Multi-driven assignments
  r <= "";
  r <= mwfol;
  mwfol <= (others => '0');
  mwfol <= "";
end eaunaa;

entity jydgm is
  port (kqhpqajmq : in severity_level; ubnqeh : inout boolean_vector(4 to 1); ho : out time; mty : in integer);
end jydgm;

library ieee;
use ieee.std_logic_1164.all;

architecture ghclerkj of jydgm is
  signal h : std_logic_vector(0 downto 4);
  signal qvcruiovg : std_logic_vector(1 downto 2);
begin
  sqsockwx : entity work.locp
    port map (r => qvcruiovg, mwfol => h);
  
  -- Single-driven assignments
  ho <= ho;
  ubnqeh <= ubnqeh;
  
  -- Multi-driven assignments
  qvcruiovg <= qvcruiovg;
end ghclerkj;

library ieee;
use ieee.std_logic_1164.all;

entity ota is
  port (arbojwkxxc : out std_logic_vector(1 downto 1));
end ota;

library ieee;
use ieee.std_logic_1164.all;

architecture gyxkw of ota is
  signal zfgijzib : std_logic_vector(0 downto 4);
begin
  yzipz : entity work.locp
    port map (r => zfgijzib, mwfol => zfgijzib);
  
  -- Multi-driven assignments
  zfgijzib <= (others => '0');
  arbojwkxxc <= (others => '0');
  arbojwkxxc <= (others => 'L');
  arbojwkxxc <= arbojwkxxc;
end gyxkw;



-- Seed after: 4391157235669493747,7483803100266808925
