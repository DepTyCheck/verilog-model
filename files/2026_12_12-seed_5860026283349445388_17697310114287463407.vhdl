-- Seed: 5860026283349445388,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity he is
  port (mfwn : out std_logic; ncg : in severity_level; levmt : inout std_logic);
end he;

architecture qw of he is
  
begin
  -- Multi-driven assignments
  levmt <= 'U';
  mfwn <= levmt;
  levmt <= 'H';
  levmt <= levmt;
end qw;



-- Seed after: 14163083404288637958,17697310114287463407
