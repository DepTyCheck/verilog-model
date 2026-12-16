-- Seed: 11538156259758256382,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity txf is
  port (vzcedaev : inout integer; jt : in integer_vector(1 to 1); zddxadwltc : out std_logic);
end txf;

architecture qjfiyshni of txf is
  
begin
  -- Single-driven assignments
  vzcedaev <= vzcedaev;
  
  -- Multi-driven assignments
  zddxadwltc <= '0';
end qjfiyshni;

entity ihxtvoq is
  port (kzgz : buffer boolean);
end ihxtvoq;

library ieee;
use ieee.std_logic_1164.all;

architecture brscgygnds of ihxtvoq is
  signal j : std_logic;
  signal sqdsaay : integer;
  signal lqrviads : integer;
  signal ag : std_logic;
  signal ubfgxlmubv : integer_vector(1 to 1);
  signal lwpbbxwjzz : integer;
begin
  ludavbktec : entity work.txf
    port map (vzcedaev => lwpbbxwjzz, jt => ubfgxlmubv, zddxadwltc => ag);
  qdbgagtntx : entity work.txf
    port map (vzcedaev => lqrviads, jt => ubfgxlmubv, zddxadwltc => ag);
  hxcp : entity work.txf
    port map (vzcedaev => sqdsaay, jt => ubfgxlmubv, zddxadwltc => j);
  
  -- Single-driven assignments
  kzgz <= FALSE;
  
  -- Multi-driven assignments
  ag <= 'L';
  ag <= ag;
  j <= j;
end brscgygnds;



-- Seed after: 1960014380686374060,10850445930471280403
