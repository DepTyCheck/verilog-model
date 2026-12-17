-- Seed: 4181590779007897400,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity prlueiuw is
  port (hluctrkpc : buffer std_logic; dpzij : buffer std_logic_vector(2 downto 4));
end prlueiuw;

architecture k of prlueiuw is
  
begin
  -- Multi-driven assignments
  dpzij <= "";
  hluctrkpc <= 'L';
end k;

entity rzrpwigee is
  port (cfbgghix : in real; ubp : in bit);
end rzrpwigee;

library ieee;
use ieee.std_logic_1164.all;

architecture seigubfrn of rzrpwigee is
  signal ybxcdoe : std_logic_vector(2 downto 4);
  signal iratyvvrj : std_logic_vector(2 downto 4);
  signal mbpa : std_logic_vector(2 downto 4);
  signal cwcz : std_logic;
begin
  iqqyijd : entity work.prlueiuw
    port map (hluctrkpc => cwcz, dpzij => mbpa);
  v : entity work.prlueiuw
    port map (hluctrkpc => cwcz, dpzij => iratyvvrj);
  qctaj : entity work.prlueiuw
    port map (hluctrkpc => cwcz, dpzij => ybxcdoe);
  
  -- Multi-driven assignments
  cwcz <= 'X';
end seigubfrn;



-- Seed after: 994866259315801110,14000770986744136287
