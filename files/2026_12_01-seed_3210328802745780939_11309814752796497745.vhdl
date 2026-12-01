-- Seed: 3210328802745780939,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity gtzshbe is
  port (j : in integer; zfjoupm : buffer std_logic; pu : inout time_vector(3 downto 4); ddy : inout std_logic_vector(0 to 1));
end gtzshbe;

architecture flxlkawa of gtzshbe is
  
begin
  -- Single-driven assignments
  pu <= (others => 0 ns);
  
  -- Multi-driven assignments
  zfjoupm <= 'Z';
  ddy <= ('1', 'L');
  ddy <= ddy;
end flxlkawa;

entity tdwzpjzxi is
  port (jf : out boolean_vector(2 to 1); fhqtzuuja : inout real; ow : buffer real; tu : out time);
end tdwzpjzxi;

library ieee;
use ieee.std_logic_1164.all;

architecture qcbkci of tdwzpjzxi is
  signal quskwpxb : std_logic_vector(0 to 1);
  signal lwnszznjw : time_vector(3 downto 4);
  signal evpfikuqx : std_logic_vector(0 to 1);
  signal tkxqyrmqt : time_vector(3 downto 4);
  signal prorhj : std_logic;
  signal genjcfw : integer;
begin
  m : entity work.gtzshbe
    port map (j => genjcfw, zfjoupm => prorhj, pu => tkxqyrmqt, ddy => evpfikuqx);
  yxybhkk : entity work.gtzshbe
    port map (j => genjcfw, zfjoupm => prorhj, pu => lwnszznjw, ddy => quskwpxb);
  
  -- Single-driven assignments
  jf <= (others => TRUE);
  genjcfw <= genjcfw;
  ow <= 16#A.D_5_1_6_1#;
  tu <= tu;
  fhqtzuuja <= 2#0.1_1#;
  
  -- Multi-driven assignments
  evpfikuqx <= evpfikuqx;
  prorhj <= prorhj;
  quskwpxb <= "WL";
end qcbkci;



-- Seed after: 10028627401727923445,11309814752796497745
