-- Seed: 319834202708115194,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity rz is
  port ( uambct : out std_logic_vector(0 downto 0)
  ; s : inout std_logic_vector(4 downto 1)
  ; wqnsbuse : linkage std_logic_vector(4 downto 4)
  ; xwnqmognow : inout integer
  );
end rz;

architecture fg of rz is
  
begin
  -- Single-driven assignments
  xwnqmognow <= xwnqmognow;
  
  -- Multi-driven assignments
  s <= s;
  uambct <= "W";
  s <= s;
end fg;

library ieee;
use ieee.std_logic_1164.all;

entity qjypw is
  port (npnikflukg : buffer std_logic);
end qjypw;

library ieee;
use ieee.std_logic_1164.all;

architecture gewvxdodzx of qjypw is
  signal q : integer;
  signal hdeizoo : std_logic_vector(4 downto 4);
  signal dco : std_logic_vector(4 downto 1);
  signal lyvsujihvs : integer;
  signal p : std_logic_vector(4 downto 4);
  signal wpw : integer;
  signal rqgcojj : std_logic_vector(0 downto 0);
  signal cibt : integer;
  signal xfrxbiu : std_logic_vector(4 downto 4);
  signal gkjfpm : std_logic_vector(4 downto 1);
  signal wkqysat : std_logic_vector(0 downto 0);
begin
  qbhcjbsb : entity work.rz
    port map (uambct => wkqysat, s => gkjfpm, wqnsbuse => xfrxbiu, xwnqmognow => cibt);
  u : entity work.rz
    port map (uambct => wkqysat, s => gkjfpm, wqnsbuse => rqgcojj, xwnqmognow => wpw);
  ncshujtvmp : entity work.rz
    port map (uambct => wkqysat, s => gkjfpm, wqnsbuse => p, xwnqmognow => lyvsujihvs);
  nnoolbi : entity work.rz
    port map (uambct => rqgcojj, s => dco, wqnsbuse => hdeizoo, xwnqmognow => q);
  
  -- Multi-driven assignments
  gkjfpm <= gkjfpm;
  xfrxbiu <= wkqysat;
end gewvxdodzx;



-- Seed after: 15969218984998212469,11309814752796497745
