-- Seed: 14508121779788902616,15332573895350793837

entity pcpckzxm is
  port (viczchpfd : out string(4 downto 4); gyxv : linkage time);
end pcpckzxm;

architecture lpyghrh of pcpckzxm is
  
begin
  -- Single-driven assignments
  viczchpfd <= "q";
end lpyghrh;

library ieee;
use ieee.std_logic_1164.all;

entity ruephkwkpo is
  port (ay : inout std_logic_vector(0 to 3); hm : in string(2 downto 5));
end ruephkwkpo;

architecture oxy of ruephkwkpo is
  signal glhu : time;
  signal fzlshwsaa : string(4 downto 4);
  signal rqbbhruc : time;
  signal dliioeruaf : string(4 downto 4);
  signal pmurydu : time;
  signal wb : string(4 downto 4);
begin
  rirndhvhz : entity work.pcpckzxm
    port map (viczchpfd => wb, gyxv => pmurydu);
  zwpmeqkul : entity work.pcpckzxm
    port map (viczchpfd => dliioeruaf, gyxv => rqbbhruc);
  qpascujxz : entity work.pcpckzxm
    port map (viczchpfd => fzlshwsaa, gyxv => glhu);
  
  -- Multi-driven assignments
  ay <= ay;
  ay <= ('0', 'X', '1', 'X');
  ay <= ay;
  ay <= ay;
end oxy;

entity rocqetzpw is
  port (znmsk : linkage time; s : out boolean_vector(4 downto 0));
end rocqetzpw;

architecture gafs of rocqetzpw is
  signal qovchrmpdg : string(4 downto 4);
  signal gadawqtoap : time;
  signal nnmeyzun : string(4 downto 4);
  signal mdkt : time;
  signal pzkwrwe : string(4 downto 4);
  signal zuvudyil : time;
  signal izmqy : string(4 downto 4);
begin
  rtcdtbd : entity work.pcpckzxm
    port map (viczchpfd => izmqy, gyxv => zuvudyil);
  pjend : entity work.pcpckzxm
    port map (viczchpfd => pzkwrwe, gyxv => mdkt);
  bhr : entity work.pcpckzxm
    port map (viczchpfd => nnmeyzun, gyxv => gadawqtoap);
  qq : entity work.pcpckzxm
    port map (viczchpfd => qovchrmpdg, gyxv => znmsk);
end gafs;



-- Seed after: 15810782671129355883,15332573895350793837
