-- Seed: 1427302209695642436,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity kc is
  port (frohyy : in integer_vector(2 downto 1); whq : out std_logic);
end kc;

architecture jatasywa of kc is
  
begin
  -- Multi-driven assignments
  whq <= whq;
  whq <= 'W';
  whq <= whq;
end jatasywa;

library ieee;
use ieee.std_logic_1164.all;

entity tcffl is
  port (rubz : out std_logic; h : out time; jcte : out real; dyxzquri : inout real);
end tcffl;

library ieee;
use ieee.std_logic_1164.all;

architecture kvuid of tcffl is
  signal vgabos : integer_vector(2 downto 1);
  signal blap : std_logic;
  signal wnlimxi : std_logic;
  signal eepvuqe : integer_vector(2 downto 1);
begin
  wkp : entity work.kc
    port map (frohyy => eepvuqe, whq => wnlimxi);
  gqpetde : entity work.kc
    port map (frohyy => eepvuqe, whq => blap);
  gx : entity work.kc
    port map (frohyy => vgabos, whq => wnlimxi);
  
  -- Single-driven assignments
  vgabos <= (04, 1_1_2);
end kvuid;

entity rxbdtxqeq is
  port (wpbgte : in time);
end rxbdtxqeq;

library ieee;
use ieee.std_logic_1164.all;

architecture xv of rxbdtxqeq is
  signal bsz : std_logic;
  signal gnxxxhdrl : integer_vector(2 downto 1);
  signal opndsss : real;
  signal u : real;
  signal ch : time;
  signal aau : real;
  signal cvlz : real;
  signal cyjcww : time;
  signal mqlkks : std_logic;
  signal fsiqfu : real;
  signal oiytefwk : real;
  signal vwftjgobb : time;
  signal axmk : std_logic;
begin
  g : entity work.tcffl
    port map (rubz => axmk, h => vwftjgobb, jcte => oiytefwk, dyxzquri => fsiqfu);
  ruwpvlr : entity work.tcffl
    port map (rubz => mqlkks, h => cyjcww, jcte => cvlz, dyxzquri => aau);
  szlbtlc : entity work.tcffl
    port map (rubz => mqlkks, h => ch, jcte => u, dyxzquri => opndsss);
  flu : entity work.kc
    port map (frohyy => gnxxxhdrl, whq => bsz);
end xv;



-- Seed after: 17302044550652848877,413211961850910359
