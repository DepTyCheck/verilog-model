-- Seed: 6531587176903021752,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity tsgeouhcmb is
  port (zlat : out bit; xqaz : in std_logic_vector(1 to 1); qugwcqowg : buffer std_logic);
end tsgeouhcmb;

architecture pxvhwpb of tsgeouhcmb is
  
begin
  -- Single-driven assignments
  zlat <= '0';
  
  -- Multi-driven assignments
  qugwcqowg <= '-';
  qugwcqowg <= qugwcqowg;
  qugwcqowg <= qugwcqowg;
end pxvhwpb;

library ieee;
use ieee.std_logic_1164.all;

entity gklih is
  port (q : inout integer; erahygpdue : buffer time_vector(0 downto 4); ebwm : inout std_logic);
end gklih;

library ieee;
use ieee.std_logic_1164.all;

architecture fvmuy of gklih is
  signal swxys : bit;
  signal aqzqomjf : std_logic_vector(1 to 1);
  signal eeti : bit;
  signal a : bit;
  signal me : std_logic_vector(1 to 1);
  signal pyewzrdd : bit;
begin
  ssze : entity work.tsgeouhcmb
    port map (zlat => pyewzrdd, xqaz => me, qugwcqowg => ebwm);
  bsmizx : entity work.tsgeouhcmb
    port map (zlat => a, xqaz => me, qugwcqowg => ebwm);
  t : entity work.tsgeouhcmb
    port map (zlat => eeti, xqaz => aqzqomjf, qugwcqowg => ebwm);
  hvzp : entity work.tsgeouhcmb
    port map (zlat => swxys, xqaz => aqzqomjf, qugwcqowg => ebwm);
  
  -- Single-driven assignments
  erahygpdue <= (others => 0 ns);
  q <= 2#1_1_1_1_0#;
  
  -- Multi-driven assignments
  ebwm <= 'X';
  ebwm <= '0';
  aqzqomjf <= "-";
end fvmuy;



-- Seed after: 12157695756089817759,7483803100266808925
