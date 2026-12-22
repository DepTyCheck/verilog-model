-- Seed: 2204050205482999520,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity htdaozq is
  port (umsco : buffer std_logic_vector(3 downto 0); teudpxwu : out std_logic_vector(0 downto 3));
end htdaozq;

architecture wof of htdaozq is
  
begin
  -- Multi-driven assignments
  umsco <= "1100";
  teudpxwu <= "";
  umsco <= umsco;
end wof;

entity olmje is
  port (vqjao : in time; bkdpickj : linkage bit);
end olmje;

library ieee;
use ieee.std_logic_1164.all;

architecture ftmo of olmje is
  signal yovnlsvegs : std_logic_vector(0 downto 3);
  signal bazvdkno : std_logic_vector(3 downto 0);
  signal zecbpn : std_logic_vector(0 downto 3);
  signal xpmotc : std_logic_vector(3 downto 0);
begin
  enz : entity work.htdaozq
    port map (umsco => xpmotc, teudpxwu => zecbpn);
  ter : entity work.htdaozq
    port map (umsco => xpmotc, teudpxwu => zecbpn);
  kqwvwfc : entity work.htdaozq
    port map (umsco => bazvdkno, teudpxwu => yovnlsvegs);
  kwwhv : entity work.htdaozq
    port map (umsco => xpmotc, teudpxwu => zecbpn);
  
  -- Multi-driven assignments
  xpmotc <= bazvdkno;
  bazvdkno <= bazvdkno;
  xpmotc <= ('-', '1', '0', 'L');
  zecbpn <= zecbpn;
end ftmo;

library ieee;
use ieee.std_logic_1164.all;

entity xdzoeezhc is
  port (oqinddjmp : out std_logic; moallottgd : linkage integer; npdspmjj : in std_logic_vector(0 to 3));
end xdzoeezhc;

library ieee;
use ieee.std_logic_1164.all;

architecture vczrwnmo of xdzoeezhc is
  signal zojdpy : std_logic_vector(0 downto 3);
  signal fu : std_logic_vector(3 downto 0);
begin
  wzbn : entity work.htdaozq
    port map (umsco => fu, teudpxwu => zojdpy);
  mcq : entity work.htdaozq
    port map (umsco => fu, teudpxwu => zojdpy);
  
  -- Multi-driven assignments
  fu <= ('Z', '0', 'U', 'H');
  oqinddjmp <= '0';
  zojdpy <= zojdpy;
end vczrwnmo;



-- Seed after: 13593381717907674276,413211961850910359
