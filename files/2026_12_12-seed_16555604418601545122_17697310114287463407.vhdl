-- Seed: 16555604418601545122,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity au is
  port (pyddqxrumo : buffer std_logic_vector(2 downto 0); shqmtskrl : inout bit; rds : in std_logic_vector(3 to 3));
end au;

architecture bawxmkodpl of au is
  
begin
  -- Single-driven assignments
  shqmtskrl <= '1';
  
  -- Multi-driven assignments
  pyddqxrumo <= ('H', '1', '1');
end bawxmkodpl;

library ieee;
use ieee.std_logic_1164.all;

entity ebnagahn is
  port ( zeqslwmumj : out time
  ; ebnbzwpvxp : linkage time_vector(3 downto 1)
  ; ar : linkage std_logic_vector(1 downto 2)
  ; kt : linkage std_logic_vector(4 downto 0)
  );
end ebnagahn;

library ieee;
use ieee.std_logic_1164.all;

architecture sgagzvc of ebnagahn is
  signal xxlhzpsgs : std_logic_vector(3 to 3);
  signal gjajgqc : bit;
  signal iy : std_logic_vector(2 downto 0);
begin
  zpepwhys : entity work.au
    port map (pyddqxrumo => iy, shqmtskrl => gjajgqc, rds => xxlhzpsgs);
  
  -- Single-driven assignments
  zeqslwmumj <= 2 sec;
end sgagzvc;

entity qlpnxvskw is
  port (cxabb : out time; npqso : buffer string(5 downto 2));
end qlpnxvskw;

library ieee;
use ieee.std_logic_1164.all;

architecture zfaryjxsz of qlpnxvskw is
  signal ou : std_logic_vector(3 to 3);
  signal pyaxoy : bit;
  signal hcaiqhssj : std_logic_vector(2 downto 0);
  signal gmsefgtg : std_logic_vector(1 downto 2);
  signal ij : time_vector(3 downto 1);
  signal nxr : std_logic_vector(4 downto 0);
  signal dgd : std_logic_vector(1 downto 2);
  signal ewmxiexiu : time_vector(3 downto 1);
  signal mx : time;
begin
  asic : entity work.ebnagahn
    port map (zeqslwmumj => mx, ebnbzwpvxp => ewmxiexiu, ar => dgd, kt => nxr);
  doiqdfceop : entity work.ebnagahn
    port map (zeqslwmumj => cxabb, ebnbzwpvxp => ij, ar => gmsefgtg, kt => nxr);
  qwieog : entity work.au
    port map (pyddqxrumo => hcaiqhssj, shqmtskrl => pyaxoy, rds => ou);
  
  -- Single-driven assignments
  npqso <= npqso;
  
  -- Multi-driven assignments
  hcaiqhssj <= hcaiqhssj;
  dgd <= dgd;
end zfaryjxsz;

library ieee;
use ieee.std_logic_1164.all;

entity ikyoeaozdt is
  port (vkdtpdqeh : linkage std_logic_vector(3 downto 3); yxjrznscgl : linkage integer; erbyy : linkage integer);
end ikyoeaozdt;

library ieee;
use ieee.std_logic_1164.all;

architecture vzwlfl of ikyoeaozdt is
  signal bekikxga : string(5 downto 2);
  signal sl : time;
  signal odlzvhpqr : std_logic_vector(4 downto 0);
  signal pd : std_logic_vector(1 downto 2);
  signal pgaekyz : time_vector(3 downto 1);
  signal myspa : time;
begin
  chldbx : entity work.ebnagahn
    port map (zeqslwmumj => myspa, ebnbzwpvxp => pgaekyz, ar => pd, kt => odlzvhpqr);
  wvaiv : entity work.qlpnxvskw
    port map (cxabb => sl, npqso => bekikxga);
  
  -- Multi-driven assignments
  pd <= (others => '0');
  pd <= pd;
  pd <= "";
  pd <= (others => '0');
end vzwlfl;



-- Seed after: 13404465068172352989,17697310114287463407
