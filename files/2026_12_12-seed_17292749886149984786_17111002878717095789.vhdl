-- Seed: 17292749886149984786,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity vathyj is
  port (it : out real; dsmkbtms : buffer std_logic; qtksp : in time_vector(1 to 1));
end vathyj;

architecture hhlszxxyr of vathyj is
  
begin
  -- Multi-driven assignments
  dsmkbtms <= 'U';
  dsmkbtms <= dsmkbtms;
  dsmkbtms <= dsmkbtms;
  dsmkbtms <= '1';
end hhlszxxyr;

entity acumos is
  port (kesv : out character);
end acumos;

library ieee;
use ieee.std_logic_1164.all;

architecture gcsg of acumos is
  signal uwesxajwcv : time_vector(1 to 1);
  signal yabxuzq : real;
  signal rmye : time_vector(1 to 1);
  signal apmb : std_logic;
  signal brkasvosag : real;
begin
  jxzo : entity work.vathyj
    port map (it => brkasvosag, dsmkbtms => apmb, qtksp => rmye);
  ztdfe : entity work.vathyj
    port map (it => yabxuzq, dsmkbtms => apmb, qtksp => uwesxajwcv);
  
  -- Single-driven assignments
  kesv <= kesv;
  uwesxajwcv <= rmye;
  rmye <= (others => 8#67# ps);
  
  -- Multi-driven assignments
  apmb <= apmb;
  apmb <= 'U';
end gcsg;

library ieee;
use ieee.std_logic_1164.all;

entity ozaoran is
  port (wvbyosnek : inout real; fmhuy : buffer bit; pu : out time; lxzh : inout std_logic_vector(4 downto 4));
end ozaoran;

library ieee;
use ieee.std_logic_1164.all;

architecture ggveibz of ozaoran is
  signal ibcwgei : character;
  signal rwkykd : time_vector(1 to 1);
  signal jwrxidi : std_logic;
begin
  benkgefx : entity work.vathyj
    port map (it => wvbyosnek, dsmkbtms => jwrxidi, qtksp => rwkykd);
  kwvabystcs : entity work.acumos
    port map (kesv => ibcwgei);
  
  -- Single-driven assignments
  rwkykd <= (others => 0 sec);
  pu <= pu;
  fmhuy <= '1';
  
  -- Multi-driven assignments
  lxzh <= lxzh;
  lxzh <= lxzh;
  lxzh <= "W";
end ggveibz;

library ieee;
use ieee.std_logic_1164.all;

entity knaohqyug is
  port (xau : in real; gcsm : buffer std_logic);
end knaohqyug;

library ieee;
use ieee.std_logic_1164.all;

architecture znkagrxz of knaohqyug is
  signal khsercuoo : std_logic_vector(4 downto 4);
  signal whflqc : time;
  signal gpemwejjhj : bit;
  signal vx : real;
begin
  krf : entity work.ozaoran
    port map (wvbyosnek => vx, fmhuy => gpemwejjhj, pu => whflqc, lxzh => khsercuoo);
  
  -- Multi-driven assignments
  khsercuoo <= khsercuoo;
  khsercuoo <= khsercuoo;
  khsercuoo <= khsercuoo;
  khsercuoo <= khsercuoo;
end znkagrxz;



-- Seed after: 7615317554946550867,17111002878717095789
