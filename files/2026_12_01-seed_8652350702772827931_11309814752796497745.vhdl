-- Seed: 8652350702772827931,11309814752796497745

entity fxzoblzze is
  port (jm : inout integer; bkc : in time; kzrhfv : in bit; oaewan : out integer);
end fxzoblzze;

architecture ln of fxzoblzze is
  
begin
  -- Single-driven assignments
  oaewan <= 2#111#;
end ln;

library ieee;
use ieee.std_logic_1164.all;

entity ciiuqu is
  port (yx : in std_logic; bqyikthpn : linkage integer_vector(3 downto 1); dpz : inout real; stuthdld : inout time);
end ciiuqu;

architecture yefmsm of ciiuqu is
  signal fyry : integer;
  signal xe : integer;
  signal kfxnnryyw : integer;
  signal irgsozkns : time;
  signal p : integer;
  signal okjl : integer;
  signal nmjkj : integer;
  signal nxgo : integer;
  signal cmvhhtbi : bit;
  signal t : integer;
begin
  jldzd : entity work.fxzoblzze
    port map (jm => t, bkc => stuthdld, kzrhfv => cmvhhtbi, oaewan => nxgo);
  shof : entity work.fxzoblzze
    port map (jm => nmjkj, bkc => stuthdld, kzrhfv => cmvhhtbi, oaewan => okjl);
  otq : entity work.fxzoblzze
    port map (jm => p, bkc => irgsozkns, kzrhfv => cmvhhtbi, oaewan => kfxnnryyw);
  xbcrnsllx : entity work.fxzoblzze
    port map (jm => xe, bkc => stuthdld, kzrhfv => cmvhhtbi, oaewan => fyry);
  
  -- Single-driven assignments
  stuthdld <= 12134 fs;
end yefmsm;

entity kn is
  port (ka : out time; lhykxa : inout time);
end kn;

library ieee;
use ieee.std_logic_1164.all;

architecture p of kn is
  signal nul : time;
  signal rmn : real;
  signal ha : integer_vector(3 downto 1);
  signal wdsycmq : std_logic;
begin
  dqefsm : entity work.ciiuqu
    port map (yx => wdsycmq, bqyikthpn => ha, dpz => rmn, stuthdld => nul);
  
  -- Single-driven assignments
  lhykxa <= 1412.01313 ms;
  ka <= 1 min;
  
  -- Multi-driven assignments
  wdsycmq <= '0';
end p;

library ieee;
use ieee.std_logic_1164.all;

entity scatfmuhwu is
  port (zm : linkage std_logic_vector(2 downto 0); cmchz : inout std_logic_vector(3 to 3); fdeihfubsx : in integer);
end scatfmuhwu;

architecture eermvx of scatfmuhwu is
  signal h : integer;
  signal dc : time;
  signal amv : integer;
  signal ozjy : integer;
  signal dmbgwlu : bit;
  signal ydlbynlqy : time;
  signal mgwvmwywwc : integer;
begin
  znbh : entity work.fxzoblzze
    port map (jm => mgwvmwywwc, bkc => ydlbynlqy, kzrhfv => dmbgwlu, oaewan => ozjy);
  zbutyeniid : entity work.fxzoblzze
    port map (jm => amv, bkc => dc, kzrhfv => dmbgwlu, oaewan => h);
  mdwc : entity work.kn
    port map (ka => ydlbynlqy, lhykxa => dc);
  
  -- Single-driven assignments
  dmbgwlu <= '0';
  
  -- Multi-driven assignments
  cmchz <= cmchz;
  cmchz <= cmchz;
end eermvx;



-- Seed after: 7910659245284521002,11309814752796497745
