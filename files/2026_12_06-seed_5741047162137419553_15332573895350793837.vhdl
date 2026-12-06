-- Seed: 5741047162137419553,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port (yoqgbnsdk : linkage std_logic_vector(1 to 4); sbeymmku : buffer std_logic_vector(0 to 4); yic : out time);
end y;

architecture nexnfcxd of y is
  
begin
  -- Single-driven assignments
  yic <= yic;
  
  -- Multi-driven assignments
  sbeymmku <= ('U', 'L', 'H', '1', '1');
  sbeymmku <= ('X', 'U', 'W', 'L', 'U');
  sbeymmku <= sbeymmku;
  sbeymmku <= "UHWLW";
end nexnfcxd;

library ieee;
use ieee.std_logic_1164.all;

entity gkmiunpc is
  port (dlozafx : buffer std_logic_vector(1 to 0); vhukypf : out std_logic; xm : in integer; ujbkxvte : in integer);
end gkmiunpc;

library ieee;
use ieee.std_logic_1164.all;

architecture ycjrr of gkmiunpc is
  signal klbtcv : time;
  signal twgpgwxyx : std_logic_vector(0 to 4);
  signal fneanrhvi : time;
  signal obwnlwm : std_logic_vector(1 to 4);
  signal bcuyiik : time;
  signal ifrjtlekhc : std_logic_vector(0 to 4);
  signal jsypxsavmp : std_logic_vector(1 to 4);
begin
  glcmqvtj : entity work.y
    port map (yoqgbnsdk => jsypxsavmp, sbeymmku => ifrjtlekhc, yic => bcuyiik);
  wemq : entity work.y
    port map (yoqgbnsdk => obwnlwm, sbeymmku => ifrjtlekhc, yic => fneanrhvi);
  xbj : entity work.y
    port map (yoqgbnsdk => jsypxsavmp, sbeymmku => twgpgwxyx, yic => klbtcv);
  
  -- Multi-driven assignments
  dlozafx <= dlozafx;
  obwnlwm <= jsypxsavmp;
  jsypxsavmp <= "0Z0Z";
end ycjrr;



-- Seed after: 457152607609759420,15332573895350793837
