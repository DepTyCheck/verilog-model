-- Seed: 11293047975594151323,4264563900916752515

entity tlglqhw is
  port (xduc : linkage time; kd : linkage integer; izzngcwm : linkage real; lpexusni : in time);
end tlglqhw;

architecture wb of tlglqhw is
  
begin
  
end wb;

library ieee;
use ieee.std_logic_1164.all;

entity bcmmqhx is
  port (dflgj : inout time; yqem : out std_logic_vector(4 to 1); g : buffer time; un : inout real);
end bcmmqhx;

architecture htk of bcmmqhx is
  signal wsvtmiy : integer;
  signal ae : time;
  signal ekgdwt : real;
  signal wvdk : integer;
  signal vcfhtulxkv : time;
  signal intp : time;
  signal lpoajgh : real;
  signal wuibzcxclc : integer;
  signal xgggvmt : time;
  signal czyeutyr : time;
  signal uncigvse : real;
  signal mspvbmlhsi : integer;
begin
  er : entity work.tlglqhw
    port map (xduc => g, kd => mspvbmlhsi, izzngcwm => uncigvse, lpexusni => czyeutyr);
  valecxit : entity work.tlglqhw
    port map (xduc => xgggvmt, kd => wuibzcxclc, izzngcwm => lpoajgh, lpexusni => intp);
  wngop : entity work.tlglqhw
    port map (xduc => vcfhtulxkv, kd => wvdk, izzngcwm => ekgdwt, lpexusni => czyeutyr);
  bwt : entity work.tlglqhw
    port map (xduc => ae, kd => wsvtmiy, izzngcwm => un, lpexusni => ae);
  
  -- Single-driven assignments
  dflgj <= g;
  intp <= 16#8_C_A_7# ps;
  czyeutyr <= ae;
  
  -- Multi-driven assignments
  yqem <= "";
  yqem <= (others => '0');
  yqem <= yqem;
  yqem <= "";
end htk;



-- Seed after: 3516762536262607941,4264563900916752515
