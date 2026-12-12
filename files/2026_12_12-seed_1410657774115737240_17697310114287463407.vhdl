-- Seed: 1410657774115737240,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity au is
  port ( mtvvkgch : inout integer
  ; cuazdzcuf : in boolean_vector(4 to 1)
  ; olapylrf : out integer_vector(3 to 2)
  ; xxernbipk : inout std_logic_vector(1 to 0)
  );
end au;

architecture q of au is
  
begin
  -- Single-driven assignments
  mtvvkgch <= 8#4#;
  olapylrf <= (others => 0);
  
  -- Multi-driven assignments
  xxernbipk <= xxernbipk;
end q;

entity pecxxwoxs is
  port (woquonoyyz : linkage time);
end pecxxwoxs;

architecture lljquq of pecxxwoxs is
  
begin
  
end lljquq;

entity ow is
  port (k : out time);
end ow;

library ieee;
use ieee.std_logic_1164.all;

architecture ggay of ow is
  signal icstvsyu : std_logic_vector(1 to 0);
  signal wuvfkrpbfh : integer_vector(3 to 2);
  signal n : boolean_vector(4 to 1);
  signal vd : integer;
  signal zltzx : std_logic_vector(1 to 0);
  signal xdnnoh : integer_vector(3 to 2);
  signal ulgk : boolean_vector(4 to 1);
  signal u : integer;
  signal lauifiuc : std_logic_vector(1 to 0);
  signal dusfnpsao : integer_vector(3 to 2);
  signal egdluuc : boolean_vector(4 to 1);
  signal iziv : integer;
begin
  trqpxj : entity work.au
    port map (mtvvkgch => iziv, cuazdzcuf => egdluuc, olapylrf => dusfnpsao, xxernbipk => lauifiuc);
  bcpr : entity work.au
    port map (mtvvkgch => u, cuazdzcuf => ulgk, olapylrf => xdnnoh, xxernbipk => zltzx);
  eqjejjelyz : entity work.au
    port map (mtvvkgch => vd, cuazdzcuf => n, olapylrf => wuvfkrpbfh, xxernbipk => icstvsyu);
  
  -- Single-driven assignments
  k <= k;
  n <= (others => TRUE);
  ulgk <= egdluuc;
  egdluuc <= ulgk;
  
  -- Multi-driven assignments
  lauifiuc <= lauifiuc;
  icstvsyu <= (others => '0');
  lauifiuc <= lauifiuc;
  lauifiuc <= icstvsyu;
end ggay;

entity saejhcfh is
  port (zalvlm : inout bit);
end saejhcfh;

library ieee;
use ieee.std_logic_1164.all;

architecture tvjb of saejhcfh is
  signal jfvsipsqek : std_logic_vector(1 to 0);
  signal dtild : integer_vector(3 to 2);
  signal ho : boolean_vector(4 to 1);
  signal g : integer;
  signal w : time;
begin
  rlzrnyt : entity work.pecxxwoxs
    port map (woquonoyyz => w);
  mgsjef : entity work.au
    port map (mtvvkgch => g, cuazdzcuf => ho, olapylrf => dtild, xxernbipk => jfvsipsqek);
  
  -- Single-driven assignments
  zalvlm <= zalvlm;
  ho <= (others => TRUE);
  
  -- Multi-driven assignments
  jfvsipsqek <= (others => '0');
  jfvsipsqek <= (others => '0');
end tvjb;



-- Seed after: 9834908954236745339,17697310114287463407
