-- Seed: 7645729376873128740,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity epnn is
  port (bkubt : linkage std_logic);
end epnn;

architecture pbmqagh of epnn is
  
begin
  
end pbmqagh;

entity gixkjkm is
  port (xinuefn : linkage integer; ecxvxsiv : linkage integer);
end gixkjkm;

library ieee;
use ieee.std_logic_1164.all;

architecture uthpws of gixkjkm is
  signal gkgsrtcxl : std_logic;
  signal kentpyc : std_logic;
  signal s : std_logic;
begin
  dpd : entity work.epnn
    port map (bkubt => s);
  cjmfgij : entity work.epnn
    port map (bkubt => kentpyc);
  mdmybxqb : entity work.epnn
    port map (bkubt => gkgsrtcxl);
end uthpws;

library ieee;
use ieee.std_logic_1164.all;

entity utxvkpenv is
  port (tbzkvtsrw : in std_logic; n : inout boolean);
end utxvkpenv;

library ieee;
use ieee.std_logic_1164.all;

architecture gikgdampr of utxvkpenv is
  signal kpdfq : integer;
  signal moupl : integer;
  signal xtj : std_logic;
  signal zxbgshntu : std_logic;
begin
  sgrhwdb : entity work.epnn
    port map (bkubt => zxbgshntu);
  one : entity work.epnn
    port map (bkubt => xtj);
  r : entity work.gixkjkm
    port map (xinuefn => moupl, ecxvxsiv => kpdfq);
  
  -- Single-driven assignments
  n <= n;
  
  -- Multi-driven assignments
  zxbgshntu <= '1';
  zxbgshntu <= '1';
  xtj <= tbzkvtsrw;
  zxbgshntu <= 'H';
end gikgdampr;



-- Seed after: 8863499917591782686,5055548114047852695
