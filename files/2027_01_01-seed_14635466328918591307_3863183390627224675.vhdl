-- Seed: 14635466328918591307,3863183390627224675

entity i is
  port (btqjjfjx : out real; ccsxg : out integer_vector(0 downto 2); fgahrtzsth : in integer_vector(1 downto 3); c : linkage time);
end i;

architecture g of i is
  
begin
  -- Single-driven assignments
  ccsxg <= (others => 0);
  btqjjfjx <= 8#0.0#;
end g;

entity zkmijmak is
  port (bsacyzh : out real);
end zkmijmak;

architecture n of zkmijmak is
  signal csfv : time;
  signal rrtpi : integer_vector(1 downto 3);
  signal p : real;
begin
  bxod : entity work.i
    port map (btqjjfjx => p, ccsxg => rrtpi, fgahrtzsth => rrtpi, c => csfv);
  
  -- Single-driven assignments
  bsacyzh <= p;
end n;

entity uksiadkgw is
  port (fab : buffer severity_level);
end uksiadkgw;

architecture symoe of uksiadkgw is
  signal yn : real;
  signal unk : time;
  signal jmlmm : integer_vector(1 downto 3);
  signal l : real;
  signal wvybyqee : time;
  signal qtpli : integer_vector(1 downto 3);
  signal kygc : integer_vector(0 downto 2);
  signal ba : real;
begin
  txhooe : entity work.i
    port map (btqjjfjx => ba, ccsxg => kygc, fgahrtzsth => qtpli, c => wvybyqee);
  jejx : entity work.i
    port map (btqjjfjx => l, ccsxg => jmlmm, fgahrtzsth => jmlmm, c => unk);
  kwmcylkdjg : entity work.zkmijmak
    port map (bsacyzh => yn);
  
  -- Single-driven assignments
  fab <= WARNING;
  qtpli <= (others => 0);
end symoe;

library ieee;
use ieee.std_logic_1164.all;

entity yp is
  port (ekjislkfg : out std_logic; tyhqsr : in real_vector(2 downto 4); d : buffer bit; keqrxada : linkage std_logic);
end yp;

architecture fm of yp is
  signal ylxgocl : time;
  signal ytgq : integer_vector(1 downto 3);
  signal rzcsmqg : integer_vector(0 downto 2);
  signal ltyoe : real;
  signal yaba : severity_level;
begin
  lcjwwjaw : entity work.uksiadkgw
    port map (fab => yaba);
  gywwmoko : entity work.i
    port map (btqjjfjx => ltyoe, ccsxg => rzcsmqg, fgahrtzsth => ytgq, c => ylxgocl);
  
  -- Multi-driven assignments
  ekjislkfg <= 'U';
end fm;



-- Seed after: 16203003395154514599,3863183390627224675
