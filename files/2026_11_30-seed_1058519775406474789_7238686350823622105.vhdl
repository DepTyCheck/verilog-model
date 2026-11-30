-- Seed: 1058519775406474789,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity ig is
  port (dokfzhbygx : linkage time; wf : out std_logic_vector(1 downto 2); ul : in real; fizptdvya : buffer std_logic_vector(2 downto 3));
end ig;

architecture yrrgz of ig is
  
begin
  -- Multi-driven assignments
  fizptdvya <= "";
  wf <= (others => '0');
end yrrgz;

entity gyblhf is
  port (byudjetmcg : inout integer);
end gyblhf;

library ieee;
use ieee.std_logic_1164.all;

architecture ng of gyblhf is
  signal wwtvboq : std_logic_vector(2 downto 3);
  signal cdu : time;
  signal e : real;
  signal rewb : time;
  signal ylriwxru : std_logic_vector(2 downto 3);
  signal yll : time;
  signal zcd : std_logic_vector(2 downto 3);
  signal tureefpxl : real;
  signal oz : std_logic_vector(1 downto 2);
  signal cprfyxkej : time;
begin
  yrvnwzs : entity work.ig
    port map (dokfzhbygx => cprfyxkej, wf => oz, ul => tureefpxl, fizptdvya => zcd);
  pswgl : entity work.ig
    port map (dokfzhbygx => yll, wf => oz, ul => tureefpxl, fizptdvya => ylriwxru);
  b : entity work.ig
    port map (dokfzhbygx => rewb, wf => oz, ul => e, fizptdvya => zcd);
  mrx : entity work.ig
    port map (dokfzhbygx => cdu, wf => wwtvboq, ul => tureefpxl, fizptdvya => wwtvboq);
  
  -- Single-driven assignments
  byudjetmcg <= byudjetmcg;
  
  -- Multi-driven assignments
  ylriwxru <= oz;
end ng;

library ieee;
use ieee.std_logic_1164.all;

entity yq is
  port (wocugxt : buffer std_logic; woh : out real; byixia : in boolean; s : out boolean);
end yq;

architecture nkfqxulmi of yq is
  
begin
  -- Single-driven assignments
  s <= byixia;
  woh <= 16#B_7.666F5#;
  
  -- Multi-driven assignments
  wocugxt <= '-';
  wocugxt <= wocugxt;
end nkfqxulmi;

entity be is
  port (bamdzbeymx : out boolean);
end be;

library ieee;
use ieee.std_logic_1164.all;

architecture oakwxgfjw of be is
  signal vutxw : std_logic_vector(1 downto 2);
  signal hhopafekfv : time;
  signal pifdkyb : boolean;
  signal ibvnx : real;
  signal zuvfn : std_logic;
  signal cbfihumya : time;
  signal qorwojnnjd : std_logic_vector(2 downto 3);
  signal fjksibo : real;
  signal ignbigmggv : std_logic_vector(2 downto 3);
  signal kcbrp : time;
begin
  fi : entity work.ig
    port map (dokfzhbygx => kcbrp, wf => ignbigmggv, ul => fjksibo, fizptdvya => qorwojnnjd);
  urvg : entity work.ig
    port map (dokfzhbygx => cbfihumya, wf => ignbigmggv, ul => fjksibo, fizptdvya => ignbigmggv);
  vsgxrns : entity work.yq
    port map (wocugxt => zuvfn, woh => ibvnx, byixia => bamdzbeymx, s => pifdkyb);
  gczudffll : entity work.ig
    port map (dokfzhbygx => hhopafekfv, wf => vutxw, ul => ibvnx, fizptdvya => ignbigmggv);
  
  -- Single-driven assignments
  fjksibo <= fjksibo;
end oakwxgfjw;



-- Seed after: 7531933390360052723,7238686350823622105
