-- Seed: 12587683248942374407,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity wha is
  port (atymqvfu : linkage boolean_vector(1 downto 0); lrbrim : buffer std_logic_vector(4 downto 1); qyysckj : in boolean);
end wha;

architecture xnge of wha is
  
begin
  -- Multi-driven assignments
  lrbrim <= "WL-W";
  lrbrim <= "-WLH";
end xnge;

entity vg is
  port (pmntqkxu : linkage time; qzjumktci : linkage integer);
end vg;

library ieee;
use ieee.std_logic_1164.all;

architecture ucn of vg is
  signal daohda : boolean_vector(1 downto 0);
  signal dvpqmfzsf : boolean;
  signal ndsmhjpzyi : std_logic_vector(4 downto 1);
  signal xgp : boolean_vector(1 downto 0);
  signal tzhgmbo : boolean;
  signal l : boolean_vector(1 downto 0);
  signal lv : boolean;
  signal xjuolocd : std_logic_vector(4 downto 1);
  signal vccbdu : boolean_vector(1 downto 0);
begin
  j : entity work.wha
    port map (atymqvfu => vccbdu, lrbrim => xjuolocd, qyysckj => lv);
  qdtu : entity work.wha
    port map (atymqvfu => l, lrbrim => xjuolocd, qyysckj => tzhgmbo);
  cmxt : entity work.wha
    port map (atymqvfu => xgp, lrbrim => ndsmhjpzyi, qyysckj => dvpqmfzsf);
  pypaexk : entity work.wha
    port map (atymqvfu => daohda, lrbrim => ndsmhjpzyi, qyysckj => lv);
  
  -- Single-driven assignments
  dvpqmfzsf <= lv;
  tzhgmbo <= FALSE;
  lv <= lv;
end ucn;

library ieee;
use ieee.std_logic_1164.all;

entity ihpvgpcb is
  port (afpfr : in std_logic_vector(1 downto 4); gnffd : inout bit_vector(4 to 1); histak : buffer std_logic; jqn : out string(5 downto 2));
end ihpvgpcb;

library ieee;
use ieee.std_logic_1164.all;

architecture s of ihpvgpcb is
  signal joz : boolean;
  signal ecn : std_logic_vector(4 downto 1);
  signal xiw : boolean_vector(1 downto 0);
begin
  uuowtu : entity work.wha
    port map (atymqvfu => xiw, lrbrim => ecn, qyysckj => joz);
  
  -- Multi-driven assignments
  histak <= 'W';
end s;



-- Seed after: 8008758434531491003,5375405236294463907
