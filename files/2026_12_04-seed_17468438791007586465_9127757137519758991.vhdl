-- Seed: 17468438791007586465,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity naw is
  port (slygmiy : linkage boolean_vector(4 downto 2); jowy : in std_logic; z : linkage std_logic; rlndciqfhj : buffer std_logic_vector(2 to 1));
end naw;

architecture wnstdg of naw is
  
begin
  -- Multi-driven assignments
  rlndciqfhj <= rlndciqfhj;
  rlndciqfhj <= (others => '0');
  rlndciqfhj <= rlndciqfhj;
  rlndciqfhj <= (others => '0');
end wnstdg;

entity jty is
  port (kzifti : inout real; cwub : linkage severity_level; yfbuam : inout time);
end jty;

library ieee;
use ieee.std_logic_1164.all;

architecture wcdlwkfkj of jty is
  signal ftwtbevn : std_logic;
  signal idvvsi : std_logic;
  signal wafejpdnw : boolean_vector(4 downto 2);
  signal rgdbiv : boolean_vector(4 downto 2);
  signal kgwqtrzgx : std_logic_vector(2 to 1);
  signal rvmuhsb : boolean_vector(4 downto 2);
  signal aem : std_logic_vector(2 to 1);
  signal jfypa : std_logic;
  signal kosrml : boolean_vector(4 downto 2);
begin
  ix : entity work.naw
    port map (slygmiy => kosrml, jowy => jfypa, z => jfypa, rlndciqfhj => aem);
  eednwnxec : entity work.naw
    port map (slygmiy => rvmuhsb, jowy => jfypa, z => jfypa, rlndciqfhj => kgwqtrzgx);
  lvtn : entity work.naw
    port map (slygmiy => rgdbiv, jowy => jfypa, z => jfypa, rlndciqfhj => aem);
  ucsvw : entity work.naw
    port map (slygmiy => wafejpdnw, jowy => idvvsi, z => ftwtbevn, rlndciqfhj => aem);
  
  -- Single-driven assignments
  kzifti <= 2_3_4_2_4.3_0_4_4;
  yfbuam <= 8#0260# us;
end wcdlwkfkj;

entity eepyg is
  port (swrhmwq : linkage boolean; uotx : inout integer; xq : linkage time);
end eepyg;

library ieee;
use ieee.std_logic_1164.all;

architecture cu of eepyg is
  signal jsxjr : std_logic_vector(2 to 1);
  signal ahqdystin : std_logic;
  signal xhnmic : boolean_vector(4 downto 2);
  signal ctytmnv : time;
  signal laux : severity_level;
  signal v : real;
begin
  m : entity work.jty
    port map (kzifti => v, cwub => laux, yfbuam => ctytmnv);
  zp : entity work.naw
    port map (slygmiy => xhnmic, jowy => ahqdystin, z => ahqdystin, rlndciqfhj => jsxjr);
  
  -- Multi-driven assignments
  ahqdystin <= '0';
  jsxjr <= jsxjr;
end cu;



-- Seed after: 16309850285198590317,9127757137519758991
