-- Seed: 16805937644611208085,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity jzp is
  port (lcqzcoxjt : out std_logic);
end jzp;

architecture dxpozmetlm of jzp is
  
begin
  
end dxpozmetlm;

entity q is
  port (thyfevtxkx : buffer boolean);
end q;

library ieee;
use ieee.std_logic_1164.all;

architecture fqyzclqvy of q is
  signal rnkhbpxcxv : std_logic;
  signal mjzvcl : std_logic;
  signal fhljucre : std_logic;
begin
  khosmgfgic : entity work.jzp
    port map (lcqzcoxjt => fhljucre);
  pdykks : entity work.jzp
    port map (lcqzcoxjt => mjzvcl);
  xjuw : entity work.jzp
    port map (lcqzcoxjt => fhljucre);
  jyfiutgt : entity work.jzp
    port map (lcqzcoxjt => rnkhbpxcxv);
  
  -- Single-driven assignments
  thyfevtxkx <= thyfevtxkx;
  
  -- Multi-driven assignments
  mjzvcl <= fhljucre;
  mjzvcl <= '-';
  fhljucre <= 'U';
end fqyzclqvy;



-- Seed after: 12463179061138081172,6550258720498920545
