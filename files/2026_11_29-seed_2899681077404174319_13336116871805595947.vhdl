-- Seed: 2899681077404174319,13336116871805595947

entity ffd is
  port (aekjjutlbc : in time);
end ffd;

architecture onud of ffd is
  
begin
  
end onud;

entity tdaubb is
  port (sdxljqt : in integer);
end tdaubb;

architecture sad of tdaubb is
  signal wvywlyu : time;
begin
  ouvqg : entity work.ffd
    port map (aekjjutlbc => wvywlyu);
  
  -- Single-driven assignments
  wvywlyu <= 4 sec;
end sad;

entity wpxzy is
  port (b : buffer integer);
end wpxzy;

architecture lle of wpxzy is
  
begin
  evr : entity work.tdaubb
    port map (sdxljqt => b);
  
  -- Single-driven assignments
  b <= b;
end lle;



-- Seed after: 1065593462794329956,13336116871805595947
