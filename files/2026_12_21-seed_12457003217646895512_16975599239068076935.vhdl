-- Seed: 12457003217646895512,16975599239068076935

entity ufehe is
  port (nmyvpz : in time);
end ufehe;

architecture rby of ufehe is
  
begin
  
end rby;

entity lahdda is
  port (zcx : out time);
end lahdda;

architecture zmdke of lahdda is
  signal ybzkuy : time;
  signal wasxl : time;
begin
  fbza : entity work.ufehe
    port map (nmyvpz => zcx);
  buxsdeklye : entity work.ufehe
    port map (nmyvpz => wasxl);
  banfd : entity work.ufehe
    port map (nmyvpz => zcx);
  yeo : entity work.ufehe
    port map (nmyvpz => ybzkuy);
  
  -- Single-driven assignments
  ybzkuy <= wasxl;
  wasxl <= wasxl;
  zcx <= ybzkuy;
end zmdke;



-- Seed after: 1187355147954978755,16975599239068076935
