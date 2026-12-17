# Animated OPDI logo

Short animations of the OPDI logo for social media. All videos are mp4 (H.264),
7 seconds (the classic one 6.5 s), 60 fps, without sound. They are kept here for
reuse; they are not part of the website (see `resources` in `_quarto.yml`).

## Which file to use

| File | Size | Ratio | Use for |
|---|---|---|---|
| `opdi-logo-animated-story.mp4` | 2160 × 3840 | 9:16 | Instagram Stories and Reels |
| `opdi-logo-animated-portrait.mp4` | 2160 × 2700 | 4:5 | Instagram and LinkedIn feed posts (takes the most room in the feed) |
| `opdi-logo-animated-square.mp4` | 2160 × 2160 | 1:1 | Instagram and LinkedIn feed posts |
| `opdi-logo-animated-landscape.mp4` | 3840 × 2160 | 16:9 | LinkedIn, presentations, websites |
| `opdi-logo-animated-classic.mp4` | 1080 × 1080 | 1:1 | The first, simpler version of the animation |

The four main formats are rendered at twice the platforms' standard size
(1080 px wide for Instagram), so the logo and text stay sharp after the platform
recompresses the upload. In the story format, the logo and credits sit in the
middle of the frame, clear of Instagram's profile bar at the top and reply field
at the bottom.

**Tip:** for a feed post, pick a frame near the end as the cover image, so the
thumbnail shows the full logo with the credits.

## What happens in the animation

1. Flight tracks race in from the edges and meet in the centre, like position
   reports building up a trajectory.
2. The circle springs in, with a ring pulsing outwards.
3. The bars rise one after another.
4. The plane flies in through the circle and its nose breaks out of the edge.
5. The circle glides to the left while the letters O P D I rise out from behind
   it, followed by "Open Performance Data Initiative".
6. The logo moves up and the credits appear:
   "An initiative by the **Performance Review Commission**" and
   "Powered by **OpenSky Network**".

Colours are those of the logo: navy `#00376f` and blue `#4c98d0`, on an
off-white background `#f7f9fc`.

## How they were made

The logo shapes were traced as vectors from `assets/logos/opdi-logo.png`. Each
frame was drawn in Chrome and encoded with ffmpeg. The build scripts are not
in the repository.
