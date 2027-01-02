<script lang="ts">
  import "@fontsource/noto-sans";
  import "../app.css";
  import { resolve } from "$app/paths";
  import type { LayoutProps } from "./$types";

  let { children }: LayoutProps = $props();

  const tabs = [
    { title: "Home", href: "/" },
    { title: "Contact", href: "/contact" },
  ] as const;
</script>

<header>
  <div class="masthead">
    <h1>Jason Chen</h1>
  </div>
  <nav>
    {#each tabs as tab (tab.href)}
      <span>
        <a href={resolve(tab.href)}>{tab.title}</a>
      </span>
    {/each}
  </nav>
</header>
<main>
  {@render children()}
</main>
<footer></footer>

<style>
  :root {
    --masthead-hbuffer: 0.5em;
  }

  header {
    margin-left: calc(-1 * var(--masthead-hbuffer));
    display: flex;
    justify-content: space-between;
    align-items: baseline;
  }

  nav {
    display: flex;
    gap: 0.75em;
  }

  .masthead {
    padding-left: var(--masthead-hbuffer);
    background-image: url("/assets/masthead.jpg");
    color: transparent;
    background-size: cover;
    background-clip: text;
    -webkit-background-clip: text;
  }

  .masthead h1 {
    display: inline;
  }
</style>
