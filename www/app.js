// ============================================================================
// QUANTUM ANALYTICS - JavaScript Enhancements
// ============================================================================

document.addEventListener('DOMContentLoaded', function() {
  
  // Add animated background elements
  addBackgroundEffects();
  
  // Initialize intersection observer for animations
  initScrollAnimations();
  
  // Add keyboard shortcuts
  initKeyboardShortcuts();
  
  // Enhance tooltips
  initTooltips();
  
});

// ============================================================================
// Background Effects
// ============================================================================

function addBackgroundEffects() {
  // Add grid background
  const grid = document.createElement('div');
  grid.className = 'bg-grid';
  document.body.appendChild(grid);
  
  // Add floating orbs
  const orbColors = ['orb-1', 'orb-2', 'orb-3'];
  orbColors.forEach(orbClass => {
    const orb = document.createElement('div');
    orb.className = `orb ${orbClass}`;
    document.body.appendChild(orb);
  });
}

// ============================================================================
// Scroll Animations
// ============================================================================

function initScrollAnimations() {
  const observerOptions = {
    threshold: 0.1,
    rootMargin: '0px 0px -50px 0px'
  };
  
  const observer = new IntersectionObserver((entries) => {
    entries.forEach(entry => {
      if (entry.isIntersecting) {
        entry.target.classList.add('animate-fade-in');
        observer.unobserve(entry.target);
      }
    });
  }, observerOptions);
  
  // Observe cards and sections
  document.querySelectorAll('.card, .value-box, .bslib-card').forEach(el => {
    el.style.opacity = '0';
    observer.observe(el);
  });
}

// ============================================================================
// Keyboard Shortcuts
// ============================================================================

function initKeyboardShortcuts() {
  document.addEventListener('keydown', function(e) {
    // Ctrl/Cmd + K: Focus search
    if ((e.ctrlKey || e.metaKey) && e.key === 'k') {
      e.preventDefault();
      const searchInput = document.querySelector('.dataTables_filter input');
      if (searchInput) {
        searchInput.focus();
      }
    }
    
    // Escape: Close modals
    if (e.key === 'Escape') {
      const modals = document.querySelectorAll('.modal.show');
      modals.forEach(modal => {
        const closeBtn = modal.querySelector('[data-bs-dismiss="modal"]');
        if (closeBtn) closeBtn.click();
      });
    }
  });
}

// ============================================================================
// Enhanced Tooltips
// ============================================================================

function initTooltips() {
  // Initialize Bootstrap tooltips if available
  if (typeof bootstrap !== 'undefined' && bootstrap.Tooltip) {
    const tooltipTriggerList = [].slice.call(
      document.querySelectorAll('[data-bs-toggle="tooltip"]')
    );
    tooltipTriggerList.map(function (tooltipTriggerEl) {
      return new bootstrap.Tooltip(tooltipTriggerEl, {
        container: 'body',
        trigger: 'hover'
      });
    });
  }
}

// ============================================================================
// Number Formatting Utilities
// ============================================================================

function formatNumber(num, decimals = 0) {
  if (num >= 1e9) {
    return (num / 1e9).toFixed(1) + 'B';
  } else if (num >= 1e6) {
    return (num / 1e6).toFixed(1) + 'M';
  } else if (num >= 1e3) {
    return (num / 1e3).toFixed(1) + 'K';
  }
  return num.toFixed(decimals);
}

function formatCurrency(num, currency = '$') {
  return currency + formatNumber(num, 2);
}

function formatPercent(num, decimals = 1) {
  return num.toFixed(decimals) + '%';
}

// ============================================================================
// Chart Theme Configuration
// ============================================================================

const quantumChartTheme = {
  colors: ['#6366f1', '#818cf8', '#06b6d4', '#10b981', '#f59e0b', '#ef4444'],
  backgroundColor: 'transparent',
  textColor: 'rgba(255, 255, 255, 0.8)',
  gridColor: 'rgba(255, 255, 255, 0.05)',
  font: {
    family: 'Space Grotesk, sans-serif',
    size: 12
  }
};

// ============================================================================
// Plotly Layout Configuration
// ============================================================================

function getPlotlyLayout(title = '') {
  return {
    title: {
      text: title,
      font: {
        family: 'Orbitron, sans-serif',
        size: 14,
        color: 'rgba(255, 255, 255, 0.9)'
      },
      x: 0
    },
    paper_bgcolor: 'transparent',
    plot_bgcolor: 'transparent',
    font: {
      family: 'Space Grotesk, sans-serif',
      color: 'rgba(255, 255, 255, 0.7)'
    },
    xaxis: {
      gridcolor: 'rgba(255, 255, 255, 0.05)',
      linecolor: 'rgba(255, 255, 255, 0.1)',
      tickfont: { size: 10 },
      zeroline: false
    },
    yaxis: {
      gridcolor: 'rgba(255, 255, 255, 0.05)',
      linecolor: 'rgba(255, 255, 255, 0.1)',
      tickfont: { size: 10 },
      zeroline: false
    },
    legend: {
      font: { size: 11 },
      bgcolor: 'transparent',
      borderwidth: 0
    },
    margin: { l: 50, r: 30, t: 50, b: 50 },
    hoverlabel: {
      bgcolor: 'rgba(20, 20, 35, 0.95)',
      bordercolor: 'rgba(99, 102, 241, 0.5)',
      font: {
        family: 'Space Grotesk, sans-serif',
        color: 'white'
      }
    }
  };
}

// ============================================================================
// Animation Helpers
// ============================================================================

function animateValue(element, start, end, duration) {
  const startTimestamp = performance.now();
  
  function step(timestamp) {
    const progress = Math.min((timestamp - startTimestamp) / duration, 1);
    const easeProgress = 1 - Math.pow(1 - progress, 3); // Cubic ease-out
    const current = start + (end - start) * easeProgress;
    element.textContent = formatNumber(current);
    
    if (progress < 1) {
      window.requestAnimationFrame(step);
    }
  }
  
  window.requestAnimationFrame(step);
}

// ============================================================================
// Shiny Custom Message Handlers
// ============================================================================

if (typeof Shiny !== 'undefined') {
  
  // Handler for custom notifications
  Shiny.addCustomMessageHandler('quantum-notify', function(message) {
    showQuantumNotification(message.text, message.type, message.duration);
  });
  
  // Handler for triggering animations
  Shiny.addCustomMessageHandler('quantum-animate', function(message) {
    const element = document.querySelector(message.selector);
    if (element) {
      element.classList.add(message.animation);
      setTimeout(() => {
        element.classList.remove(message.animation);
      }, message.duration || 1000);
    }
  });
  
}

// ============================================================================
// Custom Notification System
// ============================================================================

function showQuantumNotification(text, type = 'info', duration = 4000) {
  const container = getNotificationContainer();
  
  const notification = document.createElement('div');
  notification.className = `quantum-notification quantum-notification-${type}`;
  notification.innerHTML = `
    <div class="notification-icon">${getNotificationIcon(type)}</div>
    <div class="notification-text">${text}</div>
    <button class="notification-close">&times;</button>
  `;
  
  container.appendChild(notification);
  
  // Trigger animation
  setTimeout(() => notification.classList.add('show'), 10);
  
  // Close button handler
  notification.querySelector('.notification-close').addEventListener('click', () => {
    closeNotification(notification);
  });
  
  // Auto-close
  setTimeout(() => closeNotification(notification), duration);
}

function getNotificationContainer() {
  let container = document.querySelector('.quantum-notification-container');
  if (!container) {
    container = document.createElement('div');
    container.className = 'quantum-notification-container';
    document.body.appendChild(container);
  }
  return container;
}

function getNotificationIcon(type) {
  const icons = {
    success: '&#10003;',
    error: '&#10007;',
    warning: '&#9888;',
    info: '&#8505;'
  };
  return icons[type] || icons.info;
}

function closeNotification(notification) {
  notification.classList.remove('show');
  setTimeout(() => notification.remove(), 300);
}

// ============================================================================
// Utility: Debounce Function
// ============================================================================

function debounce(func, wait) {
  let timeout;
  return function executedFunction(...args) {
    const later = () => {
      clearTimeout(timeout);
      func(...args);
    };
    clearTimeout(timeout);
    timeout = setTimeout(later, wait);
  };
}

// ============================================================================
// Utility: Throttle Function
// ============================================================================

function throttle(func, limit) {
  let inThrottle;
  return function(...args) {
    if (!inThrottle) {
      func.apply(this, args);
      inThrottle = true;
      setTimeout(() => inThrottle = false, limit);
    }
  };
}

// ============================================================================
// Export for global access
// ============================================================================

window.QuantumAnalytics = {
  formatNumber,
  formatCurrency,
  formatPercent,
  getPlotlyLayout,
  quantumChartTheme,
  animateValue,
  showQuantumNotification,
  debounce,
  throttle
};

